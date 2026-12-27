! Query linked summaries without building documentation or retaining token views.
module flint_project
    use project_queries, only: query_calls, query_callers, query_uses, query_extends, query_label
    use flint_statements, only: stmt_block, stmt_function, stmt_interface, stmt_procedure, stmt_program, stmt_subroutine, stmt_type
    use iso_fortran_env, only: error_unit
    use omp_lib, only: omp_get_max_threads, omp_get_num_procs
    use bulk_scanner, only: lower
    use inclusion, only: source_locations, compose_includes, include_policy
    use semantic_views, only: semantic_source
    use preprocessing, only: string, options
    use frontend, only: source_file, analysis_request, analyze_file
    use project, only: project_file, project_unit, unit_model, collect_project, names, summarize
    use project, only: site_call, site_import, site_extends, site_type, site_dispatch
    use binding_maps, only: procedure_binding, type_binding, ambiguous_binding, indirect_binding
    use call_graph, only: call_node, connect
    implicit none
    private
    public :: project_index, string, options, include_policy, project_visitor
    integer, parameter, public :: visit_ok = 0, visit_missing = 1, visit_error = 2
    public :: query_calls, query_callers, query_uses, query_extends, query_label
    integer, parameter, public :: event_definition = 1, event_seen = 2, event_ambiguous = 3, event_unresolved = 4, &
        event_import = 5, event_extends = 6, event_declaration = 7, event_call = 8, event_constructor = 9
    character(11), parameter, public :: event_label(*) = [character(11) :: 'definition', 'seen', 'ambiguous', &
        'unresolved', 'import', 'extends', 'declaration', 'call', 'constructor']
    type, abstract, public :: project_event_visitor
    contains
        procedure(coded_event), deferred :: receive
    end type
    ! Existing visitors receive the same unpadded role names.
    type, abstract, extends(project_event_visitor) :: project_visitor
    contains
        procedure :: receive => deliver_label
        procedure(project_event), deferred :: accept
    end type
    abstract interface
        subroutine coded_event(self, name, role, parent, path, line, level, last)
            import project_event_visitor
            class(project_event_visitor), intent(inout) :: self
            character(*), intent(in) :: name, parent, path
            integer, intent(in) :: role, line, level
            logical, intent(in) :: last
        end subroutine coded_event
        subroutine project_event(self, name, role, parent, path, line, level, last)
            import project_visitor
            class(project_visitor), intent(inout) :: self
            character(*), intent(in) :: name, role, parent, path
            integer, intent(in) :: line, level
            logical, intent(in) :: last
        end subroutine project_event
    end interface
    type, extends(project_file) :: summary
        type(source_locations) :: locations
    end type
    type, extends(include_policy) :: primary_only
    contains
        procedure :: owned
    end type
    type project_index
        private
        logical :: ready = .false.
        type(summary), allocatable :: files(:)
        type(unit_model) :: external
        type(project_unit), allocatable :: units(:)
    contains
        procedure, private :: build_index => build
        procedure, private :: build_configured
        generic :: build => build_index, build_configured
        procedure, private :: visit_named, visit_mode
        generic :: visit => visit_named, visit_mode
    end type
contains
    subroutine deliver_label(self, name, role, parent, path, line, level, last)
        class(project_visitor), intent(inout) :: self
        character(*), intent(in) :: name, parent, path
        integer, intent(in) :: role, line, level
        logical, intent(in) :: last
        call self%accept(name, trim(event_label(role)), parent, path, line, level, last)
    end subroutine deliver_label

    logical function owned(self, name)
        class(primary_only), intent(in) :: self
        character(*), intent(in) :: name
        owned = .false.
    end function owned

    subroutine scan(path, config, file, policy)
        class(include_policy), intent(in) :: policy
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(summary), intent(out) :: file
        type(source_file) :: source
        type(semantic_source) :: joined
        logical :: ok
        call analyze_file(path, config, analysis_request(semantic=.true., capture_headers=.true.), source, ok)
        if (.not. ok) return
        call compose_includes(path, source, config, policy, joined, ok, file%locations)
        if (ok) then
            if (allocated(joined%stmt)) then
                call summarize(joined,file%project_file,ok,navigation=.true.)
            else
                call summarize(source%index%view,file%project_file,ok,history=source%history,navigation=.true.)
            end if
        end if
        if (.not. ok) then
            write(error_unit,'(a)') 'Cannot summarize '//path
            return
        end if
    end subroutine scan

    subroutine build(self, paths, ok, config, includes)
        class(project_index), target, intent(out) :: self
        type(string), intent(in) :: paths(:)
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        class(include_policy), optional, target, intent(in) :: includes

        if (present(config)) then
            call self%build_configured(paths, config, ok, includes)
        else
            call self%build_configured(paths, options(), ok, includes)
        end if
    end subroutine build

    ! Keep the original positional order for existing callers. Distinct
    ! dummy names route keyword calls through the optional-config form.
    subroutine build_configured(self, paths, settings, ok, includes)
        class(project_index), target, intent(out) :: self
        type(string), intent(in) :: paths(:)
        type(options), intent(in) :: settings
        logical, intent(out) :: ok
        class(include_policy), optional, target, intent(in) :: includes
        type(primary_only), target :: default_policy
        class(include_policy), pointer :: policy
        integer :: i, workers
        ok = .false.
        if (size(paths) == 0) return
        policy => default_policy
        if (present(includes)) policy => includes
        workers = max(1, min(size(paths), omp_get_max_threads(), omp_get_num_procs(), 6))
        allocate(self%files(size(paths)))
        !$omp parallel do schedule(dynamic) num_threads(workers)
        do i = 1, size(paths)
            call scan(paths(i)%value, settings, self%files(i), policy)
        end do
        !$omp end parallel do
        if (any(.not. self%files%complete)) return
        call collect_project(self%files, self%external, self%units, ok)
        self%ready = ok
    end subroutine build_configured

    subroutine visit_named(self, command, query, depth, callback, status)
        class(project_index), intent(in) :: self
        character(*), intent(in) :: command, query
        integer, intent(in) :: depth
        integer, intent(out) :: status
        class(project_event_visitor), intent(inout) :: callback
        call self%visit_mode(findloc(query_label, command, dim=1), query, depth, callback, status)
    end subroutine visit_named

    subroutine visit_mode(self, mode, query, depth, callback, status)
        class(project_index), intent(in) :: self
        integer, intent(in) :: mode, depth
        character(*), intent(in) :: query
        integer, intent(out) :: status
        class(project_event_visitor), intent(inout) :: callback
        type(call_node), allocatable :: nodes(:)
        integer, allocatable :: visited(:)
        integer :: root

        status = visit_error
        if (.not. self%ready) return
        if (mode < 1 .or. mode > size(query_label)) return
        allocate(nodes(size(self%units)))
        call find_root(lower(query))
        if (status /= visit_ok) return
        call collect_edges()
        if (mode == query_uses) return
        allocate(visited(size(self%units)), source=huge(1))
        call walk(root, 0, 0, .true.)
    contains
        subroutine find_root(key)
            character(*), intent(in) :: key
            integer :: i, parent, hits

            hits = 0
            do i = 2, size(self%units)
                associate(u => self%units(i), node => nodes(i))
                    node%label = u%unit%name
                    if (u%unit%kind == stmt_block) node%label = '(block)'
                    parent = u%parent
                    if (parent > 1 .and. u%root /= i) node%label = nodes(parent)%label//'::'//node%label
                    node%key = lower(node%label)
                    if (u%root == 0 .or. u%unit%body) cycle
                    if (key /= u%key .and. key /= node%key) cycle
                    select case (u%unit%kind)
                    case (stmt_type)
                        if (mode /= query_extends .and. mode /= query_uses) cycle
                    case (stmt_function, stmt_subroutine, stmt_procedure, stmt_interface, stmt_program)
                        if (mode == query_extends) cycle
                    case default
                        cycle
                    end select
                    hits = hits + 1
                    node%root = .true.
                    root = i
                end associate
            end do
            select case (hits)
            case (0)
                status = visit_missing
            case (1)
                status = visit_ok
            case default
                do i = 2, size(nodes)
                    if (nodes(i)%root) call emit(i, self%units(i)%unit%offset, nodes(i)%label, event_ambiguous, 0, 0, .true.)
                end do
            end select
        end subroutine find_root

        ! USES reports sites in source order. Other queries follow links
        ! between units, collapsing multiple sites with the same target.
        subroutine collect_edges()
            integer :: i, j, target, role

            do i = 2, size(self%units)
                associate(u => self%units(i))
                    if (mode == query_calls .or. mode == query_callers) then
                        do j = 1, size(u%calls)
                            target = u%calls(j)%target
                            if (target > 1) call connect(nodes, i, target)
                        end do
                        cycle
                    end if
                    if (.not. allocated(u%bindings)) cycle
                    do j = 1, size(u%bindings)
                        associate(site => u%unit%sites(j), answer => u%bindings(j))
                            if (answer%kind /= procedure_binding .and. answer%kind /= type_binding) cycle
                            if (answer%owner <= 1) cycle
                            if (mode == query_extends) then
                                if (site%form == site_extends .and. answer%kind == type_binding) &
                                    call connect(nodes, answer%owner, i)
                                cycle
                            end if
                            if (answer%owner /= root) cycle
                            select case (site%form)
                            case (site_import)
                                role = event_import
                            case (site_extends)
                                role = event_extends
                            case (site_type)
                                role = event_declaration
                            case default
                                role = merge(event_constructor, event_call, answer%kind == type_binding)
                            end select
                            call emit(i, site%offset, nodes(i)%label, role, 1, root, .true.)
                        end associate
                    end do
                end associate
            end do
        end subroutine collect_edges

        recursive subroutine walk(id, level, from, last)
            integer, intent(in) :: id, level, from
            logical, intent(in) :: last
            integer :: i
            type(names) :: missing
            integer, allocatable :: offsets(:)

            associate(node => nodes(id), unit => self%units(id)%unit)
                if (visited(id) <= level) then
                    call emit(id, unit%offset, node%label, event_seen, level, from, last)
                    return
                end if
                visited(id) = level
                call emit(id, unit%offset, node%label, event_definition, level, from, last)
                if (level >= depth) return
                if (mode == query_callers) then
                    do i = 1, node%callers%count
                        call walk(node%callers%ids(i), level+1, id, i == node%callers%count)
                    end do
                    return
                end if
                if (mode == query_calls) call unresolved_calls(id, missing, offsets)
                do i = 1, node%calls%count
                    call walk(node%calls%ids(i), level+1, id, i == node%calls%count .and. missing%n == 0)
                end do
                do i = 1, missing%n
                    call emit(id, offsets(i), missing%list(i)%value, event_unresolved, level+1, id, i == missing%n)
                end do
            end associate
        end subroutine walk

        ! A component call cannot safely be attributed to a procedure
        ! just because the binding name matches its spelling.
        subroutine unresolved_calls(id, missing, offsets)
            integer, intent(in) :: id
            type(names), intent(out) :: missing
            integer, allocatable, intent(out) :: offsets(:)
            integer, allocatable :: larger(:)
            character(:), allocatable :: name
            integer :: i, previous

            associate(u => self%units(id))
                if (.not. allocated(u%bindings)) return
                do i = 1, size(u%bindings)
                    associate(site => u%unit%sites(i), binding => u%bindings(i))
                        if (site%form /= site_call .and. site%form /= site_dispatch) cycle
                        if (binding%kind == procedure_binding .and. binding%owner > 1) cycle
                        name = u%unit%spellings(site%first:site%last)
                        if (site%form == site_dispatch) name = '%'//name
                        if (binding%kind == ambiguous_binding) name = name//' (ambiguous)'
                        if (binding%kind == indirect_binding) name = name//' (indirect)'
                        previous = missing%n
                        call missing%add(name)
                        if (previous == missing%n) cycle
                        if (.not. allocated(offsets)) allocate(offsets(size(missing%list)))
                        if (missing%n > size(offsets)) then
                            allocate(larger(size(missing%list)))
                            larger(:previous) = offsets
                            call move_alloc(larger, offsets)
                        end if
                        offsets(missing%n) = site%offset
                    end associate
                end do
            end associate
        end subroutine unresolved_calls

        subroutine emit(id, offset, name, role, level, from, last)
            integer, intent(in) :: id, offset, role, level, from
            character(*), intent(in) :: name
            logical, intent(in) :: last
            integer :: f, line
            character(:), allocatable :: path, origin
            f = self%units(id)%file
            call self%files(f)%locations%locate(offset, path, line)
            origin = ''
            if (from > 0) origin = nodes(from)%label
            call callback%receive(name, role, origin, path, line, level, last)
        end subroutine emit
    end subroutine visit_mode
end module
