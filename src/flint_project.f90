! Query linked summaries without building documentation or retaining token views.
module flint_project
    use flint_statements, only: stmt_block, stmt_function, stmt_interface, stmt_procedure, stmt_program, stmt_subroutine, stmt_type
    use iso_fortran_env, only: error_unit
    use omp_lib, only: omp_get_max_threads, omp_get_num_procs
    use bulk_scanner, only: lower
    use inclusion, only: source_locations, summarize_includes
    use inclusion, only: include_policy
    use preprocessing, only: string, options
    use frontend, only: source_file, analysis_request, analyze_file
    use project, only: project_file, project_unit, unit_model, collect_project, names
    use project, only: site_call, site_import, site_extends, site_type, site_dispatch
    use symbols, only: procedure_binding, type_binding, ambiguous_binding, indirect_binding
    use graphs, only: graph_node, connect
    implicit none
    private
    public :: project_index, string, options, include_policy, project_visitor
    integer, parameter, public :: query_calls=1, query_callers=2, query_uses=3, query_extends=4
    character(7), parameter, public :: query_label(*) = [character(7) :: 'calls','callers','uses','extends']
    integer, parameter, public :: event_definition=1, event_seen=2, event_ambiguous=3, event_unresolved=4, &
        event_import=5, event_extends=6, event_declaration=7, event_call=8, event_constructor=9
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
        subroutine coded_event(self,name,role,parent,path,line,level,last)
            import project_event_visitor
            class(project_event_visitor), intent(inout) :: self
            character(*), intent(in) :: name,parent,path
            integer, intent(in) :: role,line,level
            logical, intent(in) :: last
        end subroutine
        subroutine project_event(self,name,role,parent,path,line,level,last)
            import project_visitor
            class(project_visitor), intent(inout) :: self
            character(*), intent(in) :: name,role,parent,path
            integer, intent(in) :: line,level
            logical, intent(in) :: last
        end subroutine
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
        type(summary), allocatable :: files(:)
        type(unit_model) :: external
        type(project_unit), allocatable :: units(:)
    contains
        procedure :: build
        procedure, private :: visit_named, visit_mode
        generic :: visit => visit_named, visit_mode
    end type
contains
    subroutine deliver_label(self,name,role,parent,path,line,level,last)
        class(project_visitor), intent(inout) :: self
        character(*), intent(in) :: name,parent,path
        integer, intent(in) :: role,line,level
        logical, intent(in) :: last
        call self%accept(name,trim(event_label(role)),parent,path,line,level,last)
    end subroutine

    logical function owned(self,name)
        class(primary_only), intent(in) :: self
        character(*), intent(in) :: name
        owned=.false.
    end function

    subroutine scan(path,config,file,policy)
        class(include_policy), intent(in) :: policy
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(summary), intent(out) :: file
        type(source_file) :: source
        logical :: ok
        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),source,ok)
        if (.not.ok) return
        call summarize_includes(path,source,config,policy,file%project_file,file%locations,ok)
        if (.not.ok) then
            write(error_unit,'(a)') 'Cannot summarize '//path
            return
        end if
    end subroutine

    subroutine build(self,paths,config,ok,includes)
        class(project_index), target, intent(out) :: self
        type(string), intent(in) :: paths(:)
        type(options), intent(in) :: config
        logical, intent(out) :: ok
        class(include_policy), optional, target, intent(in) :: includes
        type(primary_only), target :: default_policy
        class(include_policy), pointer :: policy
        integer :: i,workers
        ok=.false.
        if (size(paths)==0) return
        policy=>default_policy
        if (present(includes)) policy=>includes
        workers=max(1,min(size(paths),omp_get_max_threads(),omp_get_num_procs(),6))
        allocate(self%files(size(paths)))
        !$omp parallel do schedule(dynamic) num_threads(workers)
        do i=1,size(paths)
            call scan(paths(i)%value,config,self%files(i),policy)
        end do
        !$omp end parallel do
        if (any(.not.self%files%complete)) return
        call collect_project(self%files,self%external,self%units,ok)
    end subroutine

    subroutine visit_named(self,command,query,depth,callback,status)
        class(project_index), intent(in) :: self
        character(*), intent(in) :: command,query
        integer, intent(in) :: depth
        integer, intent(out) :: status
        class(project_event_visitor), intent(inout) :: callback
        call self%visit_mode(findloc(query_label,command,dim=1),query,depth,callback,status)
    end subroutine

    subroutine visit_mode(self,mode,query,depth,callback,status)
        class(project_index), intent(in) :: self
        integer, intent(in) :: mode,depth
        character(*), intent(in) :: query
        integer, intent(out) :: status
        class(project_event_visitor), intent(inout) :: callback
        type(graph_node), allocatable :: nodes(:)
        integer, allocatable :: visited(:)
        integer :: i,j,k,parent,root,hits
        integer :: kind
        character(:), allocatable :: label,key
        status=2
        if (mode<1.or.mode>size(query_label)) return
        key=lower(query)
        allocate(nodes(size(self%units)))
        hits=0
        do i=2,size(self%units)
            associate(u=>self%units(i))
                label=u%unit%name
                if (u%unit%kind==stmt_block) label='(block)'
                parent=u%parent
                if (parent>1.and.u%root/=i) label=nodes(parent)%label//'::'//label
                nodes(i)%label=label
                nodes(i)%key=lower(label)
                if (u%root==0.or.u%unit%body) cycle
                if (key/=u%key.and.key/=nodes(i)%key) cycle
                select case(u%unit%kind)
                case (stmt_type)
                    if (mode/=query_extends.and.mode/=query_uses) cycle
                case (stmt_function,stmt_subroutine,stmt_procedure,stmt_interface,stmt_program)
                    if (mode==query_extends) cycle
                case default
                    cycle
                end select
                hits=hits+1
                nodes(i)%root=.true.
                root=i
            end associate
        end do
        if (hits==0) then
            status=1
            return
        else if (hits>1) then
            do i=2,size(self%units)
                if (nodes(i)%root) call emit(i,self%units(i)%unit%offset,nodes(i)%label,event_ambiguous,0,0,.true.)
            end do
            return
        end if
        status=0
        do i=2,size(self%units)
            associate(u=>self%units(i))
                if (mode==query_calls.or.mode==query_callers) then
                    do j=1,size(u%calls)
                        k=u%calls(j)%target
                        if (k>1) call connect(nodes,i,k)
                    end do
                    cycle
                end if
                if (.not.allocated(u%bindings)) cycle
                do j=1,size(u%bindings)
                    associate(site=>u%unit%sites(j),answer=>u%bindings(j))
                        if (answer%kind/=procedure_binding.and.answer%kind/=type_binding) cycle
                        if (answer%owner<=1) cycle
                        if (mode==query_extends) then
                            if (site%form == site_extends .and. answer%kind == type_binding) call connect(nodes,answer%owner,i)
                            cycle
                        end if
                        if (answer%owner/=root) cycle
                        select case(site%form)
                        case (site_import)
                            kind=event_import
                        case (site_extends)
                            kind=event_extends
                        case (site_type)
                            kind=event_declaration
                        case default
                            kind=event_call
                            if (answer%kind==type_binding) kind=event_constructor
                        end select
                        call emit(i,site%offset,nodes(i)%label,kind,1,root,.true.)
                    end associate
                end do
            end associate
        end do
        if (mode==query_uses) return
        allocate(visited(size(self%units)),source=huge(1))
        call walk(root,0,0,.true.)
    contains
        recursive subroutine walk(id,level,from,last)
            integer, intent(in) :: id,level,from
            logical, intent(in) :: last
            integer :: h,total,child
            integer, allocatable :: children(:)
            character(:), allocatable :: name
            type(names) :: missing
            integer, allocatable :: offsets(:)
            if (visited(id)<=level) then
                call emit(id,self%units(id)%unit%offset,nodes(id)%label,event_seen,level,from,last)
                return
            end if
            visited(id)=level
            call emit(id,self%units(id)%unit%offset,nodes(id)%label,event_definition,level,from,last)
            if (level>=depth) return
            if (mode==query_callers) then
                if (allocated(nodes(id)%callers)) children=nodes(id)%callers
            else
                if (allocated(nodes(id)%calls)) children=nodes(id)%calls
            end if
            if (.not.allocated(children)) allocate(children(0))
            ! A component call cannot safely be attributed to a procedure
            ! just because the binding name matches its spelling.
            if (mode==query_calls.and.allocated(self%units(id)%bindings)) then
                associate(u=>self%units(id))
                    allocate(offsets(size(u%bindings)))
                    do h=1,size(u%bindings)
                        associate(s=>u%unit%sites(h),b=>u%bindings(h))
                            if (s%form /= site_call .and. s%form /= site_dispatch) cycle
                            if (b%kind==procedure_binding.and.b%owner>1) cycle
                            name=u%unit%spellings(s%first:s%last)
                            if (s%form == site_dispatch) name='%'//name
                            if (b%kind==ambiguous_binding) name=name//' (ambiguous)'
                            if (b%kind==indirect_binding) name=name//' (indirect)'
                            if (missing%has(name)) cycle
                            call missing%add(name)
                            offsets(missing%n)=s%offset
                        end associate
                    end do
                end associate
            end if
            total=size(children)+missing%n
            do h=1,total
                if (h<=size(children)) then
                    child=children(h)
                    call walk(child,level+1,id,h==total)
                else
                    child=h-size(children)
                    call emit(id,offsets(child),missing%list(child)%value,event_unresolved,level+1,id,h==total)
                end if
            end do
        end subroutine

        subroutine emit(id,offset,name,role,level,from,last)
            integer, intent(in) :: id,offset,role,level,from
            character(*), intent(in) :: name
            logical, intent(in) :: last
            integer :: f,line
            character(:), allocatable :: path,origin
            f=self%units(id)%file
            call self%files(f)%locations%locate(offset,path,line)
            origin=''
            if (from>0) origin=nodes(from)%label
            call callback%receive(name,role,origin,path,line,level,last)
        end subroutine
    end subroutine
end module
