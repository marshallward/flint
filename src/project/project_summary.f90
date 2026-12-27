! Capture one semantic view before linking. Only callers requesting source
! correspondence retain statement tables and included header indices.
module project_summary
    use storage_layouts, only: measure_storage
    use flint_statements, only: stmt_equivalence
    use array_characteristics, only: array_info
    use array_values, only: resolved_facts
    use declared_types, only: declaration_facts
    use kind_queries, only: kind_query, read_query
    use procedure_interfaces, only: read_interface
    use flint_statements, only: stmt_subroutine, stmt_end
    use declared_types, only: attributes_known, whole
    use flint_statements, only: stmt_function, stmt_program, stmt_module,stmt_submodule, stmt_type
    use bulk_scanner, only: lower
    use preprocessing, only: macro_history
    use frontend, only: source_index, index_buffer
    use expansion, only: semantic_source, expansion_workspace
    use syntax, only: statement, classify
    use declarations, only: spelling, group_end, span
    use attribute_objects, only: object_list, attribute_object, read_objects
    use action_syntax, only: call_spec, read_call
    use declared_types, only: declared_length, string_type
    use declarations, only: attr_unknown, attr_public, attr_private, attr_external, attr_intrinsic
    use symbols, only: local_names
    use declared_types, only: entity_ref, declared_entity, declared_rank, type_specification, read_specification, &
                              unknown, function_header, argument_lists, numeric_type
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_rename, use_generic, &
                                 import_spec, read_import, isolated_interface, restricts_host, import_none
    use project_names, only: names
    use statement_forms, only: statement_form, read_form
    use association_syntax, only: assignment_generic
    use project_model, only: project_file, unit_model, call_site, object_info, object_type, default_kind, double_kind
    use project_model, only: site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
    use flint_statements, only: stmt_block, stmt_call, stmt_contains, stmt_declaration, stmt_dimension, stmt_external, &
        stmt_final, stmt_generic, stmt_interface, stmt_intrinsic, stmt_private, &
        stmt_procedure, stmt_public, stmt_use, stmt_import, stmt_allocatable, stmt_pointer, stmt_target, stmt_common
    implicit none
    private
    public :: summarize, project_map, source_map

    ! Optional source correspondence for consumers attaching annotations.
    type source_map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:)
    end type

    type header_map
        integer :: parent = 0
        type(source_index) :: idx
        type(project_file) :: file
        type(source_map) :: map
    end type

    type, extends(source_map) :: project_map
        type(header_map), allocatable :: headers(:)
    end type
contains
    subroutine summarize(view,file,ok,map,history,operands,navigation,types,declarations_only,references)
        type(semantic_source), intent(in) :: view
        class(project_file), intent(out) :: file
        logical, intent(out) :: ok
        type(project_map), optional, intent(out) :: map
        type(macro_history), optional, intent(in) :: history
        logical, optional, intent(in) :: operands
        logical, optional, intent(in) :: navigation,types,declarations_only,references
        type(project_map) :: work
        type(expansion_workspace) :: scratch
        type(header_map) :: temporary
        integer :: i,s,p,n

        n = 0
        if (present(history)) n = history%included
        ! Typed sites must all refer to the same snapshot. Use
        ! compose_includes before requesting types for included sources.
        ok = .false.
        if (present(types)) then
            if (types .and. n > 0) return
        end if
        call summarize_source(view, file, ok, work%source_map, .true., operands, navigation, types, declarations_only)
        if (.not. ok) return
        if (present(references)) then
            if (references) call collect_references(view,work%source_map,file)
        end if
        if (present(map)) allocate(work%headers(n))
        s = 1
        do i=1,n
            associate(h => history%includes(i),st => work%st)
                ! Insertion offsets are nondecreasing, including nested
                ! headers. The next statement (even END) identifies the owner.
                do while(s < size(view%stmt))
                    if (view%stmt(s) /= view%stmt(s+1)) then
                        if (view%source_lo(view%stmt(s)+1) >= h%offset) exit
                    end if
                    s = s + 1
                end do
                if (s >= size(view%stmt)) exit
                p = work%owner(st(s)%scope)
                if (p == 0) cycle
            end associate
            ! Only annotation clients retain header views. For binding
            ! summaries release each index as soon as its facts are merged.
            if (present(map)) then
                call summarize_header(work%headers(i))
            else
                call summarize_header(temporary)
            end if
            if (.not. ok) return
        end do
        if (present(map)) then
            call move_alloc(work%headers, map%headers)
            call move_alloc(work%st, map%st)
            call move_alloc(work%args, map%args)
            call move_alloc(work%owner, map%owner)
        end if
        file%complete = .true.
    contains
        subroutine summarize_header(part)
            type(header_map), intent(out) :: part
            integer :: j
            associate(h => history%includes(i))
                call index_buffer(h%path, h%text, part%idx, ok, standard=.false., physical_units=.false., &
                                  mask=h%mask, macros=history, timeline=h%timeline, workspace=scratch, &
                                  fixed=history%fixed, fixed_length=history%fixed_length,selected=h%selected)
            end associate
            if (.not. ok .or. part%idx%statements == 0) return
            call summarize_source(part%idx%view, part%file, ok, part%map, .false.)
            if (.not. ok) return
            part%parent = p
            associate(d => file%units(p),included => part%file%units(0))
                do j=1,included%objects%n
                    call add_object(d, included%objects%list(j)%value, included%facts(j))
                end do
                call merge_names(d%externals, included%externals)
                call merge_names(d%intrinsics, included%intrinsics)
                call merge_names(d%exports, included%exports)
                call merge_names(d%hidden, included%hidden)
            end associate
        end subroutine

        subroutine merge_names(dest,src)
            type(names), intent(inout) :: dest
            type(names), intent(in) :: src
            integer :: j
            do j=1,src%n
                call dest%add(src%list(j)%value)
            end do
        end subroutine
    end subroutine

    subroutine add_object(d,key,facts,info)
        type(unit_model), intent(inout) :: d
        character(*), intent(in) :: key
        type(object_info), intent(in) :: facts
        type(object_type), optional, intent(in) :: info
        type(object_info), allocatable :: larger(:)
        type(object_type), allocatable :: more(:)
        integer :: slot, prior, prior_rank
        logical :: shaped, attribute_only
        prior = d%objects%n
        call d%objects%add(key, slot)
        if (.not. allocated(d%facts)) allocate(d%facts(4))
        if (slot > size(d%facts)) then
            allocate(larger(2*size(d%facts)))
            larger(:size(d%facts)) = d%facts
            call move_alloc(larger, d%facts)
        end if
        ! A standalone shape can precede the type declaration.
        shaped = slot <= prior .and. .not. d%facts(slot)%scalar_type_only
        attribute_only = slot <= prior .and. d%facts(slot)%declaration == 0
        d%facts(slot) = facts
        if (shaped) d%facts(slot)%scalar_type_only = .false.
        if (allocated(d%types)) then
            if (.not. allocated(d%types%objects)) then
                allocate(d%types%objects(size(d%facts)))
            else if (size(d%types%objects) < slot) then
                allocate(more(size(d%facts)))
                more(:prior) = d%types%objects
                call move_alloc(more, d%types%objects)
            end if
            if (present(info)) then
                prior_rank = d%types%objects(slot)%rank
                d%types%objects(slot) = info
                if (attribute_only) d%types%objects(slot)%rank = prior_rank
            end if
        end if
    end subroutine

    ! Keep one spelling per scope, including callbacks, procedure pointers
    ! and specification expressions. The linker resolves them after capture.
    subroutine collect_references(v,map,file)
        type(semantic_source), intent(in) :: v
        type(source_map), intent(in) :: map
        class(project_file), intent(inout) :: file
        integer :: s,t,p,first
        character(:), allocatable :: key
        allocate(file%references(ubound(file%units,1)))
        do s=1,size(v%stmt)-1
            associate(item=>map%st(s))
                if (any(item%kind==[stmt_end,stmt_public,stmt_private,stmt_use])) cycle
                p=map%owner(item%scope)
                if (map%owner(s)>0) p=map%owner(s)
                ! Generic specifics and type binding targets are names
                ! in the host, even when the interface itself is unnamed.
                if (p==0) cycle
                if (any(file%units(p)%kind==[stmt_interface,stmt_type])) p=file%units(p)%parent
                if (p==0) cycle
                first=item%code
                do t=first,v%stmt(s+1)
                    if (v%hash(t)==0.or.t==item%name) cycle
                    if (t>first) then
                        if (spelling(v%text,v%lo,v%hi,t-1)=='%') cycle
                    end if
                    key=transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                    call file%references(p)%add(lower(key))
                end do
            end associate
        end do
    end subroutine

    subroutine summarize_source(view,file,ok,map,main_file,operands,navigation,types,declarations_only)
        logical, intent(in) :: main_file
        logical, optional, intent(in) :: operands,navigation,types,declarations_only
        type(semantic_source), target, intent(in) :: view
        class(project_file), intent(inout) :: file
        logical, intent(out) :: ok
        type(source_map), intent(out) :: map
        type(statement), allocatable :: st(:)
        type(local_names) :: locals
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:),wildcards(:)
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        integer :: s, p, a, j, k, last, binding_part
        logical :: include_operands, relations, typed, executable

        ok = .false.
        file%snapshot = view%snapshot
        include_operands = .false.
        relations = .false.
        typed = .false.
        if (present(types)) typed = types
        executable = .true.
        if (present(declarations_only)) executable = .not. declarations_only
        if (present(navigation)) relations = navigation
        if (present(operands)) include_operands = operands
        text => view%text
        lo => view%lo
        hi => view%hi
        hash => view%hash
        stmt => view%stmt
        call classify(text, lo, hi, hash, stmt, view%units, st)
        if (typed) call locals%build(st,hash,view,linked=.true.)
        call argument_lists(text, lo, hi, stmt, st, args)

        call prepare_units(ok)
        if (.not. ok) return
        binding_part = -1
        do s=1,size(stmt)-1
            p = owner(st(s)%scope)
            last = stmt(s+1)
            a = st(s)%code
            if (a > last) cycle
            if (owner(s) > 0) then
                call record_opening(s, p, a, last)
                cycle
            end if
            associate(d => file%units(p))
                select case(st(s)%kind)
                case (stmt_contains)
                    if (d%kind == stmt_type) binding_part = p
                case (stmt_public, stmt_private)
                    ! PRIVATE after CONTAINS governs type-bound procedures.
                    if (p == binding_part) cycle
                    if (a == last) d%default_public = st(s)%kind == stmt_public
                    do j=a+1,last
                        if (hash(j) == 0) cycle
                        if (assignment_generic(view,j,last)) then
                            if (st(s)%kind==stmt_public) call d%exports%add('assignment(=)')
                            if (st(s)%kind==stmt_private) call d%hidden%add('assignment(=)')
                            cycle
                        end if
                        if (st(s)%kind == stmt_public) then
                            call d%exports%add(lower(token(j)))
                        else
                            call d%hidden%add(lower(token(j)))
                        end if
                    end do
                case (stmt_use)
                    call record_use(d, a, last, wildcards(p))
                case (stmt_import)
                    call record_import(d, read_import(view, a, last))
                case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer, stmt_common)
                    call record_shapes(d)
                    if (typed.and.p>0.and.st(s)%kind==stmt_common.and..not.allocated(d%layout)) allocate(d%layout)
                case (stmt_equivalence)
                    if (typed.and.p>0.and..not.allocated(d%layout)) allocate(d%layout)
                case (stmt_declaration)
                    call declare(d)
                    if (include_operands) then
                        do k=1,size(st(s)%decl%entities)
                            associate(init => st(s)%decl%entities(k)%initialization)
                                if (init%first == 0) cycle
                                if (count(text(lo(init%first+1:init%last)+1) == '+') < 2) cycle
                                call collect_sites(init%first+1, init%last)
                            end associate
                        end do
                    end if
                case (stmt_procedure, stmt_generic, stmt_final)
                    if (d%kind == stmt_interface) call record_specifics(d, a, last)
                    if (typed.and.d%kind==stmt_type.and.st(s)%kind==stmt_generic) call bound_assignment(d)
                case (stmt_external, stmt_intrinsic)
                    do j=a+1,last
                        if (hash(j) == 0) cycle
                        if (st(s)%kind == stmt_external) then
                            call d%externals%add(lower(token(j)))
                        else
                            call d%intrinsics%add(lower(token(j)))
                        end if
                    end do
                case default
                    if (.not.executable .or. .not.st(s)%may_execute) cycle
                    call collect_sites(a+1, last)
                end select
            end associate
        end do
        ! Resolve RESULT after collecting all declarators. Prefix types
        ! use the same object slots, selector pool and linked type sites.
        if (typed) then
            do p=1,ubound(file%units, 1)
                associate(d => file%units(p))
                    if (allocated(d%layout)) call measure_storage(view,st,locals,d%opening,d%layout)
                    if (d%kind /= stmt_function.and.d%kind /= stmt_subroutine) cycle
                    s = d%opening
                    if (d%kind==stmt_function) call record_result(d)
                    if (.not.allocated(d%types)) allocate(d%types)
                    allocate(d%types%interface)
                    call read_interface(view,st,s,d%types%interface,locals)
                end associate
            end do
        end if
        call move_alloc(st, map%st)
        call move_alloc(args, map%args)
        call move_alloc(owner, map%owner)
    contains
        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value = transfer(text(lo(idx)+1:hi(idx)), value)
        end function

        ! Assign slots before visiting the bodies. Headerless main programs
        ! have synthetic scope IDs beyond the physical statement table.
        subroutine prepare_units(complete)
            logical, intent(out) :: complete
            integer :: i, scope, implicit_mains, n, cursor
            type(use_spec) :: spec
            type(use_item) :: item

            complete = .false.
            allocate(owner(0:ubound(st, 1)), source=0)
            n = 0
            if (main_file) then
                do i=size(stmt),ubound(st, 1)
                    n = n + 1
                    owner(i) = n
                end do
            end if
            implicit_mains = n
            do i=1,size(stmt)-1
                if (st(i)%name > 0 .or. st(i)%kind == stmt_interface .or. st(i)%kind == stmt_block) then
                    if (st(i)%closing == 0) return
                    n = n + 1
                    owner(i) = n
                end if
            end do
            allocate(file%units(0:n))
            ! Size each scope's imports once. Appending with an
            ! array constructor repeatedly deep-copies nested exclusion lists.
            allocate(wildcards(0:n), source=0)
            do i=1,size(stmt)-1
                if (st(i)%kind /= stmt_use) cycle
                spec = read_use(view, st(i)%code, stmt(i+1))
                if (spec%module_token == 0) cycle
                scope = owner(st(i)%scope)
                if (spec%wildcard()) wildcards(scope) = wildcards(scope) + 1
                cursor = spec%list%first
                associate(imports => file%units(scope)%imports)
                    do while (next_use_item(view, spec, cursor, item))
                        if (item%kind == use_name .or. item%kind == use_rename.or.assignment_import(item)) &
                            imports%n = imports%n + 1
                    end do
                end associate
            end do
            do scope=0,n
                if (wildcards(scope) > 0) allocate(file%units(scope)%uses(wildcards(scope)))
                associate(imports => file%units(scope)%imports)
                    if (imports%n > 0) allocate(imports%list(imports%n))
                    imports%n = 0
                end associate
            end do
            wildcards = 0
            do i=1,implicit_mains
                file%units(i)%opening = size(stmt) + i - 1
                file%units(i)%name = '(unnamed)'
                file%units(i)%kind = stmt_program
                file%units(i)%offset = view%source_lo(st(size(stmt)+i-1)%code)
            end do
            file%units(0)%name = 'External'
            file%units(0)%kind = stmt_external
            complete = .true.
        end subroutine prepare_units

        subroutine record_opening(statement_id, parent, first, finish)
            integer, intent(in) :: statement_id, parent, first, finish
            integer :: name_token, j
            character(:), allocatable :: word

            associate(d => file%units(owner(statement_id)))
                d%opening = statement_id
                d%parent = parent
                d%offset = view%source_lo(first)
                d%kind = st(statement_id)%kind
                d%name = ''
                name_token = st(statement_id)%name
                if (name_token > 0) d%name = token(name_token)
                if (d%kind == stmt_function) then
                    ! Only explicit intrinsic type prefixes. Do not
                    ! infer a result from a name inside a selector.
                    do j=first,name_token-2
                        word = spelling(text, lo, hi, j)
                        if (word == '(') exit
                        d%result_numeric = numeric_type(word)
                        if (d%result_numeric /= 0) exit
                    end do
                end if
                if (d%kind == stmt_submodule) then
                    d%host = lower(token(first+2))
                    d%name = token(first+2)//'@'//d%name
                    if (finish == first + 6) d%host = d%host//'@'//lower(token(first+4))
                end if
                d%abstract = spelling(text, lo, hi, first) == 'abstract'
                if (d%kind == stmt_type) then
                    do j=first+1,name_token-1
                        if (token(j-1) /= ',') cycle
                        select case(spelling(text, lo, hi, j))
                        case ('abstract')
                            d%abstract = .true.
                        case ('public')
                            call file%units(parent)%exports%add(lower(d%name))
                        case ('private')
                            call file%units(parent)%hidden%add(lower(d%name))
                        case ('extends')
                            if (.not. relations .or. j + 3 >= name_token .or. parent == 0) cycle
                            if (token(j+1) == '(' .and. hash(j+2) /= 0 .and. token(j+3) == ')') &
                                call add_site(d, j+2, site_extends)
                        end select
                    end do
                end if
                if (d%kind == stmt_interface .and. name_token > 0) then
                    do j=name_token+1,finish
                        d%name = d%name//token(j)
                    end do
                end if
                if (file%units(parent)%kind == stmt_interface) then
                    d%body = .true.
                    d%module_interface=.not.isolated_interface(view, st(statement_id), statement_id)
                    if (.not.d%module_interface) allocate(d%host_names)
                    d%abstract = file%units(parent)%abstract
                    call file%units(parent)%specifics%add(lower(d%name))
                    d%parent = file%units(parent)%parent
                end if
                if (args(statement_id)%first > 0) then
                    do j=args(statement_id)%first,args(statement_id)%last
                        if (hash(j) /= 0) call d%args%add(lower(token(j)))
                    end do
                end if
            end associate
        end subroutine record_opening

        subroutine record_import(d, spec)
            type(unit_model), intent(inout) :: d
            type(import_spec), intent(in) :: spec
            integer :: t

            if (.not. restricts_host(spec, allocated(d%host_names))) then
                if (allocated(d%host_names)) deallocate(d%host_names)
                return
            end if
            if (spec%mode == import_none .and. allocated(d%host_names)) deallocate(d%host_names)
            if (.not. allocated(d%host_names)) allocate(d%host_names)
            if (spec%names%first == 0) return
            do t = spec%names%first, spec%names%last, 2
                call d%host_names%add(lower(token(t)))
            end do
        end subroutine record_import

        logical function assignment_import(item)
            type(use_item), intent(in) :: item
            assignment_import=.false.
            if (item%kind/=use_generic) return
            assignment_import=assignment_generic(view,item%local%first,item%local%last)
        end function

        ! An unrestricted USE with renames excludes the remote spellings
        ! from wildcard lookup. Explicit imports keep both spellings.
        subroutine record_use(d, first, finish, count_used)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: first, finish
            integer, intent(inout) :: count_used
            integer :: cursor
            type(use_spec) :: spec
            type(use_item) :: item
            logical :: unrestricted
            character(:), allocatable :: module_name, local_name, remote_name

            spec = read_use(view, first, finish)
            if (spec%module_token == 0) return
            module_name = lower(token(spec%module_token))
            unrestricted = spec%wildcard()
            if (unrestricted) then
                count_used = count_used + 1
                d%uses(count_used)%module_name = module_name
                d%uses(count_used)%preference = spec%preference
                d%uses(count_used)%standard = spec%standard
            end if
            cursor = spec%list%first
            do while (next_use_item(view, spec, cursor, item))
                if (assignment_import(item)) then
                    local_name='assignment(=)'
                    remote_name=local_name
                else
                    if (item%kind /= use_name .and. item%kind /= use_rename) cycle
                    local_name = lower(token(item%local%first))
                    remote_name = lower(token(item%remote%first))
                    if (relations) call add_site(d, item%local%first, site_import)
                end if
                d%imports%n = d%imports%n + 1
                associate(entry => d%imports%list(d%imports%n))
                    entry%local = local_name
                    entry%module_name = module_name
                    entry%remote = remote_name
                    entry%preference = spec%preference
                end associate
                if (unrestricted) call d%uses(count_used)%excluded%add(remote_name)
            end do
        end subroutine record_use

        ! Keep only concrete public assignment targets. Binding names
        ! are local to the type; procedure names live in its host.
        subroutine bound_assignment(d)
            type(unit_model), intent(inout) :: d
            type(statement_form) :: generic,binding
            integer :: i,j,k,t,opening
            logical :: visible,matched
            call read_form(view,st,s,generic)
            if (.not.generic%complete) return
            opening=st(s)%scope
            if (st(opening)%closing<=opening) return
            visible=.true.
            matched=.false.
            do i=opening+1,s-1
                if (st(i)%kind==stmt_contains) visible=.true.
                if (st(i)%kind==stmt_private) visible=.false.
            end do
            do i=1,generic%count
                associate(part=>generic%parts(i))
                    select case(part%role)
                    case('access')
                        visible=lower(token(part%tokens%first))=='public'
                    case('generic')
                        matched=assignment_generic(view,part%tokens%first,part%tokens%last)
                    end select
                end associate
            end do
            if (.not.matched.or..not.visible) return
            if (.not.allocated(d%types)) allocate(d%types)
            if (.not.allocated(d%types%assignments)) allocate(d%types%assignments)
            do i=1,generic%count
                if (generic%parts(i)%role/='specific') cycle
                t=generic%parts(i)%tokens%first
                search: do j=opening+1,st(opening)%closing-1
                    if (st(j)%kind/=stmt_procedure) cycle
                    call read_form(view,st,j,binding)
                    if (.not.binding%complete.or.binding%rule/=749) cycle
                    do k=1,binding%count
                        associate(part=>binding%parts(k))
                            if (part%role=='interface') cycle search
                            if (part%role=='binding_attr') then
                                if (lower(token(part%tokens%first))=='nopass') cycle search
                            end if
                            if (part%role/='binding') cycle
                            if (lower(token(part%tokens%first))/=lower(token(t))) cycle
                            call d%types%assignments%add(lower(token(part%tokens%last)))
                            exit search
                        end associate
                    end do
                end do search
                ! An inherited or deferred binding prevents unique selection.
                if (j>=st(opening)%closing) d%types%incomplete_assignment=.true.
            end do
        end subroutine

        subroutine record_specifics(d, first, finish)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: first, finish
            integer :: start, i

            start = first + 1
            do i=start,finish
                if (token(i) == '::' .or. spelling(text, lo, hi, i) == 'procedure') start = i + 1
            end do
            do i=start,finish
                if (hash(i) == 0) cycle
                if (i > start) then
                    if (token(i-1) /= ',') cycle
                end if
                call d%specifics%add(lower(token(i)))
            end do
        end subroutine record_specifics

        subroutine record_shapes(d)
            type(unit_model), intent(inout) :: d
            type(entity_ref) :: ref
            type(object_list) :: objects
            type(attribute_object) :: object
            integer :: slot
            character(:), allocatable :: key

            objects = read_objects(view, st(s), s)
            do while (objects%next(view, object))
                if (object%shape%first == 0) cycle
                if (typed .and. .not. allocated(d%types)) allocate(d%types)
                key = lower(token(object%name))
                slot = d%objects%locate(key)
                if (slot == 0) then
                    call add_object(d, key, object_info())
                    slot = d%objects%n
                end if
                d%facts(slot)%scalar_type_only = .false.
                if (typed) then
                    ref=locals%find(text,lo,hi,hash,object%name,st(s)%scope,.false.)
                    d%types%objects(slot)%rank=declared_rank(view,st,ref,names=locals)
                end if
            end do
        end subroutine record_shapes

        subroutine record_result(d)
            type(unit_model), intent(inout) :: d
            character(:), allocatable :: key
            type(type_specification) :: spec
            type(object_type) :: info
            integer :: t,slot
            logical :: elemental
            call function_header(view, st(s), s, t, spec, elemental)
            if (t == 0) return
            if (.not. allocated(d%types)) allocate(d%types)
            d%types%elemental = elemental
            key = lower(token(t))
            slot = d%objects%locate(key)
            if (spec%category /= unknown) then
                call store_spec(d, spec, info)
                info%rank = 0
                if (main_file) info%name_token=t
                call add_object(d, key, object_info(declaration=s), info)
                slot = d%objects%locate(key)
            end if
            d%types%result_slot = slot
        end subroutine

        subroutine store_spec(d,spec,info)
            type(unit_model), intent(inout) :: d
            type(type_specification), intent(in) :: spec
            type(object_type), intent(out) :: info
            integer :: t
            if (spec%type_name /= 0) then
                call add_site(d, spec%type_name, site_type)
                info%site = d%count
            end if
            if (.not. typed) return
            if (.not. allocated(d%types)) allocate(d%types)
            info%category = spec%category
            info%storage_bytes=spec%storage_bytes
            info%char_length=spec%char_length
            if (spec%default_kind) info%kind = default_kind
            if (spec%double_precision) info%kind = double_kind
            t = spec%selector%first
            if (t > 0) then
                call store_query(d,spec%selector,info%kind)
                if (info%kind==0) then
                    call store_selector(d%types%selectors,t,spec%selector%last,info%kind)
                else
                    associate(q=>d%types%queries(double_kind-info%kind))
                        call store_selector(d%types%selectors,t,spec%selector%last,q%spelling)
                    end associate
                end if
            end if
        end subroutine

        ! Negative slots below the two built-in kinds identify owned
        ! inquiries. No provider token index survives the summary.
        subroutine store_query(d,tokens,slot)
            type(unit_model), intent(inout) :: d
            type(span), intent(in) :: tokens
            integer, intent(out) :: slot
            type(kind_query) :: q
            type(kind_query), allocatable :: more(:)
            slot=0
            q=read_query(view,tokens)
            if (q%id==0) return
            associate(pool=>d%types)
                if (.not.allocated(pool%queries)) allocate(pool%queries(4))
                if (pool%nqueries==size(pool%queries)) then
                    allocate(more(2*pool%nqueries))
                    more(:pool%nqueries)=pool%queries
                    call move_alloc(more,pool%queries)
                end if
                pool%nqueries=pool%nqueries+1
                pool%queries(pool%nqueries)=q
                slot=double_kind-pool%nqueries
            end associate
        end subroutine

        subroutine declare(d)
            type(unit_model), intent(inout) :: d
            type(entity_ref) :: ref
            type(declaration_facts) :: local
            type(array_info) :: bounds
            character(:), allocatable :: key
            integer :: h, access
            logical :: external,intrinsic
            type(object_info) :: facts
            type(object_type) :: info
            type(type_specification) :: spec
            access = attr_unknown
            external = .false.
            intrinsic = .false.
            associate(decl => st(s)%decl)
                if (typed .or. relations) then
                    spec = read_specification(view, decl%spec%first, decl%spec%last)
                    call store_spec(d, spec, info)
                end if
                facts%numeric = numeric_type(spelling(text, lo, hi, decl%spec%first))
                if (main_file) facts%declaration = s
                facts%indirect = decl%is_procedure
                do h=1,size(decl%attributes)
                    select case (decl%attributes(h)%kind)
                    case (attr_public, attr_private)
                        access = decl%attributes(h)%kind
                    case (attr_external)
                        external = .true.
                    case (attr_intrinsic)
                        intrinsic = .true.
                    end select
                end do
                do h=1,size(decl%entities)
                    if (typed .and. main_file) info%name_token = decl%entities(h)%tokens%first
                    if (typed) then
                        ref=locals%find(text,lo,hi,hash,decl%entities(h)%tokens%first,st(s)%scope,.false.)
                        if (ref%statement/=s.or.ref%entity/=h) ref=declared_entity(st,s,h)
                        if (allocated(info%bounds)) deallocate(info%bounds)
                        if (d%kind==stmt_module.or.d%kind==stmt_submodule) then
                            call resolved_facts(view,st,locals,ref,local,bounds,pending=info%pending)
                        else
                            call resolved_facts(view,st,locals,ref,local,bounds)
                        end if
                        info%rank=local%rank
                        info%attributes=local%attributes
                        if (local%rank>0.or.bounds%corank/=0.or.allocated(info%pending).or. &
                            (ref%constant_value%first/=0.and.info%category==whole)) then
                            allocate(info%bounds,source=bounds)
                        end if
                        if (info%category==string_type) info%char_length=declared_length(view, &
                            decl%entities(h)%length_spec(),spec%char_length)
                        info%initializer=0
                        if (decl%is_parameter.and.info%category==whole.and.info%rank==0) then
                            associate(init=>decl%entities(h)%initialization)
                                if (init%first>0.and.init%last==init%first+1) then
                                    call store_selector(d%types%selectors,init%last,init%last,info%initializer)
                                else if (init%first>0) then
                                    call store_query(d,span(init%first+1,init%last),info%initializer)
                                end if
                            end associate
                        end if
                        ! Separate attribute statements need not be in this summary.
                        info%attributes = ior(spec%attributes,iand(info%attributes,not(attributes_known)))
                    end if
                    key = lower(token(decl%entities(h)%tokens%first))
                    if (access == attr_public) call d%exports%add(key)
                    if (access == attr_private) call d%hidden%add(key)
                    if (external) then
                        call d%externals%add(key)
                        call add_object(d, key, facts, info)
                    else if (intrinsic) then
                        call d%intrinsics%add(key)
                    else
                        facts%scalar_type_only = size(decl%attributes) == 0 .and. .not. decl%is_procedure .and. &
                            decl%entities(h)%tokens%first == decl%entities(h)%tokens%last
                        call add_object(d, key, facts, info)
                    end if
                end do
            end associate
        end subroutine

        ! Preserve token boundaries even when expansion packed spellings
        ! together. This is a symbolic expression, never a target kind value.
        ! Keep both bytes and length local. Passing an allocatable
        ! character function directly to add can give concurrent calls
        ! a shared hidden result length with GNU Fortran 16.
        subroutine store_selector(pool,first,finish,slot)
            type(names), intent(inout) :: pool
            integer, intent(in) :: first,finish
            integer, intent(out) :: slot
            character(:), allocatable :: value
            integer :: i,pos,width
            allocate(character(sum(hi(first:finish)-lo(first:finish))+finish-first) :: value)
            pos = 1
            do i=first,finish
                if (i > first) then
                    value(pos:pos) = ' '
                    pos = pos + 1
                end if
                width = hi(i) - lo(i)
                value(pos:pos+width-1) = token(i)
                pos = pos + width
            end do
            call pool%add(value, slot)
        end subroutine

        subroutine collect_sites(left,right)
            integer, intent(in) :: left,right
            integer :: caller
            caller = p
            do while(file%units(caller)%kind == stmt_block)
                caller = file%units(caller)%parent
            end do
            call candidates(file%units(caller), left, right)
        end subroutine

        subroutine candidates(d,left,right)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: left,right
            character(:), allocatable :: word, key
            integer :: t,action,callee
            type(call_spec) :: invocation
            logical :: terms,operand
            terms = .false.
            if (include_operands) terms = count(text(lo(left:right)+1) == '+') >= 2
            action = 0
            if (st(s)%kind == stmt_call) action = a
            if (st(s)%action > 0) then
                if (st(s)%action_kind == stmt_call) action = st(s)%action
            end if
            word = spelling(text, lo, hi, a)
            callee = 0
            if (action > 0) then
                invocation = read_call(view, action, right)
                callee = invocation%procedure_name
                if (relations .and. callee > action+1) call add_site(d, callee, site_dispatch)
            end if
            do t=left,right
                if (hash(t) == 0) cycle
                operand = t /= callee
                if (t < right) then
                    ! In CALL obj%method(...) the receiver is not the callee.
                    if (action > 0 .and. t == action+1 .and. t /= callee .and. token(t+1) /= '(') cycle
                    operand = operand .and. token(t+1) /= '('
                end if
                if (operand .and. .not. terms) cycle
                if (text(lo(t-1)+1) == '%') cycle
                key = lower(token(t))
                if (keyword_group(t, key, word)) cycle
                if (operand) then
                    call add_site(d, t, site_operand)
                else if (t == callee) then
                    call add_site(d, t, site_call)
                else
                    call add_site(d, t, site_designator)
                end if
            end do
        end subroutine

        ! Preserve case and repeated occurrences without a heap
        ! allocation (and deep copy during growth) for every name.
        subroutine add_site(d,t,form)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: t
            integer, intent(in) :: form
            type(call_site), allocatable :: more(:)
            character(:), allocatable :: larger
            integer :: used,n
            if (.not. allocated(d%sites)) then
                allocate(d%sites(8))
                allocate(character(64) :: d%spellings)
            end if
            if (size(d%sites) == d%count) then
                allocate(more(2*d%count))
                more(:d%count) = d%sites
                call move_alloc(more, d%sites)
            end if
            used = 0
            if (d%count > 0) used = d%sites(d%count)%last
            n = used + hi(t) - lo(t)
            if (n > len(d%spellings)) then
                allocate(character(max(n, 2*len(d%spellings))) :: larger)
                larger(:used) = d%spellings(:used)
                call move_alloc(larger, d%spellings)
            end if
            d%spellings(used+1:n) = token(t)
            d%count = d%count + 1
            d%sites(d%count) = call_site(p,view%source_lo(t),t,used+1,n,form)
        end subroutine

        logical function keyword_group(t,name,initial) result(keyword)
            integer, intent(in) :: t
            character(*), intent(in) :: name,initial
            integer :: h,action
            keyword = .false.
            select case(name)
            case ('if')
                keyword = initial == 'else' .and. t == a + 1
            case ('case','type','rank')
                keyword = initial == 'select' .and. t == a + 1
            case ('is')
                keyword = (initial == 'type' .or. initial == 'class') .and. t == a + 1
            case ('while','concurrent')
                if (initial /= 'do') return
                do h=a+1,t-1
                    if (verify(token(h), '0123456789,') /= 0) return
                end do
                keyword = .true.
            case default
                action = a
                if (st(s)%action > 0) action = st(s)%action
                if (t == action) then
                    select case(name)
                    case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait','allocate')
                        keyword = .true.
                    end select
                else if (t == action + 2 .and. spelling(text, lo, hi, action) == 'allocate') then
                    h = group_end(text, lo, hi, t+1, last)
                    if (h > 0 .and. h < last) keyword = token(h+1) == '::'
                end if
            end select
        end function
    end subroutine
end module project_summary
