! Capture one semantic view before linking. Only callers requesting source
! correspondence retain statement tables and included header indices.
module project_summary
    use bulk_scanner, only: lower
    use preprocessing, only: macro_history
    use frontend, only: source_index, index_buffer
    use expansion, only: semantic_source, expansion_workspace
    use syntax, only: statement, classify
    use declarations, only: spelling, group_end, span
    use symbols, only: declared_entity, declared_rank, type_specification, read_specification, &
                       unknown, use_head, function_header, argument_lists, numeric_type
    use project_names, only: names
    use project_model, only: project_file, unit_model, call_site, object_info, object_type, default_kind, double_kind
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
    subroutine summarize(view,file,ok,map,history,operands,navigation,types,declarations_only)
        type(semantic_source), intent(in) :: view
        class(project_file), intent(out) :: file
        logical, intent(out) :: ok
        type(project_map), optional, intent(out) :: map
        type(macro_history), optional, intent(in) :: history
        logical, optional, intent(in) :: operands
        logical, optional, intent(in) :: navigation,types,declarations_only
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
                                  fixed=history%fixed, fixed_length=history%fixed_length)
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
        integer :: slot,prior
        logical :: shaped,dimension_only
        prior = d%objects%n
        call d%objects%add(key, slot)
        if (.not. allocated(d%facts)) allocate(d%facts(4))
        if (slot > size(d%facts)) then
            allocate(larger(2*size(d%facts)))
            larger(:size(d%facts)) = d%facts
            call move_alloc(larger, d%facts)
        end if
        ! DIMENSION can precede the type declaration.
        shaped = slot <= prior .and. .not. d%facts(slot)%scalar_type_only
        dimension_only = slot <= prior .and. d%facts(slot)%declaration == 0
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
            if (present(info)) d%types%objects(slot) = info
            ! Separate DIMENSION bounds aren't collected yet. Avoid
            ! reporting a scalar when the shape appeared first.
            if (dimension_only) d%types%objects(slot)%rank = -1
        end if
    end subroutine

    subroutine summarize_source(view,file,ok,map,main_file,operands,navigation,types,declarations_only)
        logical, intent(in) :: main_file
        logical, optional, intent(in) :: operands,navigation,types,declarations_only
        type(semantic_source), target, intent(in) :: view
        class(project_file), intent(inout) :: file
        logical, intent(out) :: ok
        type(source_map), intent(out) :: map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:),wildcards(:)
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        integer :: n,s,p,a,b,j,k,last,implicit_mains,binding_part
        character(:), allocatable :: word,key
        logical :: unrestricted,standard_module,include_operands,relations,typed,executable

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
        call argument_lists(text, lo, hi, stmt, st, args)
        allocate(owner(0:ubound(st, 1)), source=0)
        n = 0
        if (main_file) then
            do s=size(stmt),ubound(st, 1)
                n = n + 1
                owner(s) = n
            end do
        end if
        implicit_mains = n
        do s=1,size(stmt)-1
            if (st(s)%name > 0 .or. st(s)%kind == 'interface' .or. st(s)%kind == 'block') then
                if (st(s)%closing == 0) return
                n = n + 1
                owner(s) = n
            end if
        end do
        allocate(file%units(0:n))
        ! Size each scope's unrestricted imports once. Appending with an
        ! array constructor repeatedly deep-copies nested exclusion lists.
        allocate(wildcards(0:n), source=0)
        do s=1,size(stmt)-1
            if (st(s)%kind /= 'use') cycle
            call use_head(view, st(s)%code, stmt(s+1), j, k, unrestricted)
            if (.not. unrestricted) cycle
            p = owner(st(s)%scope)
            wildcards(p) = wildcards(p) + 1
        end do
        do p=0,n
            if (wildcards(p) > 0) allocate(file%units(p)%uses(wildcards(p)))
        end do
        wildcards = 0
        do j=1,implicit_mains
            file%units(j)%opening = size(stmt) + j - 1
            file%units(j)%name = '(unnamed)'
            file%units(j)%kind = 'program'
            file%units(j)%offset = view%source_lo(st(size(stmt)+j-1)%code)
        end do
        file%units(0)%name = 'External'
        file%units(0)%kind = 'external'
        binding_part = -1
        do s=1,size(stmt)-1
            p = owner(st(s)%scope)
            last = stmt(s+1)
            a = st(s)%code
            if (a > last) cycle
            if (owner(s) > 0) then
                associate(d => file%units(owner(s)))
                    d%opening = s
                    d%parent = p
                    d%offset = view%source_lo(a)
                    d%kind = st(s)%kind
                    d%name = ''
                    b = st(s)%name
                    if (b > 0) d%name = token(b)
                    if (d%kind == 'function') then
                        ! Only explicit intrinsic type prefixes. Do not
                        ! infer a result from a name inside a selector.
                        do j=a,b-2
                            word = spelling(text, lo, hi, j)
                            if (word == '(') exit
                            d%result_numeric = numeric_type(word)
                            if (d%result_numeric /= 0) exit
                        end do
                    end if
                    if (d%kind == 'submodule') then
                        d%host = lower(token(a+2))
                        d%name = token(a+2)//'@'//d%name
                        if (last == a + 6) d%host = d%host//'@'//lower(token(a+4))
                    end if
                    d%abstract = spelling(text, lo, hi, a) == 'abstract'
                    if (d%kind == 'type') then
                        do j=a+1,b-1
                            if (token(j-1) /= ',') cycle
                            select case(spelling(text, lo, hi, j))
                            case ('abstract')
                                d%abstract = .true.
                            case ('public')
                                call file%units(p)%exports%add(lower(d%name))
                            case ('private')
                                call file%units(p)%hidden%add(lower(d%name))
                            case ('extends')
                                if (.not. relations .or. j + 3 >= b .or. p == 0) cycle
                                if (token(j+1) == '(' .and. hash(j+2) /= 0 .and. token(j+3) == ')') &
                                    call add_site(d, j+2, 'E')
                            end select
                        end do
                    end if
                    if (d%kind == 'interface' .and. b > 0) then
                        do j=b+1,last
                            d%name = d%name//token(j)
                        end do
                    end if
                    if (file%units(p)%kind == 'interface') then
                        d%body = .true.
                        d%abstract = file%units(p)%abstract
                        call file%units(p)%specifics%add(lower(d%name))
                        d%parent = file%units(p)%parent
                    end if
                    if (args(s)%first > 0) then
                        do j=args(s)%first,args(s)%last
                            if (hash(j) /= 0) call d%args%add(lower(token(j)))
                        end do
                    end if
                end associate
                cycle
            end if
            associate(d => file%units(p))
                select case(st(s)%kind)
                case ('contains')
                    if (d%kind == 'type') binding_part = p
                case ('public','private')
                    ! PRIVATE after CONTAINS governs type-bound procedures.
                    if (p == binding_part) cycle
                    if (a == last) d%default_public = st(s)%kind == 'public'
                    do j=a+1,last
                        if (hash(j) == 0) cycle
                        if (st(s)%kind == 'public') then
                            call d%exports%add(lower(token(j)))
                        else
                            call d%hidden%add(lower(token(j)))
                        end if
                    end do
                case ('use')
                    call use_head(view, a, last, j, k, unrestricted, standard_module)
                    if (j == 0) cycle
                    key = lower(token(j))
                    if (unrestricted) then
                        wildcards(p) = wildcards(p) + 1
                        d%uses(wildcards(p))%module_name = key
                        d%uses(wildcards(p))%standard = standard_module
                    end if
                    do while(k <= last)
                        if (hash(k) /= 0) then
                            word = lower(token(k))
                            if (relations) call add_site(d, k, 'I')
                            if (k + 2 <= last) then
                                if (token(k+1) == '=>') k = k + 2
                            end if
                            call d%imports%add(word//':'//key//':'//lower(token(k)))
                            if (unrestricted) call d%uses(wildcards(p))%excluded%add(lower(token(k)))
                        end if
                        k = k + 1
                    end do
                case ('declaration')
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
                case ('procedure','generic','final')
                    if (d%kind /= 'interface') cycle
                    j = a + 1
                    do k=j,last
                        if (token(k) == '::' .or. spelling(text, lo, hi, k) == 'procedure') j = k + 1
                    end do
                    do k=j,last
                        if (hash(k) == 0) cycle
                        if (k > j) then
                            if (token(k-1) /= ',') cycle
                        end if
                        call d%specifics%add(lower(token(k)))
                    end do
                case default
                    if (st(s)%tag == 'X') then
                        select case(st(s)%kind)
                        case ('external','intrinsic')
                            do j=a+1,last
                                if (hash(j) == 0) cycle
                                if (st(s)%kind == 'external') then
                                    call d%externals%add(lower(token(j)))
                                else
                                    call d%intrinsics%add(lower(token(j)))
                                end if
                            end do
                        case ('dimension')
                            if (typed .and. .not. allocated(d%types)) allocate(d%types)
                            j = a + 1
                            do while(j < last)
                                if (hash(j) /= 0 .and. token(j+1) == '(') then
                                    key = lower(token(j))
                                    k = d%objects%locate(key)
                                    if (k == 0) then
                                        call add_object(d, key, object_info())
                                    else
                                        d%facts(k)%scalar_type_only = .false.
                                        if (typed) d%types%objects(k)%rank = -1
                                    end if
                                    j = group_end(text, lo, hi, j+1, last)
                                    if (j == 0) exit
                                end if
                                j = j + 1
                            end do
                        end select
                    end if
                    if (.not. executable .or. index('EeC', st(s)%tag) == 0 .or. st(s)%kind == 'format') cycle
                    call collect_sites(a+1, last)
                end select
            end associate
        end do
        ! Resolve RESULT after collecting all declarators. Prefix types
        ! use the same object slots, selector pool and linked type sites.
        if (typed) then
            do p=1,n
                associate(d => file%units(p))
                    if (d%kind /= 'function') cycle
                    s = d%opening
                    call record_result(d)
                end associate
            end do
        end if
        call move_alloc(st, map%st)
        call move_alloc(args, map%args)
        call move_alloc(owner, map%owner)
        ok = .true.
    contains
        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value = transfer(text(lo(idx)+1:hi(idx)), value)
        end function

        subroutine record_result(d)
            type(unit_model), intent(inout) :: d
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
                if (slot > 0) info%rank = -1 ! Standalone DIMENSION.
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
                call add_site(d, spec%type_name, 'T')
                info%site = d%count
            end if
            if (.not. typed) return
            if (.not. allocated(d%types)) allocate(d%types)
            info%category = spec%category
            if (spec%default_kind) info%kind = default_kind
            if (spec%double_precision) info%kind = double_kind
            t = spec%selector%first
            if (t > 0) call store_selector(d%types%selectors, t, spec%selector%last, info%kind)
        end subroutine

        subroutine declare(d)
            type(unit_model), intent(inout) :: d
            integer :: h
            character(16) :: access,attr
            logical :: external,intrinsic
            type(object_info) :: facts
            type(object_type) :: info
            type(type_specification) :: spec
            access = ''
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
                    attr = spelling(text, lo, hi, decl%attributes(h)%first)
                    if (attr == 'public' .or. attr == 'private') access = attr
                    if (attr == 'external') external = .true.
                    if (attr == 'intrinsic') intrinsic = .true.
                end do
                do h=1,size(decl%entities)
                    if (typed .and. main_file) info%name_token = decl%entities(h)%tokens%first
                    if (typed) info%rank = declared_rank(view, st, declared_entity(st, s, h))
                    key = lower(token(decl%entities(h)%tokens%first))
                    if (access == 'public') call d%exports%add(key)
                    if (access == 'private') call d%hidden%add(key)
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
            do while(file%units(caller)%kind == 'block')
                caller = file%units(caller)%parent
            end do
            call candidates(file%units(caller), left, right)
        end subroutine

        subroutine candidates(d,left,right)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: left,right
            integer :: t,action
            logical :: terms,operand
            terms = .false.
            if (include_operands) terms = count(text(lo(left:right)+1) == '+') >= 2
            action = 0
            if (st(s)%kind == 'call') action = a
            if (st(s)%action > 0) then
                if (spelling(text, lo, hi, st(s)%action) == 'call') action = st(s)%action
            end if
            word = spelling(text, lo, hi, a)
            if (relations .and. action > 0) then
                t = action + 1
                do while(t+2 <= right)
                    if (token(t+1) /= '%') exit
                    t = t + 2
                end do
                if (t > action + 1) call add_site(d, t, 'D')
            end if
            do t=left,right
                if (hash(t) == 0) cycle
                operand = t /= action + 1
                if (t < right) then
                    ! In CALL obj%method(...) the receiver is not the callee.
                    if (t == action + 1 .and. token(t+1) /= '(') cycle
                    operand = operand .and. token(t+1) /= '('
                end if
                if (operand .and. .not. terms) cycle
                if (text(lo(t-1)+1) == '%') cycle
                key = lower(token(t))
                if (keyword_group(t, key, word)) cycle
                call add_site(d, t, merge('V', merge('C', 'F', t == action+1), operand))
            end do
        end subroutine

        ! Preserve case and repeated occurrences without a heap
        ! allocation (and deep copy during growth) for every name.
        subroutine add_site(d,t,form)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: t
            character, intent(in) :: form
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
