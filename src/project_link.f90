! Establish host relationships and resolve names across file summaries.
! Entry 1 groups externals. The remaining entries are contiguous by file.
! Typed readers retain the export cache for queries after linking.
module project_link
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower, bucket
    use syntax, only: intrinsic_name
    use intrinsic_modules, only: parameter_id, intrinsic_module, nonintrinsic_module
    use binding_maps, only: binding_result, unbound, data_binding, procedure_binding, intrinsic_binding, &
                       indirect_binding, ambiguous_binding, type_binding, opaque_binding
    use project_names, only: names
    use project_model, only: project_file, project_unit, unit_model, call_ref, visible
    use project_model, only: site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
    implicit none
    private
    public :: collect_project, published
    public :: lookup_cache, resolve

    type lookup_result
        character(:), allocatable :: name,via,remote
        type(binding_result) :: answer
        integer :: scope,next
        logical :: incomplete
    end type

    type import_index
        integer, allocatable :: head(:),next(:)
    end type

    type lookup_cache
        logical :: typing = .false.
        integer :: heads(0:4095) = 0, count = 0, cycles = 0
        logical, allocatable :: visiting(:)
        type(lookup_result), allocatable :: results(:)
        type(names) :: modules
        integer, allocatable :: module_id(:)
        type(import_index), allocatable :: imports(:)
    end type
contains
    subroutine collect_project(files,external,entries,ok,bindings_only,saved_cache)
        class(project_file), target, intent(in) :: files(:)
        type(unit_model), target, intent(out) :: external
        type(project_unit), allocatable, intent(out) :: entries(:)
        type(lookup_cache), optional, allocatable, intent(out) :: saved_cache
        logical, intent(out) :: ok
        logical, optional, intent(in) :: bindings_only
        logical :: edges
        integer :: f,i,j,k,n,base,slot
        integer, allocatable :: counts(:)
        type(lookup_cache), allocatable :: cache
        allocate(cache)
        cache%typing = present(saved_cache)
        edges = .true.
        if (present(bindings_only)) edges = .not. bindings_only
        ok = .false.
        external%name = 'External'
        external%kind = 'external'
        external%snapshots = files%snapshot
        n = 1
        do f=1,size(files)
            if (.not. files(f)%complete) then
                if (edges) return
                cycle
            end if
            n = n + ubound(files(f)%units, 1)
        end do
        allocate(entries(n), cache%module_id(n))
        entries(1)%unit => external
        entries(1)%key = 'External'
        n = 1
        do f=1,size(files)
            if (.not. files(f)%complete) cycle
            base = n
            do i=1,ubound(files(f)%units, 1)
                n = n + 1
                entries(n)%unit => files(f)%units(i)
                associate(e => entries(n),d => files(f)%units(i))
                    e%file = f
                    e%local = i
                    e%key = lower(d%name)
                    if (d%kind == 'block') then
                        e%parent = base + d%parent
                        ! Make BLOCK-local types searchable for typed
                        ! queries. Documentation excludes BLOCK subtrees.
                        if (cache%typing) e%root = entries(e%parent)%root
                        cycle
                    end if
                    if (d%kind == 'module' .or. d%kind == 'submodule') then
                        j = cache%modules%n
                        call cache%modules%add(e%key, slot)
                        if (slot <= j) then
                            if (edges) then
                                write(error_unit,'(a)') 'Duplicate module: '//d%name
                                return
                            end if
                            ! Ambiguous provider, not a failure of unrelated scopes.
                            cache%module_id(slot) = 0
                        else
                            cache%module_id(slot) = n
                        end if
                        e%root = n
                        cycle
                    end if
                    if (d%abstract .and. d%kind /= 'type') then
                        ! An abstract body can import host names without
                        ! becoming a callable child of the host.
                        if (d%body .and. d%parent > 0) e%parent = base + d%parent
                        cycle
                    end if
                    if (d%kind == 'interface' .and. (len(d%name) == 0 .or. d%specifics%n == 0)) cycle
                    e%parent = base + d%parent
                    if (d%parent == 0) then
                        e%parent = 1
                        entries(1)%root = 1
                    end if
                    e%root = entries(e%parent)%root
                end associate
            end do
        end do
        ! A submodule can precede its host in traversal order.
        do i=2,n
            if (.not. allocated(entries(i)%unit%host)) cycle
            slot = cache%modules%locate(entries(i)%unit%host)
            if (slot == 0) cycle
            j = cache%module_id(slot)
            k = j
            do while(k > 1)
                if (k == i) then
                    if (edges) then
                        write(error_unit,'(a)') 'Cyclic submodule ancestry: '//entries(i)%key
                        return
                    end if
                    j = 0
                    exit
                end if
                k = entries(k)%parent
            end do
            entries(i)%parent = j
        end do
        ! Small scopes use one chain. Large scopes keep source order
        ! within each bucket, including generic/specific overloads.
        allocate(counts(n), source=0)
        do i=2,n
            j = entries(i)%parent
            if (j == 0 .or. entries(i)%root == 0 .or. entries(i)%root == i) cycle
            counts(j) = counts(j) + 1
        end do
        do j=1,n
            if (counts(j) < 16) cycle
            allocate(entries(j)%children)
            allocate(entries(j)%children%slot(2*counts(j)+1), source=0)
        end do
        do i=n,2,-1
            j = entries(i)%parent
            if (j == 0 .or. entries(i)%root == 0 .or. entries(i)%root == i) cycle
            if (allocated(entries(j)%children)) then
                associate(head => entries(j)%children%slot)
                    k = bucket(entries(i)%key, size(head))
                    entries(i)%next_sibling = head(k)
                    head(k) = i
                end associate
            else
                entries(i)%next_sibling = entries(j)%first_child
                entries(j)%first_child = i
            end if
        end do
        call link_calls(entries, edges, cache)
        if (present(saved_cache)) call move_alloc(cache, saved_cache)
        ok = .true.
    end subroutine

    subroutine link_calls(entries,emit_edges,cache)
        type(project_unit), intent(inout) :: entries(:)
        logical, intent(in) :: emit_edges
        type(lookup_cache), intent(inout) :: cache
        type(binding_result) :: answer
        integer :: i,j,n,k,scope,slot,h
        integer, allocatable :: queries(:),previous(:),heads(:),next(:)
        type(call_ref) :: edge
        character(:), allocatable :: key
        type(call_ref), allocatable :: edges(:)
        allocate(cache%visiting(size(entries)), source=.false.)
        ! Index ONLY/rename lists by local spelling, preserving every
        ! possible origin in source order for ambiguity checks.
        allocate(cache%imports(size(entries)))
        do i=2,size(entries)
            associate(items => entries(i)%unit%imports,idx => cache%imports(i))
                if (items%n < 16) cycle
                allocate(idx%head(2*items%n+1), idx%next(items%n), source=0)
                do j=items%n,1,-1
                    slot = bucket(items%list(j)%local, size(idx%head))
                    idx%next(j) = idx%head(slot)
                    idx%head(slot) = j
                end do
            end associate
        end do
        allocate(cache%results(256))
        do i=1,size(entries)
            associate(d => entries(i)%unit)
                if (cache%typing .and. d%count == 0 .and. .not. emit_edges) cycle
                ! Navigation retains imports and type references inside BLOCK.
                if ((entries(i)%root == 0 .and. d%kind /= 'block') .or. &
                    (d%count == 0 .and. (entries(i)%root == i .or. d%kind == 'block'))) then
                    allocate(entries(i)%calls(0), entries(i)%specifics(0))
                    cycle
                end if
                allocate(entries(i)%specifics(d%specifics%n))
                do j=1,d%specifics%n
                    entries(i)%specifics(j) = child(entries, entries(i)%parent, d%specifics%list(j)%value, .true.)
                end do
                allocate(edges(merge(d%count, 0, emit_edges)), entries(i)%bindings(d%count))
                allocate(queries(2*d%count+1), source=0)
                allocate(previous(d%count))
                if (emit_edges) allocate(heads(2*d%count+1), next(d%count), source=0)
                n = 0
                sites: do j=1,d%count
                    associate(site => d%sites(j))
                        if (site%form == site_dispatch) cycle
                        key = lower(d%spellings(site%first:site%last))
                        scope = i - entries(i)%local + site%scope
                        ! Component names do not hide type names in the
                        ! enclosing scope (e.g. type(box) :: box).
                        if (site%form == site_type .and. d%kind == 'type') scope = entries(i)%parent
                        ! Query identity includes BLOCK scope and call form.
                        ! Chain the first occurrences within this caller only.
                        h = modulo(ieor(bucket(key, size(queries)), scope), size(queries)) + 1
                        k = queries(h)
                        do while(k /= 0)
                            associate(prior => d%sites(k))
                                if (prior%scope == site%scope .and. prior%form == site%form) then
                                    if (lower(d%spellings(prior%first:prior%last)) == key) then
                                        entries(i)%bindings(j) = entries(i)%bindings(k)
                                        cycle sites
                                    end if
                                end if
                            end associate
                            k = previous(k)
                        end do
                        previous(j) = queries(h)
                        queries(h) = j
                        select case (site%form)
                        case (site_operand, site_import, site_extends, site_type)
                            ! Lexical lookup only. These sites cannot add call edges.
                            answer = resolve(entries, cache, scope, key, edge%origin, edge%remote)
                            entries(i)%bindings(j) = answer
                            cycle sites
                        case (site_call, site_designator)
                            answer = resolve(entries, cache, scope, key, edge%origin, edge%remote, called=site%form == site_call)
                        case default
                            error stop 'project_link: unknown reference form'
                        end select
                        entries(i)%bindings(j) = answer
                        if (.not. emit_edges) cycle
                        edge%target = 0
                        edge%ambiguous = answer%kind == ambiguous_binding
                        select case(answer%kind)
                        case (procedure_binding)
                            edge%target = answer%owner
                        case (ambiguous_binding,unbound,opaque_binding)
                            ! Retain diagnostic and unindexed-module references.
                        case default
                            cycle
                        end select
                        ! Collapse repeated references only after lexical lookup.
                        h = modulo(ieor(bucket(key, size(heads)), edge%target), size(heads)) + 1
                        k = heads(h)
                        do while(k /= 0)
                            if (edges(k)%target == edge%target .and. lower(edges(k)%label) == key) then
                                if (edge%target /= 0) cycle sites
                                if (edges(k)%ambiguous .eqv. edge%ambiguous) then
                                    if (edges(k)%origin == edge%origin .and. edges(k)%remote == edge%remote) cycle sites
                                end if
                            end if
                            k = next(k)
                        end do
                        n = n + 1
                        next(n) = heads(h)
                        heads(h) = n
                        edge%label = d%spellings(site%first:site%last)
                        edges(n) = edge
                    end associate
                end do sites
                if (emit_edges) deallocate(heads, next)
                call ordered_calls(edges(:n), entries(i)%calls)
                deallocate(edges, queries, previous)
            end associate
        end do
    end subroutine

    ! Stable merge of integer indices avoids repeatedly copying strings.
    subroutine ordered_calls(edges,calls)
        type(call_ref), intent(inout) :: edges(:)
        type(call_ref), allocatable, intent(out) :: calls(:)
        integer, allocatable :: order(:),work(:)
        integer :: n,i,j,k,a,b,c,width
        n = size(edges)
        allocate(calls(n))
        if (n == 0) return
        allocate(order(n), work(n))
        order = [(i,i=1,n)]
        width = 1
        do while(width < n)
            do a=1,n,2*width
                b = min(n+1, a+width)
                c = min(n+1, b+width)
                i = a
                j = b
                do k=a,c-1
                    if (i < b .and. j < c) then
                        if (edges(order(i))%label <= edges(order(j))%label) then
                            work(k) = order(i)
                            i = i + 1
                            cycle
                        end if
                    end if
                    if (j < c) then
                        work(k) = order(j)
                        j = j + 1
                    else
                        work(k) = order(i)
                        i = i + 1
                    end if
                end do
            end do
            order = work
            width = 2 * width
        end do
        do i=1,n
            associate(e => edges(order(i)),out => calls(i))
                out%target = e%target
                out%ambiguous = e%ambiguous
                call move_alloc(e%label, out%label)
                call move_alloc(e%origin, out%origin)
                call move_alloc(e%remote, out%remote)
            end associate
        end do
    end subroutine

    integer function child(entries,parent,name,specific,include_types) result(idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        logical, intent(in) :: specific
        logical, optional, intent(in) :: include_types
        integer :: h,next
        idx = 0
        next = entries(parent)%first_child
        if (allocated(entries(parent)%children)) then
            associate(head => entries(parent)%children%slot)
                next = head(bucket(name, size(head)))
            end associate
        end if
        do while(next /= 0)
            h = next
            next = entries(h)%next_sibling
            if (entries(h)%key /= name) cycle
            select case(entries(h)%unit%kind)
            case ('type')
                if (present(include_types)) then
                    if (include_types .and. idx == 0) idx = h
                end if
                cycle
            case ('interface')
                if (specific) cycle
                idx = h
                return
            case default
                idx = h
            end select
        end do
    end function

    logical function published(entries,idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: idx
        integer :: parent
        parent = entries(idx)%parent
        published = .false.
        if (parent == 0) return
        published = parent == entries(idx)%root .and. visible(entries(parent)%unit, entries(idx)%key)
    end function

    ! A diamond of USE statements must not walk every path to the same
    ! export. Cache misses too, but never a cycle-truncated search.
    recursive function exported(entries,cache,m,name,via,remote,incomplete) result(answer)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: m
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: via,remote
        logical, intent(out) :: incomplete
        type(binding_result) :: answer
        integer :: h,i,cycles
        type(lookup_result), allocatable :: more(:)
        h = m
        do i=1,len(name)
            h = ieor(ishftc(h, 5), iachar(name(i:i)))
        end do
        h = iand(h, ubound(cache%heads, 1))
        i = cache%heads(h)
        do while(i /= 0)
            associate(r => cache%results(i))
                if (r%scope == m .and. r%name == name) then
                    answer = r%answer
                    via = r%via
                    remote = r%remote
                    incomplete = r%incomplete
                    return
                end if
                i = r%next
            end associate
        end do
        cycles = cache%cycles
        cache%visiting(m) = .true.
        answer = resolve(entries, cache, m, name, via, remote, incomplete=incomplete)
        cache%visiting(m) = .false.
        if (cycles /= cache%cycles) return
        i = cache%count + 1
        if (i > size(cache%results)) then
            allocate(more(2*cache%count))
            more(:cache%count) = cache%results
            call move_alloc(more, cache%results)
        end if
        cache%results(i) = lookup_result(name,via,remote,answer,m,cache%heads(h),incomplete)
        cache%heads(h) = i
        cache%count = i
    end function

    recursive function resolve(entries,cache,idx,name,source,symbol,called,import_scope,incomplete) result(answer)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: idx
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source,symbol
        logical, optional, intent(in) :: called
        integer, optional, intent(out) :: import_scope
        ! A missing wildcard provider may export the queried name. Keep
        ! that uncertainty separate from positive data/navigation answers.
        logical, optional, intent(out) :: incomplete
        type(binding_result) :: answer
        integer :: scope
        logical :: function_reference

        answer = binding_result()
        source = ''
        symbol = ''
        if (present(import_scope)) import_scope = 0
        if (present(incomplete)) incomplete = .false.

        ! Only a designator in the starting scope can reinterpret a scalar
        ! type declaration as the result type of an external function.
        function_reference = .false.
        if (present(called)) function_reference = .not. called
        scope = idx
        do while (scope > 1)
            answer = local_binding(entries, scope, name, function_reference .and. scope == idx)
            if (answer%kind /= unbound) return

            call resolve_imports(entries, cache, scope, name, answer, source, symbol, import_scope, incomplete)
            if (answer%kind /= unbound .or. len(source) > 0) return
            if (allocated(entries(scope)%unit%host_names)) then
                if (.not. entries(scope)%unit%host_names%has(name)) exit
            end if
            scope = entries(scope)%parent
        end do

        if (entries(idx)%root == idx .or. .not. present(called)) return
        answer = external_binding(entries, name, called)
    end function resolve

    function local_binding(entries, scope, name, function_reference) result(answer)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        logical, intent(in) :: function_reference
        type(binding_result) :: answer
        integer :: slot, candidate

        answer = binding_result()
        associate(d => entries(scope)%unit)
            slot = d%objects%locate(name)
            if (d%args%has(name)) then
                answer = binding_result(indirect_binding, scope)
                if (slot > 0) then
                    associate(facts => d%facts(slot))
                        answer = binding_result(data_binding, scope, slot, facts%numeric, facts%declaration)
                        if (facts%indirect .or. d%externals%has(name)) answer%kind = indirect_binding
                    end associate
                end if
                return
            end if
            if (d%intrinsics%has(name)) then
                answer = binding_result(intrinsic_binding, scope)
                return
            end if
            if (d%externals%has(name)) then
                answer = binding_result(procedure_binding, child(entries, 1, name, .true.))
                if (slot > 0) answer%numeric = d%facts(slot)%numeric
                return
            end if
            if (slot /= 0) then
                associate(facts => d%facts(slot))
                    answer = binding_result(data_binding, scope, slot, facts%numeric, facts%declaration)
                    if (facts%indirect) answer%kind = indirect_binding
                    ! A type-only declaration can specify an external
                    ! function's result. Never override explicit shape.
                    if (facts%scalar_type_only .and. function_reference) then
                        candidate = child(entries, 1, name, .true.)
                        if (candidate > 0) then
                            if (entries(candidate)%unit%kind == 'function') &
                                answer = binding_result(procedure_binding, candidate, numeric=facts%numeric)
                        end if
                    end if
                end associate
                return
            end if
            candidate = child(entries, scope, name, .false., include_types=.true.)
            if (candidate /= 0) then
                answer = binding_result(procedure_binding, candidate, numeric=entries(candidate)%unit%result_numeric)
                if (entries(candidate)%unit%kind == 'type') answer%kind = type_binding
                return
            end if
            if (entries(scope)%key == name .and. entries(scope)%root /= scope .and. &
                d%kind /= 'type' .and. d%kind /= 'interface') then
                answer = binding_result(procedure_binding, scope, numeric=d%result_numeric)
                return
            end if
        end associate
    end function local_binding

    ! Search explicit imports first, then unrestricted USE statements.
    ! A missing wildcard provider keeps the answer incomplete across host
    ! scopes. Re-export chains can recursively enter this routine.
    recursive subroutine resolve_imports(entries, cache, scope, name, answer, source, symbol, import_scope, incomplete)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(binding_result), intent(inout) :: answer
        character(:), allocatable, intent(inout) :: source, symbol
        integer, optional, intent(inout) :: import_scope
        logical, optional, intent(inout) :: incomplete
        type(binding_result) :: imported
        integer :: item_id, provider, preference, parameter, wildcards, next
        character(:), allocatable :: module_name, via, remote_name
        logical :: partial

        associate(d => entries(scope)%unit)
            wildcards = 0
            if (allocated(d%uses)) wildcards = size(d%uses)
            next = 1
            associate(idx => cache%imports(scope))
                if (allocated(idx%head)) then
                    next = idx%head(bucket(name, size(idx%head)))
                    if (next == 0) next = d%imports%n + 1
                end if
            end associate
            do while(next <= d%imports%n+wildcards)
                item_id = next
                next = item_id + 1
                if (item_id <= d%imports%n) then
                    if (allocated(cache%imports(scope)%next)) then
                        next = cache%imports(scope)%next(item_id)
                        if (next == 0) next = d%imports%n + 1
                    end if
                    associate(item => d%imports%list(item_id))
                        if (item%local /= name) cycle
                        module_name = item%module_name
                        symbol = item%remote
                        preference = item%preference
                    end associate
                else
                    associate(use_stmt => d%uses(item_id-d%imports%n))
                        if (use_stmt%excluded%has(name)) cycle
                        module_name = use_stmt%module_name
                        preference = use_stmt%preference
                    end associate
                    symbol = name
                end if
                provider = 0
                if (preference /= intrinsic_module) provider = cache%modules%locate(module_name)
                if (provider == 0) then
                    if (preference /= nonintrinsic_module) then
                        parameter = parameter_id(module_name, symbol)
                        if (parameter /= 0) then
                            ! No source unit or editable declaration for an intrinsic parameter.
                            call accept(binding_result(data_binding, entity=parameter))
                            if (answer%kind == ambiguous_binding) return
                            cycle
                        end if
                    end if
                    if (item_id > d%imports%n) then
                        if (d%uses(item_id-d%imports%n)%standard) cycle
                        if (present(incomplete)) incomplete = .true.
                        cycle
                    end if
                    if (present(import_scope)) import_scope = scope
                    source = module_name
                    answer = binding_result(opaque_binding)
                    return
                end if
                provider = cache%module_id(provider)
                if (provider == 0) then
                    if (present(import_scope)) import_scope = scope
                    answer = binding_result(ambiguous_binding)
                    return
                end if
                if (.not. visible(entries(provider)%unit, symbol)) then
                    if (.not. cache%typing .or. item_id > d%imports%n) cycle
                    if (present(import_scope)) import_scope = scope
                    answer = binding_result(opaque_binding)
                    return
                end if
                if (cache%visiting(provider)) then
                    cache%cycles = cache%cycles + 1
                    cycle
                end if
                imported = exported(entries, cache, provider, symbol, via, remote_name, partial)
                if (present(incomplete) .and. partial) incomplete = .true.
                if (len(via) > 0 .and. .not. cache%typing) then
                    source = via
                    symbol = remote_name
                    answer = imported
                    return
                end if
                if (imported%kind == unbound) then
                    if (.not. cache%typing .or. item_id > d%imports%n) cycle
                    imported = binding_result(opaque_binding)
                end if
                call accept(imported)
                if (answer%kind == ambiguous_binding) return
            end do
        end associate
    contains
        subroutine accept(candidate)
            type(binding_result), intent(in) :: candidate
            if (present(import_scope)) import_scope = scope
            if (answer%kind == unbound) then
                answer = candidate
            else if (answer%kind /= candidate%kind .or. answer%owner /= candidate%owner .or. &
                     answer%entity /= candidate%entity) then
                answer = binding_result(ambiguous_binding)
            end if
        end subroutine
    end subroutine resolve_imports

    function external_binding(entries, name, called) result(answer)
        type(project_unit), intent(in) :: entries(:)
        character(*), intent(in) :: name
        logical, intent(in) :: called
        type(binding_result) :: answer
        integer :: candidate

        answer = binding_result()
        ! A global definition alone cannot override an intrinsic function.
        ! CALL, however, can refer to an external subroutine named MAX.
        if (intrinsic_name(name)) then
            answer = binding_result(intrinsic_binding)
            if (.not. called) return
            candidate = child(entries, 1, name, .true.)
            if (candidate == 0) return
            if (entries(candidate)%unit%kind /= 'subroutine') return
            select case(name)
            case ('cpu_time','date_and_time','event_query','execute_command_line','get_command', &
                  'get_command_argument','get_environment_variable','move_alloc','mvbits','random_init', &
                  'random_number','random_seed','system_clock','co_broadcast','co_max','co_min','co_reduce','co_sum')
                return
            end select
            if (index(name, 'atomic_') == 1) return
            answer = binding_result(procedure_binding, candidate)
        else
            candidate = child(entries, 1, name, .false.)
            if (candidate /= 0) then
                answer = binding_result(procedure_binding, candidate, numeric=entries(candidate)%unit%result_numeric)
            end if
        end if
    end function external_binding
end module project_link
