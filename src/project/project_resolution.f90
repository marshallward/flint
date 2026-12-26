! Resolve names against a linked set of scopes. A cache belongs to one
! link and can be retained by its serial reader for subsequent inquiries.
module project_resolution
    use flint_statements, only: stmt_function, stmt_interface, stmt_subroutine, stmt_type
    use bulk_scanner, only: bucket
    use intrinsic_catalog, only: intrinsic_id, procedures, generic_subroutine, module_function, ieee_procedure
    use intrinsic_modules, only: parameter_id, intrinsic_module, nonintrinsic_module
    use binding_maps, only: binding_result, unbound, data_binding, procedure_binding, intrinsic_binding, &
                       indirect_binding, ambiguous_binding, type_binding, opaque_binding
    use project_names, only: names
    use project_model, only: project_unit, visible, site_call, site_designator, site_operand, site_type
    implicit none
    private
    public :: lookup_cache, resolve, child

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
        private
        logical :: typing = .false.
        integer :: heads(0:4095) = 0, count = 0, cycles = 0
        logical, allocatable :: visiting(:)
        type(lookup_result), allocatable :: results(:)
        type(names) :: modules
        integer, allocatable :: module_id(:)
        type(import_index), allocatable :: imports(:)
    contains
        procedure :: initialize
        procedure :: register_module
        procedure :: provider
        procedure :: index_imports
    end type
contains
    subroutine initialize(self, count, typing)
        class(lookup_cache), intent(out) :: self
        integer, intent(in) :: count
        logical, intent(in) :: typing
        self%typing = typing
        allocate(self%module_id(count))
        allocate(self%visiting(count), source=.false.)
        allocate(self%results(256))
    end subroutine

    subroutine register_module(self, name, unit, duplicate)
        class(lookup_cache), intent(inout) :: self
        character(*), intent(in) :: name
        integer, intent(in) :: unit
        logical, intent(out) :: duplicate
        integer :: before, slot

        before = self%modules%n
        call self%modules%add(name, slot)
        duplicate = slot <= before
        self%module_id(slot) = merge(0, unit, duplicate)
    end subroutine

    ! A duplicate definition differs from an unavailable module: the
    ! latter can still be supplied by an intrinsic module.
    integer function provider(self, name, ambiguous) result(unit)
        class(lookup_cache), intent(in) :: self
        character(*), intent(in) :: name
        logical, optional, intent(out) :: ambiguous
        integer :: slot

        slot = self%modules%locate(name)
        unit = 0
        if (slot /= 0) unit = self%module_id(slot)
        if (present(ambiguous)) ambiguous = slot /= 0 .and. unit == 0
    end function

    subroutine index_imports(self, entries)
        class(lookup_cache), intent(inout) :: self
        type(project_unit), intent(in) :: entries(:)
        integer :: i, j, slot

        ! Index ONLY/rename lists by local spelling, preserving every
        ! possible origin in source order for ambiguity checks.
        allocate(self%imports(size(entries)))
        do i=2,size(entries)
            associate(items => entries(i)%unit%imports,idx => self%imports(i))
                if (items%n < 16) cycle
                allocate(idx%head(2*items%n+1), idx%next(items%n), source=0)
                do j=items%n,1,-1
                    slot = bucket(items%list(j)%local, size(idx%head))
                    idx%next(j) = idx%head(slot)
                    idx%head(slot) = j
                end do
            end associate
        end do
    end subroutine

    integer function child(entries,parent,name,specific,include_types,types_only,module_interface) result(idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        logical, intent(in) :: specific
        logical, optional, intent(in) :: include_types,types_only,module_interface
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
            if (present(module_interface)) then
                if (module_interface) then
                    if (.not.entries(h)%unit%module_interface) cycle
                    if (idx/=0) then
                        idx=-1
                        return
                    end if
                end if
            end if
            if (present(types_only)) then
                if (types_only.and.entries(h)%unit%kind/=stmt_type) cycle
            end if
            select case(entries(h)%unit%kind)
            case (stmt_type)
                if (present(include_types)) then
                    if (include_types .and. idx == 0) idx = h
                end if
                cycle
            case (stmt_interface)
                if (specific) cycle
                idx = h
                return
            case default
                idx = h
            end select
        end do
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
        answer = resolve(entries, cache, m, name, site_operand, via, remote, incomplete=incomplete)
        cache%visiting(m) = .false.
        if (cycles /= cache%cycles) return
        i = cache%count + 1
        if (i > size(cache%results)) call grow_results(cache)
        cache%results(i) = lookup_result(name,via,remote,answer,m,cache%heads(h),incomplete)
        cache%heads(h) = i
        cache%count = i
    end function

    ! Preserve chain indices and transfer the existing strings. Copying
    ! the records here would allocate three new strings per cached name.
    subroutine grow_results(cache)
        type(lookup_cache), intent(inout) :: cache
        type(lookup_result), allocatable :: more(:)
        integer :: i

        allocate(more(2*cache%count))
        do i=1,cache%count
            associate(old => cache%results(i), new => more(i))
                call move_alloc(old%name, new%name)
                call move_alloc(old%via, new%via)
                call move_alloc(old%remote, new%remote)
                new%answer = old%answer
                new%scope = old%scope
                new%next = old%next
                new%incomplete = old%incomplete
            end associate
        end do
        call move_alloc(more, cache%results)
    end subroutine grow_results

    recursive function resolve(entries,cache,idx,name,form,source,symbol,import_scope,incomplete) result(answer)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: idx
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source,symbol
        integer, intent(in) :: form
        integer, optional, intent(out) :: import_scope
        ! A missing wildcard provider may export the queried name. Keep
        ! that uncertainty separate from positive data/navigation answers.
        logical, optional, intent(out) :: incomplete
        type(binding_result) :: answer
        integer :: scope

        answer = binding_result()
        source = ''
        symbol = ''
        if (present(import_scope)) import_scope = 0
        if (present(incomplete)) incomplete = .false.

        ! Only a designator in the starting scope can reinterpret a scalar
        ! type declaration as the result type of an external function.
        scope = idx
        do while (scope > 1)
            answer = local_binding(entries, scope, name, form == site_designator .and. scope == idx)
            if (form==site_type) call prefer_type()
            if (answer%kind /= unbound) return

            call resolve_imports(entries, cache, scope, name, answer, source, symbol, import_scope, incomplete)
            if (form==site_type) call prefer_type()
            if (answer%kind /= unbound .or. len(source) > 0) return
            if (allocated(entries(scope)%unit%host_names)) then
                if (.not. entries(scope)%unit%host_names%has(name)) exit
            end if
            scope = entries(scope)%parent
        end do

        if (entries(idx)%root == idx .or. (form /= site_call .and. form /= site_designator)) return
        answer = external_binding(entries, name, form == site_call)
    contains
        ! A constructor generic and its derived type share a name.
        ! Follow the exported identity so a rename still finds the type.
        subroutine prefer_type()
            integer :: definition
            if (answer%kind/=procedure_binding.or.answer%owner<=1) return
            associate(e=>entries(answer%owner))
                if (e%unit%kind/=stmt_interface.or.e%parent<=1) return
                definition=child(entries,e%parent,e%key,.false.,include_types=.true.,types_only=.true.)
                if (definition/=0) answer=binding_result(type_binding,definition)
            end associate
        end subroutine
    end function resolve

    function local_binding(entries, scope, name, function_reference) result(answer)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        logical, intent(in) :: function_reference
        type(binding_result) :: answer
        integer :: slot, candidate, ancestor

        answer = binding_result()
        ancestor=entries(scope)%interface_owner
        if (ancestor>1) then
            associate(body=>entries(ancestor)%unit)
                slot=body%objects%locate(name)
                if (body%args%has(name)) then
                    answer=argument(ancestor,slot)
                    return
                end if
                if (slot>0.and.allocated(body%types)) then
                    if (body%types%result_slot==slot) then
                        answer=binding_result(data_binding,ancestor,slot,body%facts(slot)%numeric,body%facts(slot)%declaration)
                        return
                    end if
                end if
            end associate
        end if
        associate(d => entries(scope)%unit)
            slot = d%objects%locate(name)
            if (d%args%has(name)) then
                answer=argument(scope,slot)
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
                            if (entries(candidate)%unit%kind == stmt_function) &
                                answer = binding_result(procedure_binding, candidate, numeric=facts%numeric)
                        end if
                    end if
                end associate
                return
            end if
            candidate = child(entries, scope, name, .false., include_types=.true.)
            if (candidate /= 0) then
                answer = binding_result(procedure_binding, candidate, numeric=entries(candidate)%unit%result_numeric)
                if (entries(candidate)%unit%kind == stmt_type) answer%kind = type_binding
                return
            end if
            if (entries(scope)%key == name .and. entries(scope)%root /= scope .and. &
                d%kind /= stmt_type .and. d%kind /= stmt_interface) then
                answer = binding_result(procedure_binding, scope, numeric=d%result_numeric)
                return
            end if
        end associate
    contains
        function argument(owner,id) result(binding)
            integer, intent(in) :: owner,id
            type(binding_result) :: binding
            binding=binding_result(indirect_binding,owner)
            if (id<=0) return
            associate(facts=>entries(owner)%unit%facts(id))
                binding=binding_result(data_binding,owner,id,facts%numeric,facts%declaration)
                if (facts%indirect.or.entries(owner)%unit%externals%has(name)) binding%kind=indirect_binding
            end associate
        end function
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
        logical :: partial, ambiguous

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
                if (preference /= intrinsic_module) then
                    provider = cache%provider(module_name, ambiguous)
                    if (ambiguous) then
                        if (present(import_scope)) import_scope = scope
                        answer = binding_result(ambiguous_binding)
                        return
                    end if
                end if
                if (provider == 0) then
                    if (preference /= nonintrinsic_module) then
                        parameter=module_function(module_name,symbol)
                        if (parameter/=0) then
                            call accept(binding_result(intrinsic_binding,entity=parameter))
                            if (answer%kind==ambiguous_binding) return
                            cycle
                        end if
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
                    if (.not.cache%typing) then
                        if (present(import_scope)) import_scope = scope
                        source = module_name
                        answer = binding_result(opaque_binding)
                        return
                    end if
                    ! The USE item is evidence even without a declaration.
                    ! Keep its scope/slot through re-exports and cache hits.
                    call accept(binding_result(opaque_binding,scope,item_id))
                    if (answer%kind==ambiguous_binding) return
                    cycle
                end if
                if (.not. visible(entries(provider)%unit, symbol)) then
                    if (.not. cache%typing .or. item_id > d%imports%n) cycle
                    call accept(binding_result(opaque_binding))
                    if (answer%kind==ambiguous_binding) return
                    cycle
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
            else if (answer%kind==opaque_binding.and.candidate%kind==opaque_binding.and. &
                     answer%owner>1.and.candidate%owner>1) then
                ! Two paths to the same unavailable import are compatible.
                associate(a=>entries(answer%owner)%unit%imports%list(answer%entity), &
                          b=>entries(candidate%owner)%unit%imports%list(candidate%entity))
                    if (a%module_name/=b%module_name.or.a%remote/=b%remote.or.a%preference/=b%preference) &
                        answer=binding_result(ambiguous_binding)
                end associate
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
        integer :: candidate, id

        answer = binding_result()
        ! A global definition alone cannot override an intrinsic function.
        ! CALL, however, can refer to an external subroutine named MAX.
        id = intrinsic_id(name)
        if (id/=0) then
            if (procedures(id)%family==ieee_procedure) id=0
        end if
        if (id /= 0) then
            answer = binding_result(intrinsic_binding)
            if (.not. called .or. procedures(id)%family == generic_subroutine) return
            candidate = child(entries, 1, name, .true.)
            if (candidate == 0) return
            if (entries(candidate)%unit%kind /= stmt_subroutine) return
            answer = binding_result(procedure_binding, candidate)
        else
            candidate = child(entries, 1, name, .false.)
            if (candidate /= 0) then
                answer = binding_result(procedure_binding, candidate, numeric=entries(candidate)%unit%result_numeric)
            end if
        end if
    end function external_binding
end module project_resolution
