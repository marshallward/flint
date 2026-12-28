! Preliminary binding uses declaration shape and lexical visibility. It
! does not evaluate selectors. A linked reader can supply import identities.
module expression_bindings
    use project_reader, only: project_lookup
    use iso_fortran_env, only: int16
    use control_syntax, only: control_header, read_control
    use declarations, only: span, same_name
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree, reference_node, coindexed_node, literal_node, name_node
    use expression_regions, only: region_list, collect_regions
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use flint_statements, only: stmt_associate, stmt_change, stmt_data, stmt_do, stmt_forall, stmt_forall_stmt, &
                               stmt_select, stmt_guard
    use syntax, only: statement
    use type_facts, only: reference_binding
    use symbols, only: local_names
    use declared_types, only: entity_ref, declared_shape
    use binding_maps, only: binding_map, binding_result, unbound, data_binding, &
                           procedure_binding, intrinsic_binding, indirect_binding, type_binding
    implicit none
    private
    public :: association_name, association_at, collect_association_names, bind_references

    type association_name
        integer :: token, opening, closing
        logical :: concurrent_index=.false.
        integer :: first=0,last=0
        integer :: guard=0
        integer(int16) :: attributes=0
    end type
contains
    ! Names are sufficient for binding. Only inference requests the parallel
    ! spans: a selector for an associate name, an integer spec for an index.
    subroutine collect_association_names(v, st, aliases, count, sources)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(association_name), allocatable, intent(out) :: aliases(:)
        integer, intent(out) :: count
        type(span), allocatable, optional, intent(out) :: sources(:)
        type(region_list) :: regions
        type(concurrent_header) :: header
        type(control_header) :: control
        integer :: s, closing, k, capacity,first,last

        count = 0
        capacity = 0
        do s = 1, size(v%stmt) - 1
            closing = st(s)%closing
            if (st(s)%kind == stmt_forall_stmt .or. st(s)%kind == stmt_data) closing = s
            if (closing < s) cycle
            select case (st(s)%kind)
            case (stmt_data)
                call collect_regions(v, s, st(s), regions)
                if (.not.regions%complete()) cycle
                do k = 1, regions%nloops
                    associate (loop => regions%loops(k))
                        call append(association_name(loop%variable, s, s, .true., loop%tokens%first, loop%tokens%last), &
                                    loop%integer_spec)
                    end associate
                end do
            case (stmt_do, stmt_forall, stmt_forall_stmt)
                call read_concurrent(v, s, st(s), header)
                if (.not. header%complete) cycle
                first=0
                last=0
                if (st(s)%kind==stmt_do) then
                    ! Bounds and strides use the enclosing scope. The new
                    ! indices first become visible in the mask or body.
                    first=v%stmt(s+1)+1
                    if (header%mask%first/=0) first=header%mask%first
                    last=v%stmt(closing)
                end if
                do k = 1, size(header%controls)
                    call append(association_name(header%controls(k)%name, s, closing, .true.,first,last), header%integer_spec)
                end do
            case (stmt_associate, stmt_change, stmt_select)
                call collect_regions(v, s, st(s), regions)
                if (st(s)%kind==stmt_select.and.regions%count==1) then
                    control=read_control(v,stmt_select,st(s)%code,v%stmt(s+1))
                    if ((control%rule==1151.or.control%rule==1155).and.control%complete) then
                        call guarded_associations(regions%items(1)%associate_name,regions%items(1)%tokens)
                        cycle
                    end if
                end if
                do k = 1, regions%count
                    associate (r => regions%items(k))
                        if (r%associate_name == 0) cycle
                        ! Keep the shadowing barrier for incomplete headers.
                        if (st(s)%kind == stmt_select) then
                            call append(association_name(r%associate_name, s, closing), span())
                        else
                            call append(association_name(r%associate_name, s, closing), r%tokens)
                        end if
                    end associate
                end do
            end select
        end do
    contains
        ! R1151/R1152 and R1155/R1156. Each guard has its own interval, even
        ! without an explicit associate name. Ignore guards of nested SELECTs.
        subroutine guarded_associations(alias,selector)
            integer, intent(in) :: alias
            type(span), intent(in) :: selector
            integer :: name,guard,j
            name=alias
            if (name==0) name=selector%first
            guard=0
            do j=s+1,closing
                if (j/=closing) then
                    if (st(j)%kind/=stmt_guard.or.st(j)%parent/=s) cycle
                end if
                if (guard/=0) call append(association_name(name,s,closing,first=v%stmt(guard+1)+1, &
                    last=v%stmt(j),guard=guard),selector)
                guard=j
            end do
        end subroutine

        subroutine append(name, source)
            type(association_name), intent(in) :: name
            type(span), intent(in) :: source
            type(association_name), allocatable :: more(:)
            type(span), allocatable :: spans(:)

            if (count == capacity) then
                capacity = max(8, 2 * capacity)
                allocate(more(capacity))
                if (count > 0) more(:count) = aliases(:count)
                call move_alloc(more, aliases)
                if (present(sources)) then
                    allocate(spans(capacity))
                    if (count > 0) spans(:count) = sources(:count)
                    call move_alloc(spans, sources)
                end if
            end if
            count = count + 1
            aliases(count) = name
            if (present(sources)) sources(count) = source
        end subroutine append
    end subroutine collect_association_names

    ! Associations are in opening order. Their selectors are outside the
    ! body, so even earlier names in the same header are invisible there.
    integer function association_at(v,t,scope,names,aliases) result(id)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t,scope
        type(local_names), intent(in) :: names
        type(association_name), intent(in) :: aliases(:)
        type(entity_ref) :: ref
        integer :: k
        id=0
        do k=size(aliases),1,-1
            associate(a=>aliases(k))
                if (a%first>0) then
                    if (t<a%first.or.t>a%last) cycle
                else if (a%concurrent_index) then
                    if (t<=v%stmt(a%opening).or.t>v%stmt(a%closing+1)) cycle
                else
                    if (t<=v%stmt(a%opening+1).or.t>v%stmt(a%closing)) cycle
                end if
                if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,a%token)) cycle
                ! A declaration in a nested BLOCK takes precedence. Bounds
                ! also exclude synthetic main scopes beyond the last statement.
                ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.true.)
                if (ref%scope>a%opening.and.ref%scope<a%closing) return
                id=k
                return
            end associate
        end do
    end function

    ! Bind bare names with lists only. A component needs its base type;
    ! a local declaration of the same spelling is not evidence for it.
    subroutine bind_references(v, tree, st, scope, names, bindings, linked, aliases, kinds, lookup)
        type(project_lookup), optional, intent(inout) :: lookup
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(reference_binding), optional, intent(out) :: bindings(:)
        integer, optional, intent(out) :: kinds(:)
        type(binding_map), optional, intent(in) :: linked
        type(association_name), optional, intent(in) :: aliases(:)
        integer :: i, kind

        ! Write records directly: passing bindings(:)%kind as an array
        ! argument can create a temporary for every expression.
        if (present(bindings) .eqv. present(kinds)) error stop 'bind_references: expected one result array'
        if (present(kinds)) kinds(:tree%count) = unbound
        ! INTENT(OUT) restores the default values of all record fields.
        if (present(linked)) then
            if (.not. linked%valid_for(v)) return
        end if
        do i = 1, tree%count
            if (tree%nodes(i)%kind /= reference_node) cycle
            kind = reference_kind(i)
            if (present(kinds)) kinds(i) = kind
            if (present(bindings)) bindings(i)%kind = kind
        end do
    contains
        integer function reference_kind(node) result(category)
            integer, intent(in) :: node
            type(entity_ref) :: ref
            type(binding_result) :: answer
            type(span) :: shape
            integer :: base, t, parent
            logical :: covered

            category = unbound
            parent = tree%nodes(node)%parent
            if (parent /= 0) then
                if (tree%nodes(parent)%kind == coindexed_node) then
                    category = data_binding
                    return
                end if
                if (tree%component_parent(node)/=0) return
            end if
            base = tree%nodes(node)%child
            ! A literal or final image selector can only be followed by a substring range.
            if (tree%nodes(base)%kind == literal_node .or. v%text(v%hi(tree%nodes(base)%last)) == ']') &
                category = data_binding
            if (tree%nodes(base)%kind /= name_node) return
            t = tree%nodes(base)%token
            if (present(aliases)) then
                if (association_at(v, t, scope, names, aliases) /= 0) then
                    category = data_binding
                    return
                end if
            end if
            if (present(linked)) then
                call linked%at(t, answer, covered)
                if (covered) then
                    select case (answer%kind)
                    case (procedure_binding, intrinsic_binding, indirect_binding, data_binding, type_binding)
                        category = answer%kind
                    end select
                    return
                end if
            end if
            ref = names%find(v%text, v%lo, v%hi, v%hash, t, scope, host=.false.)
            if (ref%statement/=0) then
                if (ref%callable) then
                    category = procedure_binding
                    return
                end if
                ! A scalar type declaration alone can also type an external.
                shape = declared_shape(st, ref)
                if (shape%first /= 0) category = data_binding
            end if
            if (category==unbound.and.present(lookup)) category=lookup%imported_reference(v,scope,t)
        end function reference_kind
    end subroutine bind_references
end module expression_bindings
