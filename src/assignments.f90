! R1033. Keep selection of a specific independent of the checks that
! require a definable destination or runtime shape information.
submodule (flint_semantics) assignment_analysis
    use flint_roles, only: role_lhs, role_rhs, role_condition, role_pointer
    use flint_statements, only: stmt_where, stmt_where_stmt
    use declared_types, only: unknown, whole, cmplx_type, derived, string_type, boolean, is_polymorphic
    use argument_checks, only: shape_operand, expression_extents
    use expression_results, only: same_span
    use procedure_checks, only: compare_type, check_destination
    use type_facts, only: same_kind
    implicit none
contains
    module procedure assignment
        type(assignment_workspace), target :: local
        type(assignment_workspace), pointer :: w
        type(assignment_operands) :: pair
        integer :: i,current,shift,opening
        if (.not.self%typed.or..not.self%trees) return
        if (self%items(s)%kind/=stmt_assignment.and.self%items(s)%action_kind/=stmt_assignment) return
        w=>local
        if (present(work)) w=>work
        call self%regions(s,w%regions,access=.true.)
        do i=1,w%regions%count
            associate(r=>w%regions%items(i))
                select case(r%role)
                case(role_pointer)
                    answer%pointer=.true.
                    return
                case(role_condition)
                    if (self%items(s)%kind/=stmt_where_stmt) cycle
                case(role_lhs,role_rhs)
                case default
                    cycle
                end select
                call self%expression(s,r,w%tree,w%facts,w%refs,resolve_data=.true.)
                if (w%tree%root==0) return
                call capture_operand(self%context,r%role,w%tree,w%facts,w%refs,pair)
            end associate
        end do
        call self%translate(s,current,shift)
        opening=self%assignment_interface(self%scopes(current)%scope)
        answer=assess_assignment(self,current,opening,pair)
    end procedure

    module procedure capture_operand
        integer :: root,n
        type(operand_info) :: x
        root=tree%root
        x%fact=facts(root)
        x%ref=refs(root)
        x%node=tree%nodes(root)%kind
        if (x%fact%invalid_section.or.x%fact%shape_conflict) call pair%destination%reject(assignment_shape)
        n=x%fact%rank
        if (n>=1.and.n<=size(x%extent)) &
            call expression_extents(v,tree,facts,refs,shape_operand(tree,facts,root),x%extent(:n),x%spans(:n))
        select case(role)
        case(role_lhs)
            pair%lhs=x
            if (x%node==name_node.and.iand(x%ref%attributes,is_assumed_size)/=0) &
                call pair%destination%reject(assignment_assumed_size)
            call check_destination(pair%destination,tree,facts,refs,root,assignment_destination,actual_argument=.false.)
        case(role_rhs)
            pair%rhs=x
        case(role_condition)
            pair%mask=x
        end select
    end procedure

    module procedure assess_assignment
        type(argument_check) :: check
        type(procedure_interface), pointer :: sig
        type(operand_info) :: lhs,rhs,mask
        integer :: p
        logical :: masked,unresolved
        lhs=pair%lhs
        rhs=pair%rhs
        mask=pair%mask
        check=pair%destination
        if (lhs%node==0.or.rhs%node==0) return
        masked=self%scopes(current)%kind==stmt_where_stmt
        p=self%scopes(current)%parent
        if (p>0) masked=masked.or.self%scopes(p)%kind==stmt_where
        if (masked.and.lhs%fact%rank==0) call check%reject(assignment_rank)
        if (self%scopes(current)%kind==stmt_where_stmt) then
            if (mask%fact%category==unknown) then
                call check%uncertain(assignment_operand)
            else if (mask%fact%category/=boolean) then
                call check%reject(assignment_types)
            end if
            if (mask%fact%rank==0) call check%reject(assignment_rank)
            call conform(mask,.false.)
        end if
        unresolved=opening<0
        if (opening>0.or.(opening==0.and.lhs%fact%category==derived)) call dispatch()
        if (answer%specific%kind==procedure_binding) then
            sig=>self%signature(answer%specific)
            if (masked.and..not.sig%elemental) call check%reject(assignment_elemental)
            if (sig%elemental) call conform(rhs,.false.)
            if (sig%dummy(1)%intent/=intent_out.and.sig%dummy(1)%intent/=intent_inout) &
                call check%uncertain(assignment_destination)
        else if (unresolved.or.lhs%fact%category==derived.or.rhs%fact%category==derived) then
            call check%uncertain(assignment_dispatch)
        else
            call intrinsic_assignment()
        end if
        answer%status=check%status
        answer%reason=check%reason
    contains
        subroutine intrinsic_assignment()
            associate(a=>lhs%fact,b=>rhs%fact)
                if (a%category==unknown.or.b%category==unknown) then
                    call check%uncertain(assignment_operand)
                else if (a%category>=whole.and.a%category<=cmplx_type) then
                    if (b%category<whole.or.b%category>cmplx_type) call check%reject(assignment_types)
                else if (a%category/=b%category) then
                    call check%reject(assignment_types)
                else if (a%category==string_type) then
                    if (a%kind_form==kind_unknown.or..not.same_kind(a,b)) call check%uncertain(assignment_types)
                end if
            end associate
            if (iand(lhs%ref%attributes,is_polymorphic)/=0) call check%uncertain(assignment_types)
            call conform(rhs,lhs%node==name_node.and.iand(lhs%ref%attributes,is_allocatable)/=0.and..not.masked)
        end subroutine

        subroutine conform(other,reallocate)
            type(operand_info), intent(in) :: other
            logical, intent(in) :: reallocate
            integer :: n,j
            n=other%fact%rank
            if (n<0.or.lhs%fact%rank<0.or.n>size(lhs%extent)) then
                call check%uncertain(assignment_rank)
            else if (n>0.and.n/=lhs%fact%rank) then
                call check%reject(assignment_rank)
            else if (.not.reallocate) then
                do j=1,n
                    if (lhs%extent(j)<0.or.other%extent(j)<0) then
                        if (same_span(lhs%spans(j),other%spans(j))) cycle
                        call check%uncertain(assignment_shape)
                    else if (lhs%extent(j)/=other%extent(j)) then
                        call check%reject(assignment_shape)
                    end if
                end do
            end if
        end subroutine

        subroutine dispatch()
            type(argument_check) :: match
            integer, allocatable :: ids(:),bound(:)
            integer :: j,level,possible(2),selected(2)
            unresolved=.true.
            if (associated(self%lookup)) then
                if (opening>0) then
                    call self%lookup%assignment_specifics(opening,ids)
                    if (.not.allocated(ids)) return
                end if
                if (lhs%fact%category==derived.and.self%lookup%has_bound_assignments) then
                    call self%lookup%bound_assignments(lhs%fact%project_definition,bound)
                    if (allocated(bound)) then
                        if (iand(lhs%ref%attributes,is_polymorphic)/=0.or.allocated(ids)) return
                        call move_alloc(bound,ids)
                    end if
                end if
            else if (opening>0) then
                call self%names%specifics(self%context,self%scopes,opening,stmt_subroutine,ids)
            end if
            if (.not.allocated(ids)) then
                unresolved=opening>0
                return
            end if
            possible=0
            selected=0
            do j=1,size(ids)
                if (associated(self%lookup)) then
                    sig=>self%lookup%signature(ids(j))
                else
                    sig=>self%names%signature(ids(j))
                end if
                if (.not.associated(sig)) return
                if (.not.allocated(sig%dummy)) return
                if (size(sig%dummy)/=2) cycle
                match=argument_check()
                call compare_type(match,sig%dummy(1),sig%names(1),lhs%fact,self%context,ids(j),self%names%processor,self%lookup)
                call compare_type(match,sig%dummy(2),sig%names(2),rhs%fact,self%context,ids(j),self%names%processor,self%lookup)
                if (match%status==arguments_invalid) cycle
                if (min(lhs%fact%rank,rhs%fact%rank)<0) return
                if (sig%elemental) then
                    if (rhs%fact%rank/=0.and.lhs%fact%rank/=rhs%fact%rank) cycle
                else
                    if (any(sig%dummy%declared%rank<0)) return
                    if (any(sig%dummy%declared%rank/=[lhs%fact%rank,rhs%fact%rank])) cycle
                end if
                level=merge(2,1,sig%elemental)
                possible(level)=possible(level)+1
                if (match%status==arguments_valid) selected(level)=ids(j)
            end do
            level=merge(1,2,possible(1)>0)
            unresolved=possible(level)>0
            if (possible(level)/=1.or.selected(level)==0) return
            answer%specific%kind=procedure_binding
            if (associated(self%lookup)) then
                answer%specific%project_subroutine=selected(level)
            else
                answer%specific%local_subroutine=selected(level)
            end if
        end subroutine
    end procedure
end submodule
