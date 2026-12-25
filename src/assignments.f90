! R1033. Keep selection of a specific independent of the checks that
! require a definable destination or runtime shape information.
submodule (flint_semantics) assignment_analysis
    use flint_roles, only: role_lhs, role_rhs, role_condition
    use flint_statements, only: stmt_where, stmt_where_stmt
    use declared_types, only: unknown, whole, cmplx_type, derived, string_type, boolean, is_constant, is_input, is_polymorphic
    use argument_checks, only: shape_operand, expression_extents
    use procedure_checks, only: compare_type
    use type_facts, only: same_kind
    implicit none
    type operand_info
        type(type_fact) :: fact
        type(reference_binding) :: ref
        integer :: node=0, extent(15)=-1
    end type
contains
    module procedure assignment
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: refs(:)
        type(operand_info) :: lhs,rhs,mask
        type(argument_check) :: check
        type(procedure_interface), pointer :: sig
        integer :: i,current,shift,p,opening
        logical :: masked,unresolved
        if (.not.self%typed.or..not.self%trees) return
        if (self%items(s)%kind/=stmt_assignment.and.self%items(s)%action_kind/=stmt_assignment) return
        call self%regions(s,regions,access=.true.)
        do i=1,regions%count
            select case(regions%items(i)%role)
            case(role_lhs)
                call capture(lhs)
            case(role_rhs)
                call capture(rhs)
            case(role_condition)
                if (self%items(s)%kind==stmt_where_stmt) call capture(mask)
            end select
        end do
        if (lhs%node==0.or.rhs%node==0) return
        call self%translate(s,current,shift)
        masked=self%scopes(current)%kind==stmt_where_stmt
        p=self%scopes(current)%parent
        if (p>0) masked=masked.or.self%scopes(p)%kind==stmt_where
        if (lhs%node==name_node.and.iand(lhs%ref%attributes,is_assumed_size)/=0) call check%reject(assignment_assumed_size)
        if (iand(lhs%ref%attributes,is_constant)/=0.or.(iand(lhs%ref%attributes,is_input)/=0.and. &
            iand(lhs%ref%attributes,is_pointer)==0)) call check%reject(assignment_destination)
        if (lhs%node/=name_node.and.lhs%node/=reference_node) call check%uncertain(assignment_destination)
        if (lhs%node==reference_node.and.lhs%ref%kind/=data_binding) call check%uncertain(assignment_destination)
        if (masked.and.lhs%fact%rank==0) call check%reject(assignment_rank)
        if (self%items(s)%kind==stmt_where_stmt) then
            if (mask%fact%category==unknown) then
                call check%uncertain(assignment_operand)
            else if (mask%fact%category/=boolean) then
                call check%reject(assignment_types)
            end if
            if (mask%fact%rank==0) call check%reject(assignment_rank)
            call conform(mask,.false.)
        end if
        opening=self%assignment_interface(self%scopes(current)%scope)
        unresolved=opening<0
        if (opening>0) call dispatch()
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
        subroutine capture(x)
            type(operand_info), intent(out) :: x
            integer :: root,n
            call self%expression(s,regions%items(i),tree,facts,refs,resolve_data=.true.)
            root=tree%root
            if (root==0) return
            x%fact=facts(root)
            x%ref=refs(root)
            x%node=tree%nodes(root)%kind
            n=x%fact%rank
            if (n<1.or.n>size(x%extent)) return
            call expression_extents(self%context,tree,facts,refs,shape_operand(tree,facts,root),x%extent(:n))
        end subroutine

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
                        call check%uncertain(assignment_shape)
                    else if (lhs%extent(j)/=other%extent(j)) then
                        call check%reject(assignment_shape)
                    end if
                end do
            end if
        end subroutine

        subroutine dispatch()
            type(argument_check) :: match
            integer, allocatable :: ids(:)
            integer :: j,level,possible(2),selected(2)
            unresolved=.true.
            if (associated(self%lookup)) then
                call self%lookup%assignment_specifics(opening,ids)
            else
                call self%names%specifics(self%context,self%scopes,opening,stmt_subroutine,ids)
            end if
            if (.not.allocated(ids)) return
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
