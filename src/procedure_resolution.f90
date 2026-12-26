! Select from already visible specific procedures. Calls and defined
! assignments have different association rules but the same precedence.
module procedure_resolution
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree
    use symbols, only: local_names
    use project_reader, only: project_lookup
    use procedure_interfaces, only: procedure_interface
    use procedure_checks, only: applicable,compare_type
    use type_facts, only: type_fact,reference_binding,arguments_valid,arguments_invalid,selector
    use syntax, only: statement
    use intrinsic_catalog, only: intrinsic_id,procedures,ieee_procedure
    use argument_checks, only: argument_check
    implicit none
    private
    public :: choose_specific,choose_assignment,bound_signature,visible_intrinsic
contains
    ! A module rename can hide a generic intrinsic even when the local
    ! spelling is itself in the catalog. Infer and Effects need the same id.
    integer function visible_intrinsic(v,st,scope,names,t,lookup) result(id)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope,t
        type(local_names), intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        integer :: candidate,opening
        character(63) :: key
        id=0
        key=selector(v,v%lo(t),v%hi(t))
        candidate=intrinsic_id(key,modeled_only=.true.)
        if (candidate/=0) then
            if (procedures(candidate)%family==ieee_procedure) candidate=0
        end if
        if (candidate==0.or..not.names%allows_intrinsic(v,st,t,scope,present(lookup))) then
            if (present(lookup)) then
                id=lookup%imported_intrinsic(v,scope,trim(key))
            else
                id=names%module_parameter(v,st,t,scope,opening,procedure_only=.true.)
            end if
            return
        end if
        if (present(lookup)) then
            if (.not.lookup%allows_intrinsic(v,scope,trim(procedures(candidate)%name))) return
        end if
        id=candidate
    end function

    function bound_signature(names,lookup,binding) result(sig)
        type(local_names), target, intent(in) :: names
        type(project_lookup), optional, intent(in) :: lookup
        type(reference_binding), intent(in) :: binding
        type(procedure_interface), pointer :: sig
        if (present(lookup)) then
            sig=>lookup%signature(max(binding%project_function,binding%project_subroutine))
        else
            sig=>names%signature(max(binding%local_function,binding%local_subroutine))
        end if
    end function

    integer function choose_specific(v,tree,base,facts,names,lookup,candidates) result(target)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base,candidates(:)
        type(type_fact), intent(in) :: facts(:)
        type(local_names), intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        logical :: possible
        call select_candidate(v,names,lookup,candidates,target,possible,facts,tree,base)
    end function

    subroutine choose_assignment(v,names,lookup,candidates,lhs,rhs,target,possible)
        type(semantic_source), intent(in) :: v
        type(local_names), intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        integer, intent(in) :: candidates(:)
        type(type_fact), intent(in) :: lhs,rhs
        integer, intent(out) :: target
        logical, intent(out) :: possible
        call select_candidate(v,names,lookup,candidates,target,possible,[lhs,rhs])
    end subroutine

    ! A missing interface can still compete. An uncertain match counts
    ! against uniqueness, but cannot by itself establish a specific.
    subroutine select_candidate(v,names,lookup,ids,target,possible,facts,tree,base)
        type(semantic_source), intent(in) :: v
        type(local_names), target, intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        integer, intent(in) :: ids(:)
        integer, intent(out) :: target
        logical, intent(out) :: possible
        type(type_fact), intent(in) :: facts(:)
        type(expression_tree), optional, intent(in) :: tree
        integer, optional, intent(in) :: base
        type(procedure_interface), pointer :: sig
        type(argument_check) :: match
        integer :: i,level,matches(2),selected(2)
        target=0
        possible=.true.
        matches=0
        selected=0
        do i=1,size(ids)
            if (present(lookup)) then
                sig=>lookup%signature(ids(i))
            else
                sig=>names%signature(ids(i))
            end if
            if (.not.associated(sig)) return
            if (.not.allocated(sig%dummy)) return
            if (present(tree)) then
                match=applicable(sig,v,tree,base,facts,ids(i),names%processor,lookup)
                if (match%status==arguments_invalid) cycle
            else
                if (size(sig%dummy)/=2) cycle
                match=argument_check()
                call compare_type(match,sig%dummy(1),sig%names(1),facts(1),v,ids(i),names%processor,lookup)
                call compare_type(match,sig%dummy(2),sig%names(2),facts(2),v,ids(i),names%processor,lookup)
                if (match%status==arguments_invalid) cycle
                if (any(facts%rank<0)) return
                if (sig%elemental) then
                    if (facts(2)%rank/=0.and.facts(1)%rank/=facts(2)%rank) cycle
                else
                    if (any(sig%dummy%declared%rank<0)) return
                    if (any(sig%dummy%declared%rank/=facts%rank)) cycle
                end if
            end if
            level=merge(2,1,sig%elemental)
            matches(level)=matches(level)+1
            if (match%status==arguments_valid) selected(level)=ids(i)
        end do
        level=merge(1,2,matches(1)>0)
        possible=matches(level)>0
        if (matches(level)==1) target=selected(level)
    end subroutine
end module
