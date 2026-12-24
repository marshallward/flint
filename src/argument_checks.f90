! Requirements on a single associated actual. No procedure catalogue,
! source-name lookup or particular argument ordering is needed here.
module argument_checks
    use iso_fortran_env, only: int8, int16
    use type_facts, only: type_fact, reference_binding, arguments_valid, arguments_invalid, arguments_unknown
    use expressions, only: expression_tree, name_node, literal_node, group_node, component_node, positive, negative, &
                           reference_node, array_node, complex_node
    use binding_maps, only: data_binding, intrinsic_binding
    use flint_lexical, only: lexical_form, describe_atom, integer_rule
    use semantic_views, only: semantic_source
    use declared_types, only: attributes_known, is_constant, is_pointer, is_allocatable, is_optional, is_assumed_rank
    use expression_requirements, only: expression_requirement, requirement_unknown, requirement_conflict, &
                                       require_any, require_array
    implicit none
    private
    public :: argument_check, dummy_requirement, literal_axis, operand, check_arguments
    type dummy_requirement
        type(expression_requirement) :: expected
        ! Reason codes are supplied by the signature. A zero availability
        ! code means the argument need not be allocated/present/associated.
        integer :: conflict, missing
        integer(int16) :: required=0
        integer :: attribute_conflict=0, availability=0
        logical :: allow_assumed_rank=.false., name_only=.false.
    end type
    type argument_check
        integer(int8) :: status=arguments_valid, reason=0
    contains
        procedure :: apply
        procedure :: reject
        procedure :: uncertain
    end type
contains
    ! The caller associates actuals and checks required slots first.
    ! Absent optional arguments have node zero. A generic candidate can
    ! use this same comparison without an intrinsic identity or form.
    function check_arguments(rules,actuals,tree,facts,bindings) result(answer)
        type(dummy_requirement), intent(in) :: rules(:)
        integer, intent(in) :: actuals(:)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check) :: answer
        integer :: i,j
        do i=1,size(rules)
            if (actuals(i)==0) cycle
            j=actuals(i)
            ! Grouping preserves a value, but (x) is not the name x or
            ! an allocatable/pointer designator.
            if (rules(i)%name_only.and.tree%nodes(j)%kind/=name_node) then
                call answer%reject(rules(i)%conflict)
                cycle
            end if
            if (iand(rules(i)%required,ior(is_pointer,is_allocatable))/=0) then
                select case(tree%nodes(j)%kind)
                case(name_node,component_node,reference_node)
                case default
                    call answer%reject(rules(i)%conflict)
                    cycle
                end select
            end if
            j=operand(tree,j)
            call answer%apply(rules(i),tree%nodes(j)%kind,facts(j),bindings(j))
        end do
    end function

    ! Keep the first contradiction even if earlier evidence was incomplete.
    subroutine uncertain(self,code)
        class(argument_check), intent(inout) :: self
        integer, intent(in) :: code
        if (self%status/=arguments_valid) return
        self%status=arguments_unknown
        self%reason=int(code,int8)
    end subroutine

    subroutine reject(self,code)
        class(argument_check), intent(inout) :: self
        integer, intent(in) :: code
        if (self%status==arguments_invalid) return
        self%status=arguments_invalid
        self%reason=int(code,int8)
    end subroutine

    subroutine apply(self,rule,kind,fact,binding)
        class(argument_check), intent(inout) :: self
        type(dummy_requirement), intent(in) :: rule
        integer, intent(in) :: kind
        type(type_fact), intent(in) :: fact
        type(reference_binding), intent(in) :: binding
        integer(int16), parameter :: dynamic=ior(is_pointer,ior(is_allocatable,is_optional))
        integer(int16) :: flags,required
        integer :: conflict
        ! Attributes of an array declaration do not generally apply to
        ! an element, a section, or the result of a function reference.
        flags=0
        select case(kind)
        case(name_node,component_node)
            flags=binding%attributes
        case(reference_node)
            if (binding%kind==intrinsic_binding) flags=binding%attributes
            if (iand(rule%required,ior(is_pointer,is_allocatable))/=0) then
                if (binding%kind==data_binding.or.iand(binding%attributes,attributes_known)/=0) flags=attributes_known
            end if
        end select
        if (rule%expected%category/=require_any.or.rule%expected%rank/=require_any) then
            select case(rule%expected%assess(fact))
            case(requirement_conflict)
                call self%reject(rule%conflict)
            case(requirement_unknown)
                if (.not.(rule%allow_assumed_rank.and.rule%expected%rank==require_array.and. &
                    rule%expected%category==require_any.and.iand(flags,is_assumed_rank)/=0)) call self%uncertain(rule%missing)
            end select
        end if
        if (rule%availability/=0.and.(kind==name_node.or.kind==component_node)) then
            if (iand(flags,dynamic)/=0) call self%uncertain(rule%availability)
            if (iand(flags,ior(attributes_known,is_constant))==0) call self%uncertain(rule%missing)
        end if
        required=rule%required
        if (rule%expected%constant) required=ior(required,is_constant)
        if (kind==literal_node.or.kind==complex_node) flags=ior(attributes_known,is_constant)
        if (kind==array_node.and.iand(required,is_constant)==0) flags=attributes_known
        if (iand(flags,required)==required) return
        conflict=merge(rule%attribute_conflict,rule%conflict,rule%attribute_conflict/=0)
        if (iand(flags,attributes_known)/=0) then
            call self%reject(conflict)
        else
            call self%uncertain(rule%missing)
        end if
    end subroutine

    integer function operand(tree,j) result(i)
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        i=j
        do while (tree%nodes(i)%kind==group_node)
            i=tree%nodes(i)%child
        end do
    end function

    ! Only the relation to a possible rank matters. Saturating at 16
    ! avoids host integer overflow even for very long literal spellings.
    logical function literal_axis(v,tree,j,axis) result(known)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        integer, intent(out) :: axis
        type(lexical_form) :: form
        integer :: i,t,sign,offset
        known=.false.
        sign=1
        i=j
        do
            select case(tree%nodes(i)%kind)
            case (negative)
                sign=-sign
            case (positive,group_node)
            case (literal_node)
                exit
            case default
                return
            end select
            i=tree%nodes(i)%child
        end do
        call describe_atom(v%text,v%lo,v%hi,tree%nodes(i)%first,tree%nodes(i)%last,form)
        if (form%rule/=integer_rule.or.form%constraint/=0) return
        offset=v%lo(form%body%token)
        axis=0
        do t=offset+form%body%first,offset+form%body%last
            axis=min(16,10*axis+iachar(v%text(t))-iachar('0'))
        end do
        axis=sign*axis
        known=.true.
    end function
end module
