! Associate actual expressions with dummy slots. Consult operand facts
! only when more than one signature fits the written arguments.
! A failed match leaves the procedure identity intact.
module intrinsic_arguments
    use intrinsic_catalog, only: argument_form, max_dummies, forms, fixed_slots, reduction_slots, complex_slots
    use type_facts, only: type_fact
    use declared_types, only: unknown, boolean, cmplx_type, whole
    use expressions, only: expression_tree, literal_node
    use semantic_views, only: semantic_source
    use argument_association, only: associate_actuals, matched, missing_argument, extra_argument, &
        unknown_keyword, duplicate_argument, positional_after_keyword, section_argument
    implicit none
    private
    public :: matched, missing_argument, extra_argument, unknown_keyword, duplicate_argument, &
              positional_after_keyword, section_argument
    public :: argument_map, match_arguments
    type argument_map
        ! Node indices refer to the actual values, skipping keyword wrappers.
        integer :: value(max_dummies)=0
        logical :: by_name(max_dummies)=.false.
        logical :: alternate=.false.
        ! A two-positional-argument call can leave the second node
        ! unresolved between slots two and three. Never fill both.
        integer :: unresolved=0
        integer :: status=matched
    end type
contains
    subroutine match_arguments(form,v,tree,base,args,facts)
        type(argument_form), intent(in) :: form
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(argument_map), intent(out) :: args
        type(type_fact), optional, intent(in) :: facts(:)
        integer :: first
        ! ATAN(X) and ATAN(Y,X) have different required keyword sets.
        first=tree%nodes(base)%next
        if (form%unary_form/=0.and.first/=0) then
            if (tree%nodes(first)%next==0) then
                call associate_form(forms(form%unary_form),v,tree,base,args,facts)
                return
            end if
        end if
        call associate_form(form,v,tree,base,args,facts)
    end subroutine

    subroutine associate_form(form,v,tree,base,args,facts)
        type(argument_form), intent(in) :: form
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(argument_map), intent(out) :: args
        type(type_fact), optional, intent(in) :: facts(:)
        integer :: j,slot
        call associate_actuals(v,tree,base,form%dummy,args%value,args%status,args%by_name, &
            form%alternate,form%alternate_slot,args%alternate,form%variadic,form%required)
        if (args%status/=matched) return
        if (any(args%value(:form%required)==0)) args%status=missing_argument
        if (args%status/=matched.or.form%positional==fixed_slots) return
        j=args%value(2)
        if (j==0.or.args%by_name(2).or.args%value(3)/=0) return
        slot=0
        if (present(facts)) then
            select case(form%positional)
            case(complex_slots)
            ! CMPLX(complex,kind) versus CMPLX(real-or-integer,y).
                associate(x=>facts(args%value(1)))
                    if (x%category==cmplx_type) then
                        slot=3
                    else if (x%category/=unknown.or.tree%nodes(args%value(1))%kind==literal_node.or. &
                             facts(j)%rank>0.or..not.any(facts(j)%category==[whole,unknown])) then
                        slot=2
                    end if
                end associate
            case(reduction_slots)
                if (facts(j)%category==boolean.or.(facts(j)%category==unknown.and.facts(j)%rank>0)) then
                    slot=3
                else if (facts(j)%category/=unknown) then
                    slot=2
                end if
            end select
        end if
        args%value(2)=0
        if (slot==0) then
            args%unresolved=j
        else
            args%value(slot)=j
        end if
    end subroutine

end module intrinsic_arguments
