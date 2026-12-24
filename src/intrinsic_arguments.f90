! Associate actual expressions with dummy slots. Consult operand facts
! only when more than one signature fits the written arguments.
! A failed match leaves the procedure identity intact.
module intrinsic_arguments
    use intrinsic_catalog, only: argument_form, max_dummies, forms, fixed_slots, reduction_slots, complex_slots
    use type_facts, only: type_fact
    use declared_types, only: unknown, boolean, cmplx_type, whole
    use expressions, only: expression_tree, keyword_node, triplet_node, literal_node
    use semantic_views, only: semantic_source
    use declarations, only: spelling, keyword_length
    use project_names, only: names
    implicit none
    private
    public :: argument_map, match_arguments
    integer, parameter, public :: matched=0, missing_argument=1, extra_argument=2, &
        unknown_keyword=3, duplicate_argument=4, positional_after_keyword=5, section_argument=6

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
        type(names) :: keywords
        integer :: j,slot,positional,value
        logical :: named,seen_keyword
        character(keyword_length) :: key

        positional=0
        seen_keyword=.false.
        j=tree%nodes(base)%next
        do while(j/=0)
            if (tree%nodes(j)%kind==triplet_node) then
                args%status=section_argument
                return
            end if
            named=tree%nodes(j)%kind==keyword_node
            if (named) then
                seen_keyword=.true.
                value=tree%nodes(j)%child
                key=spelling(v%text,v%lo,v%hi,tree%nodes(j)%token)
                if (form%variadic) then
                    call numbered_keyword(key,positional,keywords,slot,args%status)
                    if (args%status/=matched) return
                else
                    slot=0
                    if (key/='') slot=findloc(form%dummy,key,dim=1)
                    if (key/=''.and.key==form%alternate) then
                        slot=form%alternate_slot
                        args%alternate=.true.
                    end if
                    if (slot==0) then
                        args%status=unknown_keyword
                        return
                    end if
                end if
            else
                if (seen_keyword) then
                    args%status=positional_after_keyword
                    return
                end if
                positional=positional+1
                slot=positional
                value=j
                if (.not.form%variadic) then
                    if (slot>max_dummies) then
                        args%status=extra_argument
                        return
                    end if
                    if (form%dummy(slot)=='') then
                        args%status=extra_argument
                        return
                    end if
                end if
            end if
            ! For MIN/MAX only A1 and A2 need direct access. The type
            ! rule visits every argument in its original source order.
            if (.not.form%variadic.or.slot<=form%required) then
                if (args%value(slot)/=0) then
                    args%status=duplicate_argument
                    return
                end if
                args%value(slot)=value
                args%by_name(slot)=named
            end if
            j=tree%nodes(j)%next
        end do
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

    ! Numbered dummies A1, A2, ... may be sparse. Store only encountered
    ! keywords, and saturate the slot outside the positional range.
    subroutine numbered_keyword(key,positional,keywords,slot,status)
        character(*), intent(in) :: key
        integer, intent(in) :: positional
        type(names), intent(inout) :: keywords
        integer, intent(out) :: slot,status
        integer :: i,digit,before

        status=unknown_keyword
        if (key(:1)/='a'.or.index('123456789',key(2:2))==0) return
        slot=0
        do i=2,len_trim(key)
            digit=index('0123456789',key(i:i))-1
            if (digit<0) return
            if (slot>(huge(slot)-digit)/10) then
                slot=huge(slot)
            else
                slot=slot*10+digit
            end if
        end do
        status=duplicate_argument
        if (slot<=positional) return
        before=keywords%n
        call keywords%add(key)
        if (keywords%n==before) return
        status=matched
    end subroutine
end module intrinsic_arguments
