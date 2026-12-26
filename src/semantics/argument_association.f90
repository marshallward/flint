! Associate actual values in source order. Caller-owned slots can be fixed
! catalog storage or sized to the declared interface. Required slots and
! type-dependent alternatives are checked by the signature provider.
module argument_association
    use expressions, only: expression_tree, keyword_node, triplet_node
    use semantic_views, only: semantic_source
    use type_facts, only: selector
    use project_names, only: names
    implicit none
    private
    public :: associate_actuals
    integer, parameter, public :: matched=0, missing_argument=1, extra_argument=2, &
        unknown_keyword=3, duplicate_argument=4, positional_after_keyword=5, section_argument=6

contains
    subroutine associate_actuals(v,tree,base,dummy,values,status,by_name,alternate,alternate_slot, &
                                 alternate_used,variadic,required,source_slots)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        character(*), intent(in) :: dummy(:)
        integer, optional, intent(in) :: alternate_slot,required
        character(*), optional, intent(in) :: alternate
        integer, intent(out) :: values(:),status
        logical, optional, intent(out) :: by_name(:),alternate_used
        logical, optional, intent(in) :: variadic
        integer, allocatable, optional, intent(out) :: source_slots(:)
        type(names) :: keywords
        integer :: j,slot,positional,value,limit,position
        logical :: named,seen_keyword,numbered
        character(63) :: key

        status=matched
        values=0
        if (present(by_name)) by_name=.false.
        if (present(alternate_used)) alternate_used=.false.
        numbered=.false.
        if (present(variadic)) numbered=variadic
        limit=size(values)
        if (numbered) limit=required
        positional=0
        seen_keyword=.false.
        ! Only CALL requests source positions. Count direct arguments,
        ! independent of the size of their expression subtrees.
        if (present(source_slots)) then
            position=0
            j=tree%nodes(base)%next
            do while(j/=0)
                position=position+1
                j=tree%nodes(j)%next
            end do
            allocate(source_slots(position))
            position=0
        end if
        j=tree%nodes(base)%next
        do while(j/=0)
            if (tree%nodes(j)%kind==triplet_node) then
                status=section_argument
                return
            end if
            named=tree%nodes(j)%kind==keyword_node
            if (named) then
                seen_keyword=.true.
                value=tree%nodes(j)%child
                key=selector(v,v%lo(tree%nodes(j)%token),v%hi(tree%nodes(j)%token))
                if (numbered) then
                    call numbered_keyword(key,positional,keywords,slot,status)
                    if (status/=matched) return
                else
                    slot=0
                    if (key/='') slot=findloc(dummy,key,dim=1)
                    if (present(alternate)) then
                        if (key/=''.and.key==alternate) then
                            slot=alternate_slot
                            alternate_used=.true.
                        end if
                    end if
                    if (slot==0) then
                        status=unknown_keyword
                        return
                    end if
                end if
            else
                if (seen_keyword) then
                    status=positional_after_keyword
                    return
                end if
                positional=positional+1
                slot=positional
                value=j
                if (.not.numbered) then
                    if (slot>size(dummy)) then
                        status=extra_argument
                        return
                    end if
                    if (dummy(slot)=='') then
                        status=extra_argument
                        return
                    end if
                end if
            end if
            ! For MIN/MAX only A1 and A2 need direct access. The type
            ! rule visits every argument in its original source order.
            if (slot<=limit) then
                if (values(slot)/=0) then
                    status=duplicate_argument
                    return
                end if
                values(slot)=value
                if (present(by_name)) by_name(slot)=named
            end if
            if (present(source_slots)) then
                position=position+1
                source_slots(position)=slot
            end if
            j=tree%nodes(j)%next
        end do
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
end module argument_association
