! Top-level expression slots in a classified statement. All indices refer
! to the same semantic view as the statement, never to physical lexemes.
module expression_regions
    use declarations, only: span, spelling, keyword_length, group_end
    use syntax, only: statement, statement_head, classify_head
    use expansion, only: semantic_source
    implicit none
    private
    public :: region_list, expression_region, collect_regions

    type expression_region
        type(span) :: tokens
        character(16) :: role
        integer :: associate_name=0
    end type
    type region_list
        type(expression_region), allocatable :: items(:)
        integer :: count=0
        character(11) :: coverage
    end type
contains
    ! Reuse the result buffer across statements. Coverage describes the
    ! boundaries found, not the validity or meaning of any expression.
    subroutine collect_regions(view,s,item,result)
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: s
        type(statement), intent(in) :: item
        type(region_list), intent(inout) :: result
        integer :: first,last,p,q
        type(statement_head) :: action

        first=view%stmt(s)+1
        last=view%stmt(s+1)
        p=item%code
        result%count=0
        result%coverage='complete'
        if (first>last) return
        if (p<first.or.p>last) then
            result%coverage='unsupported'
            return
        end if
        select case(item%kind)
        case ('declaration')
            call declaration_regions()
        case ('parameter')
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,'parameter')
            else
                call incomplete()
            end if
        case ('assignment')
            call assignment(p)
        case ('associate')
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,'association')
            else
                call incomplete()
            end if
        case ('if','where')
            call condition(p+1)
        case ('branch')
            q=p+1
            if (word(q)=='if'.or.word(q)=='where') q=q+1
            if (word(q)=='(') call condition(q)
        case ('do')
            q=p+1
            if (word(q)==',') q=q+1
            if (q>last) return
            if (word(q+1)=='=') then
                call list(q+2,last,'loop')
            else if (word(q)=='while') then
                call condition(q+1)
            else
                call incomplete()
            end if
        case ('subroutine')
            ! A BIND clause can include a name expression.
            if (separator(item%name+1,last,'bind')<=last) call incomplete()
        case ('use','import','contains','empty','end','end-construct','block','program','module', &
              'public','private','interface','format','namelist')
            return
        case default
            if (item%action>0) then
                call condition(p+1)
                p=item%action
                action=classify_head(view%text,view%lo,view%hi,view%hash,p,last)
                if (action%assignment) then
                    call assignment(p)
                    return
                end if
            end if
            select case(word(p))
            case ('call')
                call actuals(p+1)
            case ('print')
                ! Only list-directed output has no format expression.
                if (word(p+1)/='*') then
                    call incomplete()
                else if (word(p+2)==',') then
                    call list(p+3,last,'output')
                else if (p+1/=last) then
                    call incomplete()
                end if
            case ('write')
                ! Control items have their own grammar. Keep output items
                ! available even when the controls have not been examined.
                q=finish(p+1)
                call incomplete()
                if (q>0.and.q<last) call list(q+1,last,'output')
            case ('continue','cycle','exit','else')
                return
            case ('return','stop')
                if (p<last) call incomplete()
            case ('implicit')
                if (word(p+1)/='none') call incomplete()
            case default
                call incomplete()
            end select
        end select
        if (result%count==0.and.result%coverage=='partial') result%coverage='unsupported'
    contains
        function word(t) result(value)
            integer, intent(in) :: t
            character(keyword_length) :: value
            value=''
            if (t>=first.and.t<=last) value=spelling(view%text,view%lo,view%hi,t)
        end function

        integer function finish(t) result(right)
            integer, intent(in) :: t
            right=0
            select case(word(t))
            case ('(','[','(/')
                right=group_end(view%text,view%lo,view%hi,t,last)
            end select
        end function

        subroutine incomplete()
            result%coverage='partial'
        end subroutine

        subroutine add(a,b,role)
            integer, intent(in) :: a,b
            character(*), intent(in) :: role
            type(expression_region), allocatable :: more(:)
            if (a>b) then
                call incomplete()
                return
            end if
            if (.not.allocated(result%items)) allocate(result%items(4))
            if (result%count==size(result%items)) then
                allocate(more(2*result%count))
                more(:result%count)=result%items
                call move_alloc(more,result%items)
            end if
            result%count=result%count+1
            result%items(result%count)=expression_region(span(a,b),role)
        end subroutine

        subroutine declaration_regions()
            integer :: i,a,b,r
            associate(d=>item%decl)
                if (d%spec%last>d%spec%first) then
                    select case(word(d%spec%first))
                    case ('type','class','procedure')
                        if (d%spec%last>d%spec%first+3) call incomplete()
                    case ('double')
                        if (d%spec%last>d%spec%first+1) call incomplete()
                    case ('character')
                        if (word(d%spec%first+1)=='(') then
                            call list(d%spec%first+2,d%spec%last-1,'character')
                        else
                            call incomplete()
                        end if
                    case default
                        call list(d%spec%first+2,d%spec%last-1,'kind')
                    end select
                end if
                do i=1,size(d%attributes)
                    a=d%attributes(i)%first
                    select case(word(a))
                    case ('dimension')
                        call list(a+2,d%attributes(i)%last-1,'bound')
                    case ('codimension','rank','bind')
                        call incomplete()
                    end select
                end do
                do i=1,size(d%entities)
                    associate(e=>d%entities(i))
                        a=e%tokens%first+1
                        b=e%tokens%last
                        if (e%initialization%first>0) b=e%initialization%first-1
                        if (a<=b.and.word(a)=='(') then
                            r=finish(a)
                            call list(a+1,r-1,'bound')
                            a=r+1
                        end if
                        if (a<=b) call incomplete()
                        if (e%initialization%first>0) then
                            call add(e%initialization%first+1,e%initialization%last,'initializer')
                        end if
                    end associate
                end do
            end associate
        end subroutine

        subroutine condition(opening)
            integer, intent(in) :: opening
            call add(opening+1,finish(opening)-1,'condition')
        end subroutine

        subroutine assignment(start)
            integer, intent(in) :: start
            integer :: t,r
            t=start+1
            do while(t<=last)
                select case(word(t))
                case ('=','=>')
                    call add(t+1,last,'rhs')
                    return
                case ('(','[')
                    r=finish(t)
                    if (r==0) exit
                    if (word(t)=='[') then
                        call incomplete()
                    else if (r>t+1) then
                        call list(t+1,r-1,'selector')
                    end if
                    t=r+1
                case ('%')
                    t=t+2
                case default
                    exit
                end select
            end do
            call incomplete()
        end subroutine

        subroutine actuals(start)
            integer, intent(in) :: start
            integer :: t,r
            t=start
            do while(t<=last)
                if (view%hash(t)==0) exit
                t=t+1
                if (t>last) return
                if (word(t)=='(') then
                    r=finish(t)
                    if (r==last) then
                        if (r>t+1) call list(t+1,r-1,'argument')
                        return
                    end if
                    if (r==0) exit
                    call incomplete()
                    t=r+1
                end if
                if (word(t)/='%') exit
                t=t+1
            end do
            call incomplete()
        end subroutine

        ! Return b+1 if absent, zero on an unbalanced group. Never split
        ! inside a nested call, array constructor or character literal.
        integer function separator(a,b,x) result(t)
            integer, intent(in) :: a,b
            character(*), intent(in) :: x
            character(keyword_length) :: w
            t=a
            do while(t<=b)
                w=word(t)
                if (w==x.or.(x==':'.and.w=='::')) return
                select case(w)
                case ('(','[','(/')
                    t=group_end(view%text,view%lo,view%hi,t,b)
                    if (t==0) return
                case (')',']','/)')
                    t=0
                    return
                end select
                t=t+1
            end do
        end function

        ! Section triplets may omit any endpoint. A double colon can be
        ! one token. Keep the operands neutral (also used for substrings
        ! and pointer bounds) until the designator has been resolved.
        subroutine selector(a,b)
            integer, intent(in) :: a,b
            integer :: t,r
            t=a
            do while(t<=b)
                r=separator(t,b,':')
                if (r==0) then
                    call incomplete()
                    return
                end if
                if (r>t) call add(t,r-1,'selector')
                t=r+1
            end do
        end subroutine

        subroutine list(a,b,role)
            integer, intent(in) :: a,b
            character(*), intent(in) :: role
            integer :: left,right,colon,n,value
            character(16), parameter :: limits(3)=[character(16)::'loop_start','loop_end','loop_step']
            left=a
            n=0
            do
                right=separator(left,b,',')-1
                if (right<left) then
                    call incomplete()
                    return
                end if
                n=n+1
                select case(role)
                case ('association')
                    if (right>=left+2.and.view%hash(left)/=0.and.word(left+1)=='=>') then
                        call add(left+2,right,role)
                        result%items(result%count)%associate_name=left
                    else
                        call incomplete()
                    end if
                case ('selector')
                    call selector(left,right)
                case ('kind','character')
                    value=left
                    if (left<right.and.word(left+1)=='=') value=left+2
                    if (role=='kind'.or.word(left)=='kind'.and.value>left) then
                        call add(value,right,'kind')
                    else if (word(value)/='*'.and.word(value)/=':') then
                        call add(value,right,'length')
                    end if
                case ('bound')
                    ! Assumed rank may be scanned as two periods.
                    if (.not.(word(left)=='..'.or. &
                        (right==left+1.and.word(left)=='.'.and.word(right)=='.'))) then
                        colon=separator(left,right,':')
                        value=left
                        if (colon<=right) then
                            if (colon>left) call add(left,colon-1,'lower_bound')
                            value=colon+1
                        end if
                        if (value<=right.and.word(value)/='*') call add(value,right,'upper_bound')
                    end if
                case ('parameter','argument')
                    if (left<right.and.word(left+1)=='=') then
                        call add(left+2,right,role)
                    else if (role=='parameter'.or.word(left)=='*') then
                        call incomplete()
                    else
                        call add(left,right,role)
                    end if
                case ('loop')
                    if (n>3) then
                        call incomplete()
                        return
                    end if
                    call add(left,right,limits(n))
                case ('output')
                    ! An I/O implied DO is not an expression. A top-level
                    ! equals inside the outer group starts its loop control.
                    if (word(left)=='('.and.finish(left)==right.and. &
                        separator(left+1,right-1,'=')<right) then
                        call incomplete()
                    else
                        call add(left,right,role)
                    end if
                end select
                if (right==b) exit
                left=right+2
            end do
            if (role=='loop'.and.n<2) call incomplete()
        end subroutine
    end subroutine
end module
