! Top-level expression slots in a classified statement. All indices refer
! to the same semantic view as the statement, never to physical lexemes.
module expression_regions
    use declarations, only: span, spelling, keyword_length, group_end
    use syntax, only: statement, statement_head, classify_head
    use expansion, only: semantic_source
    use concurrent_syntax, only: concurrent_header, read_concurrent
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
    subroutine collect_regions(view,s,item,result,access)
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: s
        type(statement), intent(in) :: item
        type(region_list), intent(inout) :: result
        logical, optional, intent(in) :: access
        logical :: targets
        integer :: first,last,p,q
        type(statement_head) :: action

        targets=.false.
        if (present(access)) targets=access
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
        case ('select')
            q=p+1
            if (word(q)=='case') q=q+1
            if (word(q)=='('.and.finish(q)==last.and.(word(p)=='selectcase'.or.word(p+1)=='case')) then
                call add(q+1,last-1,'select_case')
            else
                call incomplete()
            end if
        case ('guard')
            if (word(p)=='case'.and.word(p+1)=='(') then
                call list(p+2,finish(p+1)-1,'case')
            else if (word(p)/='case'.or.word(p+1)/='default') then
                call incomplete()
            end if
        case ('associate')
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,'association')
            else
                call incomplete()
            end if
        case ('if','where')
            call condition(p+1)
        case ('arithmetic-if')
            call condition(p+1)
            call incomplete() ! Three branch targets are not expressions.
        case ('forall','forall-stmt')
            call concurrent_regions()
        case ('branch')
            q=p+1
            if (word(q)=='if'.or.word(q)=='where') q=q+1
            if (word(q)=='(') call condition(q)
        case ('do')
            q=p+1
            if (q<=last) then
                associate(label=>view%text(view%lo(q)+1:view%hi(q)))
                    if (all(label>='0'.and.label<='9')) q=q+1
                end associate
            end if
            if (word(q)==',') q=q+1
            if (q>last) return
            if (word(q+1)=='=') then
                if (targets) call add(q,q,'loop_variable')
                call list(q+2,last,'loop')
            else if (word(q)=='while') then
                call condition(q+1)
            else if (word(q)=='concurrent') then
                call concurrent_regions()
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
            case ('allocate','deallocate')
                if (word(p+1)=='('.and.finish(p+1)==last) then
                    q=p+2
                    if (word(p)=='allocate') then
                        q=separator(q,last-1,'::')
                        if (q==last) then
                            q=p+2
                        else if (q>0) then
                            call incomplete() ! type-spec selectors
                            q=q+1
                        end if
                    end if
                    if (q>0) call list(q,last-1,trim(word(p)))
                    if (q==0) call incomplete()
                else
                    call incomplete()
                end if
            case ('print')
                ! Only list-directed output has no format expression.
                if (word(p+1)/='*') then
                    call incomplete()
                else if (word(p+2)==',') then
                    call list(p+3,last,'output')
                else if (p+1/=last) then
                    call incomplete()
                end if
            case ('write','read')
                q=finish(p+1)
                if (q>0) then
                    call list(p+2,q-1,'io')
                else if (word(p)=='read'.and.word(p+1)=='*'.and.word(p+2)==',') then
                    q=p+2
                else
                    call incomplete()
                end if
                if (q>0.and.q<last) call list(q+1,last,merge('output','input ',word(p)=='write'))
            case ('continue','cycle','exit','else')
                return
            case ('return')
                if (p<last) call add(p+1,last,'return_code')
            case ('stop','errorstop','error')
                q=p+1
                if (word(p)=='error') then
                    if (word(q)/='stop') then
                        call incomplete()
                        return
                    end if
                    q=q+1
                end if
                call stop_regions(q)
            case ('goto','go')
                q=p+1
                if (word(p)=='go'.and.word(q)=='to') q=q+1
                if (word(q)=='(') then
                    q=finish(q)
                    if (q==0) then
                        call incomplete()
                    else
                        q=q+1
                        if (word(q)==',') q=q+1
                        call add(q,last,'goto_index')
                    end if
                else if (q/=last) then
                    call incomplete()
                else if (view%hash(q)/=0) then
                    call add(q,q,'assigned_label')
                end if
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
                    case ('typeof','classof')
                        call add(d%spec%first+2,d%spec%last-1,'type_source')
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
                        if (word(d%spec%first+1)=='(') call list(d%spec%first+2,d%spec%last-1,'kind')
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

        subroutine stop_regions(start)
            integer, intent(in) :: start
            integer :: comma
            comma=separator(start,last,',')
            if (comma>start) call add(start,comma-1,'stop_code')
            if (comma>last) return
            if (comma==0.or.word(comma+1)/='quiet'.or.word(comma+2)/='=') then
                call incomplete()
            else
                call add(comma+3,last,'quiet')
            end if
        end subroutine

        subroutine concurrent_regions()
            type(concurrent_header) :: h
            integer :: i
            call read_concurrent(view,s,item,h)
            if (.not.h%complete) then
                call incomplete()
                return
            end if
            if (h%kind_expr%first/=0) call add(h%kind_expr%first,h%kind_expr%last,'kind')
            do i=1,size(h%controls)
                associate(c=>h%controls(i))
                    call add(c%lower%first,c%lower%last,'loop_start')
                    call add(c%upper%first,c%upper%last,'loop_end')
                    if (c%step%first/=0) call add(c%step%first,c%step%last,'loop_step')
                end associate
            end do
            if (h%mask%first/=0) call add(h%mask%first,h%mask%last,'mask')
            if (item%action/=0) call assignment(item%action)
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
                    if (targets) then
                        call add(start,t-1,merge('pointer','lhs    ',word(t)=='=>'))
                    end if
                    if (targets.and.word(t)=='=>') then
                        call add(t+1,last,'target')
                    else
                        call add(t+1,last,'rhs')
                    end if
                    return
                case ('(','[')
                    r=finish(t)
                    if (r==0) exit
                    if (word(t)=='[') then
                        if (.not.targets) call list(t+1,r-1,'cosubscript')
                    else if (r>t+1.and..not.targets) then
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
                if (t>last) then
                    if (targets) call add(start,t-1,'callee')
                    return
                end if
                if (word(t)=='(') then
                    r=finish(t)
                    if (r==last) then
                        if (targets) call add(start,t-1,'callee')
                        if (r>t+1) call list(t+1,r-1,'argument')
                        return
                    end if
                    if (r==0) exit
                    if (.not.targets) call incomplete()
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
            if (word(t)=='@') t=t+1
            if (t>b) call incomplete()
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

        ! Only the last group of an allocate-object supplies its shape.
        ! Earlier groups select components, e.g. pool(i)%data(lo:n).
        subroutine allocation(a,b,role)
            integer, intent(in) :: a,b
            character(*), intent(in) :: role
            integer :: t,r
            if (word(a+1)=='=') then
                select case(word(a))
                case ('stat','errmsg','source','mold')
                    call add(a+2,b,trim(word(a)))
                case default
                    call incomplete()
                end select
                return
            end if
            t=a+1
            do while(t<=b)
                select case(word(t))
                case ('%')
                    t=t+2
                case ('(')
                    r=finish(t)
                    if (r==0.or.r>b) exit
                    if (r==b.and.role=='allocate') then
                        call add(a,t-1,role)
                        call list(t+1,b-1,'bound')
                        return
                    end if
                    t=r+1
                case default
                    exit
                end select
            end do
            if (t==b+1) then
                call add(a,b,role)
            else
                call incomplete()
            end if
        end subroutine

        recursive subroutine list(a,b,role)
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
                case ('allocate','deallocate')
                    call allocation(left,right,role)
                case ('case')
                    colon=separator(left,right,':')
                    if (colon>right) then
                        call add(left,right,'case_value')
                    else if (colon>0) then
                        if (colon>left) call add(left,colon-1,'case_lower')
                        if (colon<right) call add(colon+1,right,'case_upper')
                    else
                        call incomplete()
                    end if
                case ('io')
                    value=left
                    if (word(left+1)=='=') value=left+2
                    if (value==left.and.n<=2) then
                        if (word(value)/='*') call add(value,right,merge('unit  ','format',n==1))
                    else if (value>left) then
                        select case(word(left))
                        case ('err','end','eor','nml')
                            ! Statement labels and namelist group names.
                        case ('unit','fmt')
                            if (word(value)/='*') call add(value,right,trim(word(left)))
                        case ('iostat','iomsg','size','id','rec','pos','advance','asynchronous','blank', &
                              'decimal','delim','pad','round','sign')
                            call add(value,right,trim(word(left)))
                        case default
                            call incomplete()
                        end select
                    else
                        call incomplete()
                    end if
                case ('association')
                    if (right>=left+2.and.view%hash(left)/=0.and.word(left+1)=='=>') then
                        call add(left+2,right,role)
                        result%items(result%count)%associate_name=left
                    else
                        call incomplete()
                    end if
                case ('selector')
                    call selector(left,right)
                case ('cosubscript')
                    if (word(left+1)=='=') then
                        select case(word(left))
                        case ('stat','team','team_number','notify')
                            if (n==1) call incomplete()
                            call add(left+2,right,trim(word(left)))
                        case default
                            call incomplete()
                        end select
                    else
                        call add(left,right,role)
                    end if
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
                case ('output','input')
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
