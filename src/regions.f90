! Top-level expression slots in a classified statement. All indices refer
! to the same semantic view as the statement, never to physical lexemes.
module expression_regions
    use declarations, only: span, spelling, keyword_length, group_end
    use syntax, only: statement, statement_head, classify_head, action_kind
    use expansion, only: semantic_source
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use coarray_syntax, only: coshape_spec, read_coshape
    implicit none
    private
    public :: region_list, expression_region, collect_regions

    type expression_region
        type(span) :: tokens
        character(16) :: role
        integer :: associate_name=0
        integer :: implied_index=0, data_set=0
    end type
    type, public :: implied_do_spec
        type(span) :: tokens,integer_spec,objects
        integer :: variable=0,parent=0
    end type
    type region_list
        type(expression_region), allocatable :: items(:)
        type(coshape_spec), allocatable :: coshapes(:)
        integer :: ncoshapes=0
        type(implied_do_spec), allocatable :: loops(:)
        integer :: nloops=0
        integer :: image_control=0, all_images=0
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
        integer :: first,last,p,q,index_token,depth,set_number
        character(16) :: kind
        type(statement_head) :: action

        targets=.false.
        index_token=0
        depth=0
        set_number=0
        if (present(access)) targets=access
        first=view%stmt(s)+1
        last=view%stmt(s+1)
        p=item%code
        result%count=0
        result%ncoshapes=0
        result%nloops=0
        result%image_control=0
        result%all_images=0
        result%coverage='complete'
        if (first>last) return
        if (p<first.or.p>last) then
            result%coverage='unsupported'
            return
        end if
        select case(item%kind)
        case ('declaration')
            call declaration_regions()
        case ('data')
            call data_sets()
        case ('common')
            call common_blocks()
        case ('equivalence')
            call list(p+1,last,'equivalence')
        case ('implicit')
            if (word(p+1)/='none') call list(p+1,last,'implicit')
        case ('dimension','allocatable','target','pointer')
            q=p+1
            if (word(q)=='::') q=q+1
            call list(q,last,'attribute')
        case ('enumerator','type-parameter')
            q=separator(p+1,last,'::')
            if (item%kind=='type-parameter'.and.word(p+1)=='(') call prefix(p,finish(p+1))
            if (q==0.or.q>last) q=p
            call list(q+1,last,'definition')
        case ('bind')
            call binding(p)
        case ('codimension')
            q=p+1
            if (word(q)=='::') q=q+1
            call list(q,last,'codimension')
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
            if (word(p)=='select') q=q+1
            if (word(q)=='('.and.finish(q)==last.and.(word(p)=='selectcase'.or.word(p+1)=='case')) then
                call add(q+1,last-1,'select_case')
            else if (word(q)=='('.and.finish(q)==last) then
                if (word(q+2)=='=>') then
                    call list(q+1,last-1,'association')
                else
                    call add(q+1,last-1,'select_source')
                end if
            else
                call incomplete()
            end if
        case ('guard')
            if (word(p)=='case'.and.word(p+1)=='(') then
                call list(p+2,finish(p+1)-1,'case')
            else if (word(p)=='rank'.and.word(p+1)=='(') then
                if (word(p+2)/='*') call add(p+2,finish(p+1)-1,'rank')
            else if ((word(p)=='type'.or.word(p)=='class').and.word(p+1)=='is') then
                q=finish(p+2)
                if (q==0) call incomplete()
                if (q>p+3) call prefix(p+3,q-1)
            else if (word(p+1)/='default') then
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
            call labels(finish(p+1)+1,last,3)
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
        case ('subroutine','function','entry')
            q=item%name
            if (q==0) q=p+1
            if (item%kind=='function') call prefix(p,q-1)
            q=separator(q+1,last,'bind')
            if (q>0.and.q<=last) call binding(q)
            if (q==0) call incomplete()
        case ('change','critical')
            call control(item%kind)
        case ('end-construct')
            if (word(p)=='endteam'.or.(word(p)=='end'.and.word(p+1)=='team')) call control('end-team')
            if (word(p)=='endcritical'.or.(word(p)=='end'.and.word(p+1)=='critical')) result%image_control=p
        case ('use','import','contains','empty','end','block','program','module', &
              'public','private','interface','format','namelist','external','optional','intent','save', &
              'intrinsic','contiguous','asynchronous','protected','volatile','value','sequence','final', &
              'generic','submodule','block-data','end-block-data','type','procedure','enum','enumeration')
            return
        case default
            kind=item%kind
            if (item%action>0) then
                call condition(p+1)
                p=item%action
                action=classify_head(view%text,view%lo,view%hi,view%hash,p,last)
                if (action%assignment) then
                    call assignment(p)
                    return
                end if
                kind=action_kind(action)
            end if
            select case(kind)
            case ('sync-all','sync-memory','sync-images','sync-team','form-team','lock','unlock', &
                  'event-post','event-wait','notify-wait')
                call control(kind)
                if (result%count==0.and.result%coverage=='partial') result%coverage='unsupported'
                return
            case ('fail-image')
                return
            case ('stop')
                result%image_control=p
            end select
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
                            call prefix(p+2,q-1)
                            q=q+1
                        end if
                    end if
                    if (q>0) call list(q,last-1,trim(word(p)))
                    if (q==0) call incomplete()
                else
                    call incomplete()
                end if
            case ('print')
                call formatted('output')
            case ('write','read')
                q=finish(p+1)
                if (q>0) then
                    call list(p+2,q-1,'io')
                else if (word(p)=='read') then
                    call formatted('input')
                else
                    call incomplete()
                end if
                if (q>0.and.q<last) call list(q+1,last,merge('output','input ',word(p)=='write'))
            case ('open','close','inquire','flush','wait','rewind','backspace','endfile','end')
                if (word(p)=='end'.and.kind/='endfile') then
                    call incomplete()
                    return
                end if
                q=p+1
                if (word(p)=='end'.and.word(q)=='file') q=q+1
                if (word(q)=='(') then
                    q=finish(q)
                    if (q==0) then
                        call incomplete()
                    else
                        call list(p+2+merge(1,0,word(p)=='end'),q-1,'io')
                        if (q<last) then
                            if (kind/='inquire'.or.word(p+2)/='iolength') call incomplete()
                            call list(q+1,last,'output')
                        end if
                    end if
                else if (kind=='open'.or.kind=='close'.or.kind=='inquire'.or.kind=='wait') then
                    call incomplete()
                else
                    call add(q,last,'unit')
                end if
            case ('nullify')
                if (finish(p+1)/=last) call incomplete()
                if (finish(p+1)==last) call list(p+2,last-1,'nullify')
            case ('continue','cycle','exit','else')
                return
            case ('pause')
                if (p<last) call add(p+1,last,'pause_code')
            case ('assign')
                if (last/=p+3.or.word(p+2)/='to') then
                    call incomplete()
                else
                    call labels(p+1,p+1,1)
                    call add(last,last,'label_variable')
                end if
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
                    call labels(q+1,finish(q)-1,0)
                    q=finish(q)
                    if (q==0) then
                        call incomplete()
                    else
                        q=q+1
                        if (word(q)==',') q=q+1
                        call add(q,last,'goto_index')
                    end if
                else if (q>last) then
                    call incomplete()
                else if (view%hash(q)/=0) then
                    call add(q,q,'assigned_label')
                    if (q<last) then
                        q=q+1
                        if (word(q)==',') q=q+1
                        if (finish(q)/=last) call incomplete()
                        call labels(q+1,last-1,0)
                    end if
                else
                    call labels(q,last,1)
                end if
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

        subroutine labels(a,b,expected)
            integer, intent(in) :: a,b,expected
            integer :: i
            if (a<first.or.b>last.or.b<a.or.mod(b-a,2)/=0) then
                call incomplete()
                return
            end if
            if (expected>0.and.b-a/=2*(expected-1)) call incomplete()
            do i=a,b,2
                if (i>a.and.word(i-1)/=',') call incomplete()
                associate(d=>view%text(view%lo(i)+1:view%hi(i)))
                    if (size(d)>5.or.any(d<'0'.or.d>'9').or.all(d=='0')) call incomplete()
                end associate
            end do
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
            result%items(result%count)=expression_region(span(a,b),role,implied_index=index_token,data_set=set_number)
        end subroutine

        subroutine binding(a)
            integer, intent(in) :: a
            integer :: b
            b=finish(a+1)
            if (b==0.or.word(a+2)/='c') then
                call incomplete()
            else if (b>a+3) then
                if (word(a+3)/=','.or.word(a+4)/='name'.or.word(a+5)/='=') call incomplete()
                call add(a+6,b-1,'bind_name')
            end if
        end subroutine

        subroutine prefix(a,b)
            integer, intent(in) :: a,b
            integer :: i,r
            i=a
            do while(i<b)
                if (word(i+1)=='(') then
                    r=finish(i+1)
                    if (r==0.or.r>b) then
                        call incomplete()
                        return
                    end if
                    select case(word(i))
                    case ('character')
                        call list(i+2,r-1,'character')
                    case ('type','class','procedure')
                        if (word(i+3)=='('.and.finish(i+3)==r-1) call list(i+4,r-2,'type_parameter')
                    case ('classof','typeof')
                        call add(i+2,r-1,'type_source')
                    case ('integer','real','complex','logical')
                        call list(i+2,r-1,'kind')
                    case default
                        call list(i+2,r-1,'type_parameter')
                    end select
                    i=r
                end if
                i=i+1
            end do
        end subroutine

        subroutine length_spec(a,b)
            integer, intent(in) :: a,b
            if (word(a)=='('.and.finish(a)==b) then
                if (word(a+1)/='*') call add(a+1,b-1,'length')
            else
                call add(a,b,'length')
            end if
        end subroutine

        subroutine declaration_regions()
            integer :: i,a,b,r
            associate(d=>item%decl)
                if (d%spec%last>d%spec%first) then
                    select case(word(d%spec%first))
                    case ('typeof','classof')
                        call add(d%spec%first+2,d%spec%last-1,'type_source')
                    case ('type','class','procedure')
                        if (d%spec%last>d%spec%first+3) call prefix(d%spec%first,d%spec%last)
                    case ('double')
                        if (d%spec%last>d%spec%first+1) call incomplete()
                    case ('character')
                        if (word(d%spec%first+1)=='(') then
                            call list(d%spec%first+2,d%spec%last-1,'character')
                        else
                            call length_spec(d%spec%first+2,d%spec%last)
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
                    case ('codimension')
                        call cobounds(a+1,d%attributes(i)%last)
                    case ('rank')
                        call add(a+2,d%attributes(i)%last-1,'rank')
                    case ('bind')
                        call binding(a)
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
                        if (a<=b.and.word(a)=='[') then
                            r=finish(a)
                            call cobounds(a,r)
                            a=r+1
                        end if
                        if (a<=b) then
                            if (word(a)/='*') call incomplete()
                            if (word(a)=='*') call length_spec(a+1,b)
                        end if
                        if (e%initialization%first>0) then
                            call add(e%initialization%first+1,e%initialization%last,'initializer')
                        end if
                    end associate
                end do
            end associate
        end subroutine

        ! J3/24-007 11.1.5-6 and 11.7. Positional operands precede
        ! associations and keyword specifiers, even in a logical IF.
        subroutine control(name)
            character(*), intent(in) :: name
            character(16) :: role,key
            integer :: t,r,left,right,required,n,flags,bit,arrow
            logical :: named_end
            if (name/='notify-wait') result%image_control=p
            t=p+1
            select case(word(p))
            case ('sync','event','notify','change','form','end')
                t=t+1
            end select
            named_end=name=='end-team'
            required=1
            select case(name)
            case ('sync-all','sync-memory','critical','end-team')
                required=0
                if (t>last) return
                if (named_end.and.t==last) then
                    if (view%hash(t)/=0) return
                end if
            case ('form-team')
                required=2
            end select
            r=finish(t)
            if (word(t)/='('.or.r==0) then
                call incomplete()
                return
            end if
            if (r/=last) then
                if (.not.named_end.or.r/=last-1.or.view%hash(last)==0) call incomplete()
            end if
            n=0
            flags=0
            left=t+1
            do while(left<r)
                right=separator(left,r-1,',')-1
                if (right<left) then
                    call incomplete()
                    return
                end if
                n=n+1
                if (n<=required) then
                    if (word(left+1)=='='.or.word(left+1)=='=>') then
                        call incomplete()
                        return
                    end if
                    select case(name)
                    case ('sync-images')
                        role='image_set'
                    case ('change','sync-team')
                        role='team'
                    case ('form-team')
                        role=merge('team_number  ','team_variable',n==1)
                    case ('lock','unlock')
                        role='lock_variable'
                    case ('event-post','event-wait')
                        role='event_variable'
                    case ('notify-wait')
                        role='notify_variable'
                    end select
                    if (word(left)=='*') then
                        if (name/='sync-images'.or.right/=left) then
                            call incomplete()
                            return
                        end if
                        result%all_images=left
                    else
                        call add(left,right,role)
                    end if
                else if (name=='change'.and.word(left+1)=='['.and.flags==0) then
                    arrow=finish(left+1)+1
                    if (view%hash(left)==0.or.arrow>=right.or.word(arrow)/='=>') then
                        call incomplete()
                        return
                    end if
                    call cobounds(left+1,arrow-1)
                    call add(arrow+1,right,'team_association')
                    result%items(result%count)%associate_name=left
                else
                    key=word(left)
                    bit=0
                    select case(key)
                    case ('stat')
                        bit=1
                    case ('errmsg')
                        bit=2
                    case ('acquired_lock')
                        if (name=='lock') bit=4
                    case ('until_count')
                        if (name=='event-wait'.or.name=='notify-wait') bit=4
                    case ('new_index')
                        if (name=='form-team') bit=4
                    end select
                    if (bit==0.or.iand(flags,bit)/=0.or.word(left+1)/='='.or.left+2>right) then
                        call incomplete()
                        return
                    end if
                    flags=ior(flags,bit)
                    call add(left+2,right,trim(key))
                end if
                left=right+2
                if (left==r) call incomplete()
            end do
            if (n<required) call incomplete()
        end subroutine

        subroutine cobounds(a,b,allocating)
            integer, intent(in) :: a,b
            logical, optional, intent(in) :: allocating
            type(coshape_spec), allocatable :: more(:)
            integer :: i,n
            if (.not.allocated(result%coshapes)) allocate(result%coshapes(2))
            n=result%ncoshapes
            if (n==size(result%coshapes)) then
                allocate(more(2*n))
                more(:n)=result%coshapes
                call move_alloc(more,result%coshapes)
            end if
            result%ncoshapes=n+1
            associate(c=>result%coshapes(n+1))
                call read_coshape(view,span(a,b),c,allocating)
                if (.not.c%complete) then
                    call incomplete()
                    return
                end if
                if (present(allocating)) then
                    if (allocating) result%image_control=p
                end if
                do i=1,c%corank
                    associate(l=>c%bounds(i)%lower,u=>c%bounds(i)%upper)
                        if (l%first/=0) call add(l%first,l%last,'lower_cobound')
                        if (u%first/=0) call add(u%first,u%last,'upper_cobound')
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
                    if (.not.targets) call list(t+1,r-1,'selector')
                    t=r+1
                end if
                if (word(t)=='[') then
                    r=finish(t)
                    if (r==0) exit
                    if (.not.targets) call list(t+1,r-1,'cosubscript')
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
                    if ((r==b.or.word(r+1)=='[').and.role=='allocate') then
                        call add(a,t-1,role)
                        call list(t+1,r-1,'bound')
                        if (r<b) call cobounds(r+1,b,.true.)
                        return
                    end if
                    t=r+1
                case ('[')
                    if (role/='allocate') exit
                    call add(a,t-1,role)
                    call cobounds(t,b,.true.)
                    return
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

        subroutine formatted(role)
            character(*), intent(in) :: role
            integer :: comma
            comma=separator(p+1,last,',')
            if (word(p+1)/='*') call add(p+1,comma-1,'format')
            if (comma>0.and.comma<=last) call list(comma+1,last,role)
        end subroutine

        subroutine common_blocks()
            integer :: t,r
            t=p+1
            do
                if (word(t)=='//') then
                    t=t+1
                else if (word(t)=='/') then
                    t=t+1
                    if (word(t)/='/') t=t+1
                    if (word(t)/='/') then
                        call incomplete()
                        return
                    end if
                    t=t+1
                end if
                if (t>last) exit
                if (view%hash(t)==0) exit
                t=t+1
                if (word(t)=='(') then
                    r=finish(t)
                    if (r==0) exit
                    call list(t+1,r-1,'bound')
                    t=r+1
                end if
                if (t>last) return
                if (word(t)/=','.and.word(t)/='/'.and.word(t)/='//') exit
                if (word(t)==',') t=t+1
            end do
            call incomplete()
        end subroutine

        subroutine data_sets()
            integer :: a,opening,closing
            a=p+1
            do
                opening=separator(a,last,'/')
                if (opening<=a.or.opening>=last) then
                    call incomplete()
                    return
                end if
                closing=separator(opening+1,last,'/')
                if (closing<=opening+1.or.closing>last) then
                    call incomplete()
                    return
                end if
                set_number=set_number+1
                call list(a,opening-1,'data_object')
                call list(opening+1,closing-1,'data_value')
                if (closing==last) return
                a=closing+1
                if (word(a)==',') a=a+1
            end do
        end subroutine

        ! The control follows the objects. Find its equals at this level
        ! only: a keyword actual or a nested implied DO has its own group.
        recursive subroutine object(a,b,role)
            integer, intent(in) :: a,b
            character(*), intent(in) :: role
            integer :: eq,comma,next,outer,id
            type(implied_do_spec), allocatable :: more(:)
            if (word(a)=='('.and.finish(a)==b) then
                eq=separator(a+1,b-1,'=')
                if (eq<b) then
                    if (depth>=64.or.eq<a+4.or.eq>=b-1) then
                        call incomplete()
                        return
                    end if
                    comma=a
                    do
                        next=separator(comma+1,eq-1,',')
                        if (next==0.or.next>=eq) exit
                        comma=next
                    end do
                    if (comma<=a+1.or.view%hash(eq-1)==0) then
                        call incomplete()
                        return
                    end if
                    if (comma/=eq-2) then
                        if (role/='data_object'.or.word(comma+1)/='integer'.or.word(eq-2)/='::') then
                            call incomplete()
                            return
                        end if
                        if (comma+4/=eq.and.finish(comma+2)/=eq-3) call incomplete()
                    end if
                    if (.not.allocated(result%loops)) allocate(result%loops(4))
                    if (result%nloops==size(result%loops)) then
                        allocate(more(2*result%nloops))
                        more(:result%nloops)=result%loops
                        call move_alloc(more,result%loops)
                    end if
                    id=result%nloops+1
                    result%nloops=id
                    result%loops(id)=implied_do_spec(tokens=span(a,b),objects=span(a+1,comma-1),variable=eq-1,parent=index_token)
                    if (comma/=eq-2) result%loops(id)%integer_spec=span(comma+1,eq-3)
                    outer=index_token
                    index_token=eq-1
                    depth=depth+1
                    call list(a+1,comma-1,role)
                    if (comma/=eq-2) call prefix(comma+1,eq-3)
                    call add(eq-1,eq-1,'loop_variable')
                    call list(eq+1,b-1,'loop')
                    depth=depth-1
                    index_token=outer
                    return
                end if
            end if
            call add(a,b,role)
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
                case ('implicit')
                    ! The last group contains letters, even in INTEGER
                    ! (kind=4) (i-n). Only the earlier group is a selector.
                    value=left+1
                    if (word(left)=='double') value=value+1
                    if (word(value)=='*') value=value+2
                    colon=finish(value)
                    if (colon>0.and.colon<right) then
                        call prefix(left,colon)
                        value=colon+1
                    end if
                    if (word(value)/='('.or.finish(value)/=right) call incomplete()
                case ('equivalence')
                    if (word(left)=='('.and.finish(left)==right) then
                        call list(left+1,right-1,'storage_object')
                    else
                        call incomplete()
                    end if
                case ('storage_object')
                    if (view%hash(left)==0) call incomplete()
                    value=left+1
                    do while(value<=right)
                        colon=finish(value)
                        if (word(value)/='('.or.colon<=value.or.colon>right) then
                            call incomplete()
                            exit
                        end if
                        call list(value+1,colon-1,'selector')
                        value=colon+1
                    end do
                case ('attribute')
                    if (view%hash(left)==0) call incomplete()
                    value=left+1
                    if (word(value)=='(') then
                        colon=finish(value)
                        if (colon==0.or.colon>right) then
                            call incomplete()
                            return
                        end if
                        call list(value+1,colon-1,'bound')
                        value=colon+1
                    else if (item%kind=='dimension') then
                        call incomplete()
                    end if
                    if (value<=right) then
                        if (word(value)=='[') then
                            call cobounds(value,right)
                        else
                            call incomplete()
                        end if
                    end if
                case ('definition')
                    if (word(left+1)=='=') then
                        call add(left+2,right,'initializer')
                    else if (left/=right) then
                        call incomplete()
                    end if
                case ('data_value')
                    value=separator(left,right,'*')
                    if (value>0.and.value<=right) then
                        call add(left,value-1,'data_repeat')
                        call add(value+1,right,role)
                    else
                        call add(left,right,role)
                    end if
                case ('nullify')
                    call add(left,right,role)
                case ('allocate','deallocate')
                    call allocation(left,right,role)
                case ('codimension')
                    if (view%hash(left)==0.or.word(left+1)/='[') then
                        call incomplete()
                    else
                        call cobounds(left+1,right)
                    end if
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
                        case ('id')
                            if (kind=='wait'.or.kind=='inquire') then
                                call add(value,right,'wait_id')
                            else
                                call add(value,right,'id')
                            end if
                        case ('iostat','iomsg','newunit','iolength','file')
                            call add(value,right,trim(word(left)))
                        case ('size','rec','pos','advance','asynchronous','blank','decimal','delim','pad','round', &
                              'sign','access','action','encoding','form','position','recl','status','convert', &
                              'direct','exist','formatted','name','named','nextrec','number','opened','pending', &
                              'read','readwrite','sequential','stream','unformatted','write','leading_zero')
                            if (kind=='inquire') then
                                call add(value,right,'inquiry_result')
                            else
                                call add(value,right,trim(word(left)))
                            end if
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
                case ('kind','character','type_parameter')
                    value=left
                    if (left<right.and.word(left+1)=='=') value=left+2
                    if (role=='type_parameter') then
                        if (word(value)=='character'.and.word(value+1)=='('.and.word(right-1)==':') then
                            ! Nonstandard container type arguments in LFortran.
                            call incomplete()
                        else if (word(value)/='*'.and.word(value)/=':') then
                            call add(value,right,role)
                        end if
                    else if (role=='kind'.or.word(left)=='kind'.and.value>left) then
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
                    else if (role=='argument'.and.word(left)=='*') then
                        call labels(left+1,right,1)
                    else if (role=='parameter') then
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
                case ('output','input','data_object')
                    call object(left,right,role)
                end select
                if (right==b) exit
                left=right+2
            end do
            if (role=='loop'.and.n<2) call incomplete()
        end subroutine
    end subroutine
end module
