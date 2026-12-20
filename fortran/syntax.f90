! Statement and scope metadata shared by tag and documentation consumers.
module syntax
    use declarations
    implicit none
    private
    public :: statement, classify, intrinsic_name, block_boundary
    public :: unit, collect_units
    public :: statement_head, classify_head

    ! Common to physical spacing edits and expanded statement analysis.
    ! A designator on the left of an assignment is never a keyword.
    type statement_head
        integer :: label=0, code=0
        character(keyword_length) :: keyword=''
        logical :: assignment=.false.
    end type

    ! Statement bounds are inclusive. Parent indexes this table, not the
    ! statement array. Keyword and name are token indices, zero if absent.
    type unit
        character(keyword_length) :: kind
        integer :: first, last, parent, keyword, name, closing
    end type

    type statement
        integer :: code=0, scope=0, name=0, closing=0
        character :: tag='E'
        character(16) :: kind='other'
        type(declaration) :: decl
    end type
contains
    ! Pair the scanner's sparse header/end events. A gap at file scope
    ! may be an unnamed main (R1401), including interface bodies and
    ! internal procedures. Require an actual END so include fragments
    ! and unfinished snippets do not acquire an invented program.
    subroutine collect_units(text,lo,hi,stmt,events,units)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:),events(:)
        type(unit), allocatable, intent(out) :: units(:)
        type(unit), allocatable :: work(:)
        integer :: e,t,s,n,parent,first,last,ns,name,checked,a
        character(keyword_length) :: kind

        ns=size(stmt)-1
        allocate(work(size(events)))
        parent=0
        checked=0
        n=0
        first=1
        s=1
        do e=1,size(events)
            t=events(e)
            if (t>0) then
                do while(stmt(s+1)<t)
                    s=s+1
                end do
            else
                s=-t
            end if
            if (parent==0) then
                ! Skip empty macro expansions and BLOCK DATA units. The
                ! scanner emits only their bare END, not their headers
                ! or explicit END BLOCK DATA statements.
                do while(first<s)
                    a=code(first)
                    if (a>stmt(first+1)) then
                        first=first+1
                    else if (block_data(a,stmt(first+1))) then
                        do while(first<s)
                            first=first+1
                            a=code(first)
                            if (a>stmt(first+1)) cycle
                            if (spelling(text,lo,hi,a)=='endblockdata') exit
                            if (spelling(text,lo,hi,a)=='end'.and.block_data(a+1,stmt(first+1))) exit
                        end do
                        first=first+1
                    else
                        exit
                    end if
                end do
                if ((first<s.or.(first==s.and.t<0)).and.e>checked) then
                    last=main_end(e)
                    if (last>0) then
                        n=n+1
                        work(n)=unit('program',first,last,0,0,0,last)
                        parent=n
                    end if
                end if
            end if
            if (t>0) then
                kind=spelling(text,lo,hi,t)
                name=merge(stmt(s+1),t+1,kind=='submodule')
                n=n+1
                work(n)=unit(kind,s,ns,parent,t,name,0)
                parent=n
            else
                if (parent>0) then
                    work(parent)%last=s
                    work(parent)%closing=s
                    parent=work(parent)%parent
                end if
                if (parent==0) first=s+1
            end if
        end do
        units=work(:n)
    contains
        integer function code(j) result(p)
            integer, intent(in) :: j
            p=stmt(j)+1
            if (p>stmt(j+1)) return
            if (text(lo(p)+1)>='0'.and.text(lo(p)+1)<='9') p=p+1
        end function

        logical function block_data(p,b)
            integer, intent(in) :: p,b
            block_data=.false.
            if (p>b) return
            if (spelling(text,lo,hi,p)=='blockdata'.and.b-p<=1) block_data=.true.
            if (p<b.and.b-p<=2) then
                if (spelling(text,lo,hi,p)=='block'.and.spelling(text,lo,hi,p+1)=='data') block_data=.true.
            end if
        end function

        integer function main_end(start) result(finish)
            integer, intent(in) :: start
            integer :: j,depth,p,b
            finish=0
            depth=0
            do j=start,size(events)
                checked=j
                if (events(j)>0) then
                    depth=depth+1
                else if (depth>0) then
                    depth=depth-1
                else
                    p=code(-events(j))
                    b=stmt(-events(j)+1)
                    select case(spelling(text,lo,hi,p))
                    case ('end')
                        if (p<b) then
                            if (p+1/=b.or.spelling(text,lo,hi,p+1)/='program') return
                        end if
                    case ('endprogram')
                        if (p/=b) return
                    case default
                        return
                    end select
                    finish=-events(j)
                    return
                end if
            end do
        end function
    end subroutine

    ! Called after skipping any statement label and construct name.
    integer function block_boundary(text,lo,hi,head,last) result(delta)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),last
        type(statement_head), intent(in) :: head
        integer :: p
        p=head%code
        delta=0
        select case(head%keyword)
        case ('block')
            if (p==last) delta=1
        case ('endblock')
            if (p==last) then
                delta=-1
            else if (last==p+1) then
                if (index('=(%',text(lo(last)+1))==0) delta=-1
            end if
        case ('end')
            if (p<last) then
                if (spelling(text,lo,hi,p+1)=='block') delta=-1
            end if
        end select
    end function

    logical function intrinsic_name(name)
        character(*), intent(in) :: name
        select case(name)
        include 'intrinsics.inc'
        case default
            intrinsic_name = .false.
        end select
    end function

    function classify_head(text,lo,hi,hash,first,last) result(head)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        type(statement_head) :: head
        integer :: p,i

        head%code=first
        if (first>last) return
        p=first
        if (all(text(lo(p)+1:hi(p))>='0'.and.text(lo(p)+1:hi(p))<='9')) then
            head%label=p
            p=p+1
        end if
        if (p+2<=last) then
            if (spelling(text,lo,hi,p+1)==':') p=p+2
        end if
        head%code=p
        if (p>last) return
        head%keyword=spelling(text,lo,hi,p)
        if (hash(p)==0) return
        i=p+1
        do while(i<last)
            select case(spelling(text,lo,hi,i))
            case ('=','=>')
                head%assignment=.true.
                head%keyword=''
                return
            case ('%')
                if (hash(i+1)==0) return
                i=i+2
            case ('(','[')
                i=group_end(text,lo,hi,i,last)+1
                if (i==1) return
            case default
                return
            end select
        end do
    end function

    subroutine classify(text,lo,hi,hash,stmt,units,items)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        type(unit), intent(in) :: units(:)
        type(statement), allocatable, intent(out) :: items(:)
        type(statement_head) :: head
        integer :: s,first,last,p,t,u,scope,depth,terminal(size(stmt)),label,extra
        character(keyword_length) :: word,next
        character :: parent
        logical :: opening

        ! Scopes without headers live after the physical statements. No
        ! token, statement number or source span is synthesized for them.
        extra=size(stmt)-1
        allocate(items(0:extra+count(units%keyword==0)))
        items(0)%tag = 'P'
        scope = 0
        depth = 0
        u = 1
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            opening=.false.
            if (u<=size(units)) then
                if (units(u)%first==s) then
                    if (units(u)%keyword==0) then
                        extra=extra+1
                        scope=extra
                        items(scope)%kind='program'
                        items(scope)%tag='P'
                        items(scope)%code=first
                        items(scope)%closing=units(u)%closing
                    else
                        opening=.true.
                    end if
                    u=u+1
                end if
            end if
            if (first>last) then
                items(s)%scope=scope
                items(s)%code=first
                items(s)%kind='empty'
                items(s)%tag=' '
                cycle
            end if
            head=classify_head(text,lo,hi,hash,first,last)
            p=head%code
            label=head%label
            items(s)%code = p
            items(s)%scope = scope
            parent = items(scope)%tag
            if (depth > 0) items(s)%tag = 'e'
            if (p > last) cycle
            word = head%keyword
            next = ''
            if (p < last) next = token(p+1)
            if (label /= 0) then
                do while (depth > 0)
                    if (terminal(depth) == 0) exit
                    if (token(terminal(depth)) /= token(label)) exit
                    items(s)%tag = 'C'
                    depth = depth-1
                end do
            end if
            ! Keywords are legal names, even with subscripts or components.
            if (head%assignment) then
                items(s)%kind = 'assignment'
                cycle
            end if
            if (opening) then
                call begin_scope(units(u-1)%kind,units(u-1)%name)
                items(s)%closing=units(u-1)%closing
                cycle
            end if
            if (items(scope)%closing==s .or. word == 'endtype' .or. word == 'endinterface' .or. &
                (word == 'end' .and. (next == 'type' .or. next == 'interface'))) then
                items(s)%kind = 'end'
                items(s)%tag = parent
                if (scope > 0) then
                    items(scope)%closing = s
                    scope = items(scope)%scope
                end if
                cycle
            end if
            if (word == 'interface' .or. (word == 'abstract' .and. next == 'interface')) then
                call begin_scope('interface',merge(p+1,0,word == 'interface' .and. p < last))
                cycle
            end if
            if (word == 'type' .and. next /= '(' .and. next /= 'is') then
                t = p+1
                do while (t <= last)
                    if (token(t) == '::') exit
                    t = t+1
                end do
                call begin_scope('type',merge(t+1,p+1,t < last))
                cycle
            end if
            select case(word)
            case ('integer','real','logical','complex','double','character','class','type','procedure')
                call parse_declaration(text,lo,hi,hash,p,last,items(s)%decl)
                if (allocated(items(s)%decl%entities)) then
                    items(s)%tag = 'D'
                    items(s)%kind = 'declaration'
                    cycle
                end if
                if (word /= 'procedure' .and. next /= 'is' .and. next /= 'default') then
                    items(s)%tag = 'X'
                    cycle
                end if
            end select
            select case(word)
            case ('use')
                items(s)%tag = 'U'
                items(s)%kind = 'use'
            case ('implicit')
                items(s)%tag = 'I'
                items(s)%kind = 'implicit'
            case ('import')
                items(s)%tag = 'i'
                items(s)%kind = 'import'
            case ('contains')
                items(s)%tag = merge('d',parent,parent == 'T')
                items(s)%kind = 'contains'
            case ('public','private','data','generic','final')
                items(s)%tag = 'd'
                items(s)%kind = word
            case ('module','procedure')
                items(s)%tag = 'X'
                if (parent == 'I') items(s)%tag = 'P'
                if (parent == 'T') items(s)%tag = 'd'
                items(s)%kind = 'procedure'
            case ('parameter')
                items(s)%tag = 'p'
                items(s)%kind = word
            case ('namelist')
                items(s)%tag = 'N'
                items(s)%kind = word
            case ('optional','external','dimension','save','intrinsic')
                items(s)%tag = 'X'
            case ('call','format')
                items(s)%kind = word
            case ('if','do','where','forall','select','associate','block','critical','change')
                if (word == 'if' .and. token(last) /= 'then') cycle
                if (word == 'block') then
                    if (block_boundary(text,lo,hi,head,last)/=1) cycle
                end if
                if (word == 'where' .or. word == 'forall') then
                    if (next /= '(') cycle
                    if (group_end(text,lo,hi,p+1,last) /= last) cycle
                end if
                depth = depth+1
                terminal(depth) = 0
                if (word == 'do' .and. p < last) then
                    if (digits(p+1)) terminal(depth) = p+1
                end if
                items(s)%kind = word
                items(s)%tag = 'C'
                if (word=='block') scope=s
            case ('end','endif','enddo','endwhere','endforall','endselect','endassociate','endblock','endcritical','endteam')
                if (block_boundary(text,lo,hi,head,last)==-1) then
                    if (items(scope)%kind=='block') then
                        items(scope)%closing=s
                        scope=items(scope)%scope
                    end if
                end if
                if (depth > 0) then
                    depth = depth-1
                    items(s)%tag = 'C'
                    items(s)%kind = 'end-construct'
                end if
            end select
        end do
    contains
        logical function digits(i)
            integer, intent(in) :: i
            digits = all(text(lo(i)+1:hi(i)) >= '0' .and. text(lo(i)+1:hi(i)) <= '9')
        end function

        function token(i) result(value)
            integer, intent(in) :: i
            character(keyword_length) :: value
            value = spelling(text,lo,hi,i)
        end function

        subroutine begin_scope(kind,name)
            character(*), intent(in) :: kind
            integer, intent(in) :: name
            items(s)%kind = kind
            items(s)%tag = achar(iachar(kind(:1))-32)
            if (name > 0 .and. name <= last) items(s)%name = name
            scope = s
        end subroutine

    end subroutine
end module
