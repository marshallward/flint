! Statement and scope metadata shared by tag and documentation consumers.
module syntax
    use iso_c_binding, only: c_bool
    use declarations
    implicit none
    private
    public :: statement, classify, intrinsic_name
    public :: unit, collect_units
    public :: statement_head, classify_head, action_kind, unit_cursor

    ! Common to physical spacing edits and expanded statement analysis.
    ! A designator on the left of an assignment is never a keyword.
    type statement_head
        integer :: label=0, code=0, scope_delta=0, first_group_end=0
        character(keyword_length) :: keyword='', second=''
        logical :: assignment=.false., arithmetic_if=.false.
    end type

    ! Statement bounds are inclusive. Parent indexes this table, not the
    ! statement array. Keyword and name are token indices, zero if absent.
    type unit
        character(keyword_length) :: kind
        integer :: first, last, parent, keyword, name, closing
    end type

    ! A headerless main may start on another scope's opening statement,
    ! or even on its own END. Keep its transitions separate from the head.
    type unit_cursor
        integer :: next=1, current=0, opening=0
        logical :: closing=.false.
    contains
        procedure :: advance
    end type

    type statement
        integer :: code=0, scope=0, name=0, closing=0
        ! Parent includes executable constructs; scope tracks name ownership.
        integer :: parent=0, action=0
        logical :: opens=.false.
        logical(c_bool) :: shared_terminal=.false.
        character :: tag='E'
        character(16) :: kind='other'
        ! Only declarations need the two span-array descriptors.
        type(declaration), allocatable :: decl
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

    subroutine advance(self,units,s)
        class(unit_cursor), intent(inout) :: self
        type(unit), intent(in) :: units(:)
        integer, intent(in) :: s
        self%opening=0
        self%closing=.false.
        if (self%next<=size(units)) then
            if (units(self%next)%first==s) then
                self%current=self%next
                self%opening=self%next
                self%next=self%next+1
            end if
        end if
        if (self%current>0) then
            if (units(self%current)%closing==s) then
                self%closing=.true.
                self%current=units(self%current)%parent
            end if
        end if
    end subroutine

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
        integer :: p,i,finish
        character(keyword_length) :: part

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
        if (p<last) head%second=spelling(text,lo,hi,p+1)
        part=head%second
        i=p+1
        do while(i<last)
            if (i>p+1) part=spelling(text,lo,hi,i)
            select case(part)
            case ('=','=>')
                head%assignment=.true.
                head%keyword=''
                return
            case ('%')
                if (hash(i+1)==0) return
                i=i+2
            case ('(','[')
                finish=group_end(text,lo,hi,i,last)
                if (finish==0) return
                if (i==p+1) head%first_group_end=finish
                i=finish+1
            case default
                exit
            end select
        end do
        select case(head%keyword)
        case ('if')
            ! A legacy three-way branch can itself be the action of a
            ! logical IF. Recognize its labels in both contexts.
            i=head%first_group_end
            if (i>0.and.i+5==last) then
                if (spelling(text,lo,hi,i+2)==','.and.spelling(text,lo,hi,i+4)==',') then
                    head%arithmetic_if=.true.
                    do finish=i+1,last,2
                        if (.not.all(text(lo(finish)+1:hi(finish))>='0'.and. &
                                     text(lo(finish)+1:hi(finish))<='9')) head%arithmetic_if=.false.
                    end do
                end if
            end if
        case ('type')
            if (head%second/='('.and.head%second/='is') head%scope_delta=1
        case ('interface')
            head%scope_delta=1
        case ('abstract')
            if (head%second=='interface') head%scope_delta=1
        case ('block')
            if (p==last) head%scope_delta=1
        case ('endtype','endinterface')
            head%scope_delta=-1
        case ('endblock')
            if (p==last.or.last==p+1) head%scope_delta=-1
        case ('end')
            if (head%second=='type'.or.head%second=='interface'.or.head%second=='block') head%scope_delta=-1
        end select
    end function

    ! The same action can occur on its own or following a logical IF.
    ! Dispatch only after classify_head has ruled out a designator on
    ! the left of = or =>. No expression or operand validation here.
    pure function action_kind(head) result(kind)
        type(statement_head), intent(in) :: head
        character(keyword_length) :: kind
        kind='other'
        if (head%assignment) then
            kind='assignment'
            return
        end if
        select case(head%keyword)
        case ('allocate','deallocate','nullify','call','continue','cycle','exit','return','stop', &
              'read','write','print','open','close','inquire','flush','wait','rewind','backspace', &
              'endfile','goto','lock','unlock','assign','pause')
            kind=head%keyword
        case ('go')
            if (head%second=='to') kind='goto'
        case ('end')
            if (head%second=='file') kind='endfile'
        case ('error')
            if (head%second=='stop') kind='error-stop'
        case ('errorstop')
            kind='error-stop'
        case ('fail')
            if (head%second=='image') kind='fail-image'
        case ('failimage')
            kind='fail-image'
        case ('form')
            if (head%second=='team') kind='form-team'
        case ('formteam')
            kind='form-team'
        case ('sync')
            select case(head%second)
            case ('all','images','memory','team')
                kind='sync-'//head%second
            end select
        case ('syncall','syncimages','syncmemory','syncteam')
            kind='sync-'//head%keyword(5:)
        case ('event')
            if (head%second=='post'.or.head%second=='wait') kind='event-'//head%second
        case ('eventpost','eventwait')
            kind='event-'//head%keyword(6:)
        case ('notify')
            if (head%second=='wait') kind='notify-wait'
        case ('notifywait')
            kind='notify-wait'
        case ('where','forall')
            if (head%first_group_end/=0) kind=trim(head%keyword)//'-stmt'
        case ('if')
            if (head%arithmetic_if) kind='arithmetic-if'
        end select
    end function

    subroutine classify(text,lo,hi,hash,stmt,units,items)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        type(unit), intent(in) :: units(:)
        type(statement), allocatable, intent(out) :: items(:)
        type(statement_head) :: head
        type(unit_cursor) :: cursor
        integer :: s,first,last,p,t,u,scope,container,label,extra,data_start
        character(keyword_length) :: word,next
        logical :: opening,terminal

        ! Scopes without headers live after the physical statements. No
        ! token, statement number or source span is synthesized for them.
        extra=size(stmt)-1
        allocate(items(0:extra+count(units%keyword==0)))
        items(0)%tag = 'P'
        scope = 0
        container=0
        data_start=0
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            call cursor%advance(units,s)
            u=cursor%opening
            opening=u>0
            if (opening) then
                if (units(u)%keyword==0) then
                    extra=extra+1
                    scope=extra
                    container=extra
                    items(scope)%kind='program'
                    items(scope)%tag='P'
                    items(scope)%code=first
                    items(scope)%closing=units(u)%closing
                    opening=.false.
                end if
            end if
            items(s)%parent=container
            items(s)%scope=scope
            if (first>last) then
                items(s)%code=first
                items(s)%kind='empty'
                items(s)%tag=' '
                cycle
            end if
            head=classify_head(text,lo,hi,hash,first,last)
            p=head%code
            label=head%label
            items(s)%code = p
            if (container/=scope.or.items(scope)%kind=='block') items(s)%tag = 'e'
            if (p > last) cycle
            word = head%keyword
            next = head%second
            if (label /= 0) then
                ! Several legacy DO loops may share one terminal statement.
                terminal=.false.
                do while (items(container)%kind=='do')
                    t=items(container)%code+1
                    if (t>stmt(container+1)) exit
                    if (label_key(t)/=label_key(label)) exit
                    items(container)%closing=s
                    if (terminal) items(s)%shared_terminal=.true.
                    items(s)%parent=container
                    items(s)%tag = 'C'
                    terminal=.true.
                    container=items(container)%parent
                end do
                if (terminal.and.(word=='enddo'.or.(word=='end'.and.next=='do'))) then
                    items(s)%kind='end-construct'
                    cycle
                end if
            end if
            ! Keywords are legal names, even with subscripts or components.
            if (head%assignment) then
                items(s)%kind = 'assignment'
                cycle
            end if
            ! BLOCK DATA is skipped by the program-unit index. Pair its
            ! statements here without manufacturing a main program or
            ! treating END BLOCK DATA as the end of a local BLOCK.
            if (scope==0) then
                if (word=='blockdata'.or.(word=='block'.and.next=='data')) then
                    items(s)%kind='block-data'
                    data_start=s
                    cycle
                end if
                if (data_start/=0) then
                    if (word=='endblockdata'.or.(word=='endblock'.and.next=='data').or. &
                        (word=='end'.and.(p==last.or.next=='blockdata'.or.next=='block'))) then
                        items(s)%kind='end-block-data'
                        items(data_start)%closing=s
                        data_start=0
                        cycle
                    end if
                end if
            end if
            ! SELECT CASE and SELECT TYPE allow the separating blank to
            ! be omitted. Keep the original token for offsets and names.
            if (word=='selectcase'.or.word=='selecttype'.or.word=='selectrank') word='select'
            if (word=='changeteam') then
                word='change'
                next='team'
            end if
            if (opening) then
                call begin_scope(units(u)%kind,units(u)%name)
                items(s)%closing=units(u)%closing
                cycle
            end if
            if (cursor%closing.or.head%scope_delta<0) then
                if (head%scope_delta<0) then
                    if (word=='end') then
                        if (items(scope)%kind/=next) cycle
                    else if (items(scope)%kind/=word(4:)) then
                        cycle
                    end if
                end if
                items(s)%kind = 'end'
                if (items(scope)%kind=='block') items(s)%kind='end-construct'
                items(s)%tag = items(scope)%tag
                items(s)%parent=scope
                if (scope > 0) then
                    items(scope)%closing = s
                    container=items(scope)%parent
                    scope = items(scope)%scope
                end if
                cycle
            end if
            if (head%scope_delta>0.and.word=='block') then
                call begin_scope('block',0)
                items(s)%tag='C'
                cycle
            else if (head%scope_delta>0.and.word/='type') then
                call begin_scope('interface',merge(p+1,0,word == 'interface' .and. p < last))
                cycle
            else if (head%scope_delta>0) then
                t = p+1
                do while (t <= last)
                    if (token(t) == '::') exit
                    t = t+1
                end do
                call begin_scope('type',merge(t+1,p+1,t < last))
                cycle
            end if
            select case(word)
            case ('integer','real','logical','complex','double','doubleprecision','doublecomplex','byte', &
                  'character','class','type','typeof','classof','procedure')
                allocate(items(s)%decl)
                call parse_declaration(text,lo,hi,hash,p,last,items(s)%decl)
                if (allocated(items(s)%decl%entities)) then
                    items(s)%tag = 'D'
                    items(s)%kind = 'declaration'
                    cycle
                end if
                deallocate(items(s)%decl)
                if (word /= 'procedure' .and. next /= 'is' .and. next /= 'default') then
                    items(s)%tag = 'X'
                    if (word=='integer'.and.items(scope)%kind=='type') then
                        t=max(p,head%first_group_end)+1
                        if (t<last) then
                            if (token(t)==','.and.(token(t+1)=='kind'.or.token(t+1)=='len')) items(s)%kind='type-parameter'
                        end if
                    end if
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
                items(s)%tag = merge('d',items(scope)%tag,items(scope)%kind=='type')
                items(s)%kind = 'contains'
            case ('public','private','data','generic','final')
                items(s)%tag = 'd'
                items(s)%kind = word
            case ('module','procedure')
                items(s)%tag = 'X'
                if (items(scope)%kind=='interface') items(s)%tag = 'P'
                if (items(scope)%kind=='type') items(s)%tag = 'd'
                items(s)%kind = 'procedure'
            case ('parameter')
                items(s)%tag = 'p'
                items(s)%kind = word
            case ('namelist')
                items(s)%tag = 'N'
                items(s)%kind = word
            case ('optional','external','dimension','save','intrinsic','allocatable','asynchronous', &
                  'bind','codimension','common','contiguous','equivalence','intent','pointer', &
                  'protected','target','value','volatile','enumerator','sequence')
                items(s)%tag = 'X'
                items(s)%kind = word
            case ('format','entry','include')
                items(s)%kind = word
            case ('if','do','where','forall','select','associate','critical','change','enum','enumeration','enumerationtype')
                if (word=='enumeration'.and.next/='type') cycle
                if (word=='enumerationtype') word='enumeration'
                if (word=='if'.or.word=='where'.or.word=='forall') then
                    if (next/='(') cycle
                    t=head%first_group_end
                    if (t==0) cycle
                    if (word=='if'.and.t==last) cycle
                    if (t<last) then
                        if (head%arithmetic_if) then
                            items(s)%kind='arithmetic-if'
                            cycle
                        end if
                        if (word/='if'.or.t+1/=last.or.token(last)/='then') then
                            items(s)%kind=trim(word)//'-stmt'
                            items(s)%action=t+1
                            cycle
                        end if
                    end if
                end if
                if (word=='change'.and.next/='team') cycle
                items(s)%kind=word
                items(s)%tag='C'
                items(s)%opens=.true.
                container=s
            case ('else','elseif','elsewhere')
                if (items(container)%kind=='if'.or.items(container)%kind=='where') items(s)%kind='branch'
            case ('case','type','class','rank')
                if (items(container)%kind=='select') items(s)%kind='guard'
            case ('end','endif','enddo','endwhere','endforall','endselect','endassociate','endcritical','endteam', &
                  'endenum','endenumeration')
                if (word=='end'.and.next=='file') then
                    items(s)%kind=action_kind(head)
                    cycle
                end if
                if (word/='end') next=word(4:)
                if (next=='team') next='change'
                if (next=='enumerationtype') next='enumeration'
                if (container/=scope.and.items(container)%kind==next) then
                    items(container)%closing=s
                    container=items(container)%parent
                    items(s)%tag = 'C'
                    items(s)%kind = 'end-construct'
                end if
            case default
                items(s)%kind=action_kind(head)
            end select
        end do
    contains
        function token(i) result(value)
            integer, intent(in) :: i
            character(keyword_length) :: value
            value = spelling(text,lo,hi,i)
        end function

        function label_key(i) result(key)
            integer, intent(in) :: i
            character(keyword_length) :: key
            ! A statement label is a number: DO 010 and 10 CONTINUE match.
            key=token(i)
            key=key(max(1,verify(key,'0')):)
        end function

        subroutine begin_scope(kind,name)
            character(*), intent(in) :: kind
            integer, intent(in) :: name
            items(s)%kind = kind
            items(s)%tag = achar(iachar(kind(:1))-32)
            items(s)%opens=.true.
            if (name > 0 .and. name <= last) items(s)%name = name
            scope = s
            container=s
        end subroutine

    end subroutine
end module
