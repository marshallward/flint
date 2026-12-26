! Pair sparse scanner events and track headerless main programs.
module program_units
    use declarations, only: spelling
    use statement_heads, only: keyword_kind
    use flint_statements, only: stmt_program, stmt_submodule
    implicit none
    private
    public :: unit, unit_cursor, collect_units

    ! Statement bounds are inclusive. Parent indexes this table, not the
    ! statement array. Keyword and name are token indices, zero if absent.
    type unit
        integer :: kind, first, last, parent, keyword, name, closing
    end type

    ! A headerless main may start on another scope's opening statement,
    ! or even on its own END. Keep its transitions separate from the head.
    type unit_cursor
        integer :: next=1, current=0, opening=0
        logical :: closing=.false.
    contains
        procedure :: advance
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
        integer :: kind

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
                        work(n)=unit(stmt_program,first,last,0,0,0,last)
                        parent=n
                    end if
                end if
            end if
            if (t>0) then
                kind=keyword_kind(spelling(text,lo,hi,t))
                name=merge(stmt(s+1),t+1,kind==stmt_submodule)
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
end module program_units
