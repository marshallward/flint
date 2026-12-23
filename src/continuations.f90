! A continuation may fall inside a token, including a character literal.
! Rescan only affected statements: joining two fragments is insufficient
! for e.g. 1.0& followed by &e-3, whose second line has three lexemes.
module continuations
    use iso_c_binding, only: c_bool
    use iso_fortran_env, only: int8
    use bulk_scanner, only: scan_file, assemble
    implicit none
    private
    public :: joined_tokens, reconstruct

    ! Free-form spelling starts at its original byte offset. Fixed-form
    ! padding may shift later spellings, so retain both physical bounds.
    type joined_tokens
        character, allocatable :: text(:)
        integer, allocatable :: source_hi(:),source_lo(:)
    end type
contains
    ! Reuse the assembly workspace for the logical stream. The immutable
    ! physical stream (lexeme ends and kinds) never enters this procedure.
    subroutine reconstruct(text,lo,hi,hash,stmt,joined,ok,unmarked)
        character, intent(in) :: text(:)
        integer, intent(inout) :: lo(:),hi(:),hash(:),stmt(:)
        type(joined_tokens), intent(out) :: joined
        logical, intent(out) :: ok
        logical(c_bool), optional, intent(in) :: unmarked(:)
        integer :: s,t,n,first,last,copied
        ok=.true.
        copied=0
        n=0
        last=0
        do s=1,size(stmt)-1
            first=last+1
            last=stmt(s+1)
            do t=first+1,last
                if (.not.tight(t)) cycle
                call rescan()
                if (.not.ok) return
                exit
            end do
            if (allocated(joined%text)) stmt(s+1)=n+last-copied
        end do
        if (allocated(joined%text)) call copy_through(last)
    contains
        logical function tight(i)
            integer, intent(in) :: i
            tight=lo(i)-hi(i-1)>=3
            if (tight) tight=text(hi(i-1)+1)=='&'.and.text(lo(i))=='&'
            if (present(unmarked)) tight=tight.or.unmarked(lo(i)+1)
        end function

        subroutine copy_through(stop)
            integer, intent(in) :: stop
            integer :: i
            do i=copied+1,stop
                n=n+1
                joined%source_hi(n)=hi(i)
                if (n==i) cycle
                lo(n)=lo(i)
                hi(n)=hi(i)
                hash(n)=hash(i)
            end do
            copied=stop
        end subroutine

        subroutine rescan()
            character, allocatable :: line(:)
            integer(int8), allocatable :: kinds(:)
            integer, allocatable :: origin(:),ends(:),a(:),b(:),keys(:),bounds(:)
            integer :: m,i,j,k,p,counts(2),extra
            m=sum(hi(first:last)-lo(first:last))+last-first
            allocate(line(m),origin(m))
            p=0
            do i=first,last
                if (i>first) then
                    if (lo(i)>hi(i-1).and..not.tight(i)) then
                        p=p+1
                        line(p)=' '
                        origin(p)=hi(i-1)+1
                    end if
                end if
                do j=lo(i)+1,hi(i)
                    p=p+1
                    line(p)=text(j)
                    origin(p)=j
                end do
            end do
            allocate(ends(2*p+1),kinds(2*p+1))
            k=scan_file(line(:p),ends,.true.,kinds=kinds)
            ok=k>=0
            if (.not.ok) return
            allocate(a(k),b(k),keys(k),bounds(k+1))
            call assemble(line(:p),ends(:k),kinds(:k),a,b,bounds,keys,counts)
            ok=counts(2)==1
            if (.not.ok) return
            ! Adjacent tokens such as a comma and a name often straddle
            ! a continuation without actually changing token boundaries.
            if (counts(1)==last-first+1) then
                do i=1,counts(1)
                    if (origin(a(i)+1)-1/=lo(first+i-1).or.origin(b(i))/=hi(first+i-1)) exit
                end do
                if (i>counts(1)) return
            end if
            if (.not.allocated(joined%text)) then
                joined%text=text
                allocate(joined%source_hi(size(hi)))
            end if
            call copy_through(first-1)
            ! Usually joining consumes fragments. If rescanning instead
            ! splits a lexeme, protect the unread suffix before writing.
            extra=n+counts(1)-last
            if (extra>0) then
                ok=stmt(size(stmt))<=size(hi)-extra
                if (.not.ok) return
                do i=stmt(size(stmt)),last+1,-1
                    lo(i+extra)=lo(i)
                    hi(i+extra)=hi(i)
                    hash(i+extra)=hash(i)
                end do
                stmt(s+1:)=stmt(s+1:)+extra
                last=last+extra
            end if
            do i=1,counts(1)
                n=n+1
                j=origin(a(i)+1)-1
                lo(n)=j
                hi(n)=j+b(i)-a(i)
                joined%source_hi(n)=origin(b(i))
                hash(n)=keys(i)
                joined%text(j+1:hi(n))=line(a(i)+1:b(i))
            end do
            copied=last
        end subroutine
    end subroutine
end module
