! A continuation may fall inside a token, including a character literal.
! Rescan only affected statements: joining two fragments is insufficient
! for e.g. 1.0& followed by &e-3, whose second line has three lexemes.
module continuations
    use iso_fortran_env, only: int8
    use bulk_scanner, only: scan_file, assemble
    implicit none
    private
    public :: joined_tokens, reconstruct

    ! Spelling starts at its original byte offset even for joined tokens.
    ! hi ends the contiguous spelling; source_hi ends the physical range.
    type joined_tokens
        character, allocatable :: text(:)
        integer, allocatable :: lo(:),hi(:),source_hi(:),hash(:),stmt(:)
    end type
contains
    subroutine reconstruct(text,lo,hi,hash,stmt,capacity,joined)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:),capacity
        type(joined_tokens), intent(out) :: joined
        integer :: s,t,n,first,last,copied
        copied=0
        n=0
        do s=1,size(stmt)-1
            first=stmt(s)+1
            last=stmt(s+1)
            do t=first+1,last
                if (.not.tight(t)) cycle
                call rescan()
                exit
            end do
            if (allocated(joined%text)) joined%stmt(s+1)=n+last-copied
        end do
        if (allocated(joined%text)) call copy_through(stmt(size(stmt)))
    contains
        logical function tight(i)
            integer, intent(in) :: i
            tight=lo(i)-hi(i-1)>=3
            if (tight) tight=text(hi(i-1)+1)=='&'.and.text(lo(i))=='&'
        end function

        subroutine copy_through(stop)
            integer, intent(in) :: stop
            integer :: end
            end=n+stop-copied
            joined%lo(n+1:end)=lo(copied+1:stop)
            joined%hi(n+1:end)=hi(copied+1:stop)
            joined%source_hi(n+1:end)=hi(copied+1:stop)
            joined%hash(n+1:end)=hash(copied+1:stop)
            n=end
            copied=stop
        end subroutine

        subroutine rescan()
            character, allocatable :: line(:)
            integer(int8), allocatable :: kinds(:)
            integer, allocatable :: origin(:),ends(:),a(:),b(:),keys(:),bounds(:)
            integer :: m,i,j,k,p,counts(2)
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
            if (k<0) return
            allocate(a(k),b(k),keys(k),bounds(k+1))
            call assemble(line(:p),ends(:k),kinds(:k),a,b,bounds,keys,counts)
            if (counts(2)/=1) return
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
                allocate(joined%lo(capacity),joined%hi(capacity),joined%source_hi(capacity),joined%hash(capacity))
                allocate(joined%stmt(size(stmt)))
                joined%stmt(:s)=stmt(:s)
            end if
            call copy_through(first-1)
            do i=1,counts(1)
                n=n+1
                j=origin(a(i)+1)-1
                joined%lo(n)=j
                joined%hi(n)=j+b(i)-a(i)
                joined%source_hi(n)=origin(b(i))
                joined%hash(n)=keys(i)
                joined%text(j+1:joined%hi(n))=line(a(i)+1:b(i))
            end do
            copied=last
        end subroutine
    end subroutine
end module
