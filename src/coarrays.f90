! Structural inquiries over semantic tokens. Bounds stay symbolic.
module coarray_syntax
    use declarations, only: span, declaration, spelling, group_end
    use expansion, only: semantic_source
    implicit none
    private
    public :: coshape_spec, cobound, read_coshape, declaration_coshape

    type cobound
        type(span) :: lower,upper
        integer :: colon=0,star=0
    end type
    type coshape_spec
        type(span) :: tokens
        integer :: corank=0
        logical :: complete=.false.,deferred=.false.
        type(cobound), allocatable :: bounds(:)
    end type
contains
    ! The inline specification follows any array shape. A shared
    ! CODIMENSION attribute applies only when there is no inline one.
    function declaration_coshape(v,d,k) result(tokens)
        type(semantic_source), intent(in) :: v
        type(declaration), intent(in) :: d
        integer, intent(in) :: k
        type(span) :: tokens
        integer :: i,a,b
        a=d%entities(k)%tokens%first+1
        b=d%entities(k)%tokens%last
        if (a<=b) then
            if (spelling(v%text,v%lo,v%hi,a)=='(') a=group_end(v%text,v%lo,v%hi,a,b)+1
        end if
        if (a<=b) then
            if (spelling(v%text,v%lo,v%hi,a)=='[') then
                tokens=span(a,group_end(v%text,v%lo,v%hi,a,b))
                return
            end if
        end if
        do i=1,size(d%attributes)
            a=d%attributes(i)%first
            if (spelling(v%text,v%lo,v%hi,a)/='codimension') cycle
            tokens=span(a+1,d%attributes(i)%last)
            return
        end do
    end function

    ! R809-R813 and R940-R941. A deferred list consists entirely of
    ! colons. An explicit list ends in [lower:] *, including in ALLOCATE.
    subroutine read_coshape(v,tokens,result,allocation)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        type(coshape_spec), intent(out) :: result
        logical, optional, intent(in) :: allocation
        integer :: a,b,i,n,left,colon,j
        type(cobound), allocatable :: dims(:)
        result%tokens=tokens
        a=tokens%first
        b=tokens%last
        if (a<1.or.b<a+2.or.b>size(v%lo)) return
        if (word(a)/='['.or.word(b)/=']') return
        result%deferred=word(a+1)==':'
        if (present(allocation)) then
            if (allocation.and.result%deferred) return
        end if
        n=1
        do i=a+1,b-1
            if (word(i)==',') n=n+1
        end do
        allocate(dims(n))
        left=a+1
        i=left
        colon=0
        j=0
        do while(i<=b)
            select case(word(i))
            case ('(','[','(/')
                i=group_end(v%text,v%lo,v%hi,i,b-1)
                if (i==0) return
            case (')','/)','::','=','=>')
                return
            case (':')
                if (colon/=0) return
                colon=i
            case (',',']')
                if (i==left.or.(i/=b.and.word(i)==']')) return
                j=j+1
                dims(j)%colon=colon
                if (result%deferred) then
                    if (colon/=left.or.i/=left+1) return
                else
                    if (colon/=0) then
                        if (colon==left.or.colon==i-1.or.word(left)=='*') return
                        dims(j)%lower=span(left,colon-1)
                        left=colon+1
                    end if
                    if (i==b) then
                        if (i/=left+1.or.word(left)/='*') return
                        dims(j)%star=left
                    else
                        if (word(left)=='*') return
                        dims(j)%upper=span(left,i-1)
                    end if
                end if
                left=i+1
                colon=0
            end select
            i=i+1
        end do
        result%corank=j
        if (j==n) then
            call move_alloc(dims,result%bounds)
        else
            result%bounds=dims(:j)
        end if
        result%complete=.true.
    contains
        function word(t) result(w)
            integer, intent(in) :: t
            character(2) :: w
            w=spelling(v%text,v%lo,v%hi,t)
        end function
    end subroutine
end module
