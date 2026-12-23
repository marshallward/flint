! A written dimension is not necessarily one axis: a single pair of
! vector bounds can specify several axes (F2023 R818, R821 and R933).
module array_specs
    use expansion, only: semantic_source
    use declarations, only: span, spelling, group_end
    implicit none
    private
    public :: array_spec, dimension_spec, read_array_spec
    type dimension_spec
        type(span) :: lower,upper
        integer :: colon=0,star=0,rule=0
    end type
    type array_spec
        type(span) :: tokens
        type(dimension_spec), allocatable :: dims(:)
        logical :: complete=.false.
        integer :: rule=0,vector_rule=0
    end type
contains
    subroutine read_array_spec(v,tokens,spec,deferred,allocation,pointer_bounds)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        type(array_spec), intent(out) :: spec
        logical, optional, intent(in) :: deferred,allocation,pointer_bounds
        type(dimension_spec), allocatable :: dims(:),more(:)
        integer :: a,b,i,l,n,colon,stars,open_ends
        logical :: alloc,ptr,def
        alloc=.false.
        ptr=.false.
        def=.false.
        if (present(allocation)) alloc=allocation
        if (present(pointer_bounds)) ptr=pointer_bounds
        if (present(deferred)) def=deferred
        a=tokens%first
        b=tokens%last
        spec%tokens=tokens
        if (a<1.or.b>size(v%lo).or.b<=a+1) return
        if (word(a)/='('.or.word(b)/=')') return
        if ((b==a+2.and.word(a+1)=='..').or.(b==a+3.and.word(a+1)=='.'.and.word(b-1)=='.')) then
            if (alloc.or.ptr) return
            spec%rule=827
            allocate(spec%dims(0))
            spec%complete=.true.
            return
        end if
        allocate(dims(4))
        n=0
        stars=0
        open_ends=0
        l=a+1
        i=l
        colon=0
        do while(i<=b)
            select case(word(i))
            case ('(','[','(/')
                i=group_end(v%text,v%lo,v%hi,i,b-1)
                if (i==0) return
            case (']','/)','::')
                return
            case (':')
                if (colon/=0) return
                colon=i
            case (',',')')
                if (i==l.or.(i<b.and.word(i)==')')) return
                if (n==size(dims)) then
                    allocate(more(2*n))
                    more(:n)=dims
                    call move_alloc(more,dims)
                end if
                n=n+1
                associate(d=>dims(n))
                    d%colon=colon
                    if (colon/=0) then
                        if (colon>l) d%lower=span(l,colon-1)
                        l=colon+1
                    end if
                    if (ptr.and.d%lower%first==0) return
                    if (l==i) then
                        if (alloc) return
                        open_ends=open_ends+1
                        d%rule=merge(1036,820,ptr)
                        if (def) then
                            if (d%lower%first/=0) return
                            d%rule=822
                        end if
                    else if (i==l+1.and.word(l)=='*') then
                        if (alloc.or.ptr.or.(colon/=0.and.d%lower%first==0)) return
                        stars=stars+1
                        d%star=l
                        d%rule=823
                    else
                        if (colon/=0.and.d%lower%first==0) return
                        d%upper=span(l,i-1)
                        d%rule=815
                        if (alloc) d%rule=935
                        if (ptr) d%rule=1037
                    end if
                end associate
                l=i+1
                colon=0
            end select
            i=i+1
        end do
        if (n==0) return
        if (open_ends/=0.and.open_ends/=n) return
        spec%rule=dims(1)%rule
        if (stars>0) then
            if (n==1) then
                spec%rule=825
            else if (stars==n) then
                spec%rule=826
            else if (stars==1.and.dims(n)%star/=0) then
                spec%rule=824
            else
                return
            end if
        else if (n==1.and..not.ptr) then
            if (spec%rule==815) spec%vector_rule=818
            if (spec%rule==820.and.dims(1)%lower%first/=0) spec%vector_rule=821
            if (alloc) spec%vector_rule=933
        end if
        spec%dims=dims(:n)
        spec%complete=.true.
    contains
        function word(t) result(w)
            integer, intent(in) :: t
            character(16) :: w
            w=spelling(v%text,v%lo,v%hi,t)
        end function
    end subroutine
end module
