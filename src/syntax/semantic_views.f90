! Semantic token storage and projection of physical ranges to occurrences.
module semantic_views
    use macro_records, only: snapshot_id, initial_snapshot
    use program_units, only: unit
    use bulk_scanner, only: folded_code
    implicit none
    private
    public :: semantic_source, invocation, occurrence_set, name_hash

    ! Semantic occurrences of one physical name. An alias supplies lookup
    ! context only; its generated spelling is not a physical edit range.
    type occurrence_set
        type(snapshot_id) :: snapshot=initial_snapshot
        integer, allocatable :: tokens(:)
        logical :: expanded=.false., opaque=.false., alias=.false.
    end type

    type invocation
        integer :: statement, left, right, first, last
        logical :: opaque=.false.
    end type
    type semantic_source
        type(snapshot_id) :: snapshot=initial_snapshot
        ! Logical spellings precede macro bodies. source_lo/source_hi
        ! always address the original file, including continuation gaps.
        character, allocatable :: text(:)
        integer, allocatable :: lo(:),hi(:),hash(:),stmt(:),candidate(:)
        type(unit), allocatable :: units(:)
        integer, allocatable :: source_lo(:),source_hi(:)
        ! Only needed for repeated macro arguments after implicit padding.
        integer, allocatable :: argument_lo(:)
        type(invocation), allocatable :: expansions(:)
        integer :: count=0
        logical :: configured=.false.
    contains
        procedure :: expanded_statement
        procedure :: occurrences
    end type
contains
    integer function name_hash(name) result(h)
        character(*), intent(in) :: name
        integer :: j
        h=0
        do j=1,len(name)
            h=ieor(ishftc(h,5),folded_code(name(j:j)))
        end do
        if (h==0) h=1
    end function

    ! For consumers visiting statements in order, start next at one.
    logical function expanded_statement(self,s,next) result(changed)
        class(semantic_source), intent(in) :: self
        integer, intent(in) :: s
        integer, intent(inout) :: next
        changed=.false.
        do while(next<=self%count)
            if (self%expansions(next)%statement>=s) then
                changed=self%expansions(next)%statement==s
                return
            end if
            next=next+1
        end do
    end function

    ! Invocation covers are ordered, even when an argument's spelling
    ! offsets repeat or are reordered. A discarded argument has no hits.
    subroutine occurrences(self,s,left,right,hits)
        class(semantic_source), intent(in) :: self
        integer, intent(in) :: s,left,right
        type(occurrence_set), intent(out) :: hits
        integer :: a,b,k,n
        hits%snapshot=self%snapshot
        a=1
        b=self%count+1
        do while(a<b)
            k=a+(b-a)/2
            if (self%expansions(k)%right<=left) then
                a=k+1
            else
                b=k
            end if
        end do
        if (a<=self%count) then
            associate(site=>self%expansions(a))
                if (site%statement==s.and.site%left<=left.and.right<=site%right) then
                    hits%expanded=.true.
                    hits%opaque=site%opaque
                    if (site%left==left.and.site%right==right.and.site%first==site%last) then
                        hits%alias=.true.
                        hits%tokens=[site%first]
                        return
                    end if
                    if (allocated(self%argument_lo)) then
                        call arguments_at(self%argument_lo)
                    else
                        call arguments_at(self%lo)
                    end if
                    return
                end if
            end associate
        end if
        a=self%stmt(s)+1
        b=self%stmt(s+1)+1
        do while(a<b)
            k=a+(b-a)/2
            if (self%source_lo(k)<left) then
                a=k+1
            else
                b=k
            end if
        end do
        if (a<=self%stmt(s+1)) then
            if (self%source_lo(a)==left.and.self%source_hi(a)==right) then
                hits%tokens=[a]
                return
            end if
        end if
        allocate(hits%tokens(0))
    contains
        subroutine arguments_at(offset)
            integer, intent(in) :: offset(:)
            associate(site=>self%expansions(a))
                allocate(hits%tokens(count(offset(site%first:site%last)==left)))
                n=0
                do k=site%first,site%last
                    if (offset(k)/=left) cycle
                    n=n+1
                    hits%tokens(n)=k
                end do
            end associate
        end subroutine
    end subroutine
end module semantic_views
