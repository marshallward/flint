! A batch addresses one immutable physical snapshot. All offsets are
! zero-based, half-open byte positions, never semantic token indices.
module source_edits
    use iso_fortran_env, only: int64
    implicit none
    private
    public :: edit, edit_batch, validate_edits, apply_edits, verify_edits

    type edit
        integer :: first, last
        character(:), allocatable :: replacement
        integer :: tag=0  ! Opaque to the engine, e.g. a formatter rule.
    end type
    ! Optional builder for streaming producers. Only items(:count) are
    ! populated. Consumers with a known edit count can use arrays directly.
    type edit_batch
        integer :: count=0
        type(edit), allocatable :: items(:)
    contains
        procedure :: append
        procedure :: combine
    end type
contains
    ! Merge ordered producers addressing the same physical snapshot.
    subroutine combine(self,other)
        class(edit_batch), intent(inout) :: self
        type(edit_batch), intent(inout) :: other
        type(edit), allocatable :: merged(:)
        integer :: a,b,k
        logical :: take_first
        if (other%count==0) return
        if (self%count==0) then
            call move_alloc(other%items,self%items)
        else
            allocate(merged(self%count+other%count))
            a=1
            b=1
            do k=1,size(merged)
                take_first=b>other%count
                if (a<=self%count.and.b<=other%count) take_first=self%items(a)%first<=other%items(b)%first
                if (a<=self%count.and.b<=other%count) then
                    if (self%items(a)%first==other%items(b)%first.and.other%items(b)%last==other%items(b)%first) &
                        take_first=self%items(a)%first==self%items(a)%last
                end if
                if (take_first) then
                    merged(k)=self%items(a)
                    a=a+1
                else
                    merged(k)=other%items(b)
                    b=b+1
                end if
            end do
            call move_alloc(merged,self%items)
        end if
        self%count=self%count+other%count
        other%count=0
    end subroutine

    subroutine append(self,first,last,replacement,tag)
        class(edit_batch), intent(inout) :: self
        integer, intent(in) :: first,last
        character(*), intent(in) :: replacement
        integer, optional, intent(in) :: tag
        type(edit), allocatable :: larger(:)
        integer :: i

        if (.not.allocated(self%items)) allocate(self%items(32))
        if (self%count==size(self%items)) then
            allocate(larger(2*self%count))
            do i=1,self%count
                larger(i)%first=self%items(i)%first
                larger(i)%last=self%items(i)%last
                larger(i)%tag=self%items(i)%tag
                call move_alloc(self%items(i)%replacement,larger(i)%replacement)
            end do
            call move_alloc(larger,self%items)
        end if
        self%count=self%count+1
        associate(e=>self%items(self%count))
            e%first=first
            e%last=last
            e%replacement=replacement
            e%tag=0
            if (present(tag)) e%tag=tag
        end associate
    end subroutine

    ! Adjacent ranges are legal. Insertions at one boundary retain input
    ! order and precede a replacement starting at that same boundary.
    pure subroutine validate_edits(text,changes,ok,length)
        character, intent(in) :: text(:)
        type(edit), intent(in) :: changes(:)
        logical, intent(out) :: ok
        integer, optional, intent(out) :: length
        integer(int64) :: n
        integer :: i,left

        ok=.false.
        n=size(text,kind=int64)
        if (n>huge(left)) return
        left=0
        do i=1,size(changes)
            associate(e=>changes(i))
                if (e%first<left.or.e%last<e%first.or.e%last>size(text)) return
                if (.not.allocated(e%replacement)) return
                n=n-(e%last-e%first)+len(e%replacement,kind=int64)
                left=e%last
            end associate
        end do
        if (n>huge(left)) return
        if (present(length)) length=int(n)
        ok=.true.
    end subroutine

    pure subroutine apply_edits(text,changes,output,ok)
        character, intent(in) :: text(:)
        type(edit), intent(in) :: changes(:)
        character, allocatable, intent(out) :: output(:)
        logical, intent(out) :: ok
        integer :: i,j,left,pos,n

        call validate_edits(text,changes,ok,n)
        if (.not.ok) return
        allocate(output(n))
        left=0
        pos=0
        do i=1,size(changes)
            associate(e=>changes(i))
                n=e%first-left
                if (n>0) output(pos+1:pos+n)=text(left+1:e%first)
                pos=pos+n
                do j=1,len(e%replacement)
                    output(pos+j)=e%replacement(j:j)
                end do
                pos=pos+len(e%replacement)
                left=e%last
            end associate
        end do
        if (left<size(text)) output(pos+1:)=text(left+1:)
    end subroutine

    ! Check both the replacements and every untouched byte, including the
    ! prefix and suffix. No second output buffer or lexical scan is needed.
    pure logical function verify_edits(text,changes,output) result(ok)
        character, intent(in) :: text(:),output(:)
        type(edit), intent(in) :: changes(:)
        integer :: i,j,left,delta,n
        logical :: valid

        ok=.false.
        call validate_edits(text,changes,valid,n)
        if (.not.valid) return
        if (size(output,kind=int64)/=n) return
        left=0
        delta=0
        do i=1,size(changes)
            associate(e=>changes(i))
                if (left<e%first) then
                    if (any(text(left+1:e%first)/=output(left+delta+1:e%first+delta))) return
                end if
                do j=1,len(e%replacement)
                    if (output(e%first+delta+j)/=e%replacement(j:j)) return
                end do
                left=e%last
                delta=e%first+delta+len(e%replacement)-left
            end associate
        end do
        if (left<size(text)) then
            if (any(text(left+1:)/=output(left+delta+1:))) return
        end if
        ok=.true.
    end function
end module
