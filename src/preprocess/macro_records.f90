! Translation-unit fingerprints, definition events and per-header timelines.
module macro_records
    use iso_fortran_env, only: int64
    use conditions, only: macro
    implicit none
    private
    public :: snapshot_id, macro_table, macro_timeline, macro_history, included_source
    integer, parameter, public :: cpp_default=1, cpp_traditional=2, cpp_paste=3
    character(11), parameter, public :: cpp_mode_label(*) = [character(11) :: 'default', 'traditional', 'paste']

    ! A reproducible input fingerprint, independent of workspace addresses
    ! and worker order. It detects accidental reuse, not concurrent writes:
    ! replacement still compares every original byte.
    type snapshot_id
        private
        integer(int64) :: a=1,b=1
    contains
        procedure, non_overridable :: add_integer, add_string, add_bytes, matches
    end type
    ! An explicit default lets ifx construct enclosing types without
    ! requiring access to the private components of snapshot_id.
    type(snapshot_id), parameter, public :: initial_snapshot=snapshot_id()

    type macro_event
        integer :: offset
        ! An unallocated replacement is #undef; an empty one is #define.
        type(macro) :: item
    end type
    type macro_table
        type(snapshot_id) :: inputs=initial_snapshot
        integer :: cpp_mode=cpp_default
        type(macro_event), allocatable :: entries(:)
        logical :: configured=.false.
        integer :: used = 0
    contains
        procedure :: record
    end type
    type checkpoint
        integer :: offset, version
    end type
    ! Header byte offsets are local, but definitions belong to the
    ! translation unit. A version is the last visible global event.
    type macro_timeline
        type(checkpoint), allocatable :: points(:)
        integer :: used=0
    contains
        procedure :: mark
    end type
    type included_source
        integer :: offset
        ! Captures are in postorder. The subtree starts at first_child
        ! (the capture itself for a leaf); local_offset is in its parent.
        integer :: first_child,local_offset
        character(:), allocatable :: path
        character, allocatable :: text(:), mask(:), selected(:)
        type(macro_timeline) :: timeline
    end type
    type, extends(macro_table) :: macro_history
        logical :: fixed=.false.
        integer :: fixed_length=72
        type(included_source), allocatable :: includes(:)
        integer :: included = 0, insertion = 0
        logical :: capture_headers = .false.
    end type
contains
    subroutine mark(self,offset,version)
        class(macro_timeline), intent(inout) :: self
        integer, intent(in) :: offset,version
        type(checkpoint), allocatable :: more(:)
        if (self%used>0) then
            if (self%points(self%used)%version==version) return
        else
            allocate(self%points(1))
        end if
        if (self%used==size(self%points)) then
            allocate(more(2*self%used))
            more(:self%used)=self%points
            call move_alloc(more,self%points)
        end if
        self%used=self%used+1
        self%points(self%used)=checkpoint(offset,version)
    end subroutine

    pure subroutine add_integer(self,value)
        class(snapshot_id), intent(inout) :: self
        integer, intent(in) :: value
        ! Keep products within signed 64-bit arithmetic.
        self%a=modulo(self%a*1000000007_int64+value,2147483647_int64)
        self%b=modulo(self%b*1000000009_int64+value,2147483629_int64)
    end subroutine

    pure subroutine add_string(self,value)
        class(snapshot_id), intent(inout) :: self
        character(*), intent(in) :: value
        integer :: i
        call self%add_integer(len(value))
        do i=1,len(value)
            call self%add_integer(iachar(value(i:i)))
        end do
    end subroutine

    pure subroutine add_bytes(self,bytes)
        class(snapshot_id), intent(inout) :: self
        character, intent(in) :: bytes(:)
        integer :: i,word
        call self%add_integer(size(bytes))
        ! TRANSFER of an array section can allocate a temporary per word.
        ! Pack explicitly, in the same order on either byte order.
        do i=1,size(bytes)-3,4
            word=ior(iachar(bytes(i)),shiftl(iachar(bytes(i+1)),8))
            word=ior(word,shiftl(iachar(bytes(i+2)),16))
            word=ior(word,shiftl(iachar(bytes(i+3)),24))
            call self%add_integer(word)
        end do
        do while(i<=size(bytes))
            call self%add_integer(iachar(bytes(i)))
            i=i+1
        end do
    end subroutine

    pure logical function matches(self,other)
        class(snapshot_id), intent(in) :: self
        type(snapshot_id), intent(in) :: other
        matches=self%a==other%a.and.self%b==other%b
    end function

    ! Preserve directive order even when several events take effect at
    ! the same byte (initial definitions and nested includes).
    subroutine record(history,offset,item)
        class(macro_table), intent(inout) :: history
        integer, intent(in) :: offset
        type(macro), intent(in) :: item
        type(macro_event), allocatable :: larger(:)
        if (.not. allocated(history%entries)) allocate(history%entries(4))
        if (history%used == size(history%entries)) then
            allocate(larger(2*history%used))
            larger(:history%used) = history%entries
            call move_alloc(larger,history%entries)
        end if
        history%used = history%used+1
        history%entries(history%used)%offset = offset
        history%entries(history%used)%item = item
        call history%inputs%add_integer(offset)
        call history%inputs%add_string(item%name)
        if (allocated(item%replacement)) then
            call history%inputs%add_integer(merge(1,0,item%function_like))
            call history%inputs%add_string(item%replacement)
        else
            call history%inputs%add_integer(-1)
        end if
    end subroutine
end module macro_records
