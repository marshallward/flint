! Stream reads and the optional shared cache of include probes.
module source_input
    use iso_fortran_env, only: error_unit, int64
    use bulk_scanner, only: bucket
    implicit none
    private
    public :: header_cache, read_source, load_header

    ! Share only within one immutable set of input files. By default,
    ! independent library calls read includes afresh.
    type header_entry
        integer :: next=0
        character(:), allocatable :: path
        character, allocatable :: bytes(:)
    end type
    type header_cache
        private
        type(header_entry), allocatable :: headers(:)
        integer, allocatable :: heads(:)
        integer :: cached=0
        logical, public :: pinned=.false.
    end type
contains
    subroutine read_source(path, text)
        character(*), intent(in) :: path
        character, allocatable, intent(out) :: text(:)
        integer :: file, status
        integer(int64) :: bytes
        character(256) :: message
        open(newunit=file, file=path, status='old', action='read', access='stream', &
             form='unformatted', iostat=status, iomsg=message)
        if (status == 0) then
            inquire(unit=file, size=bytes)
            if (bytes < 0 .or. bytes > (huge(0)-1)/2) then
                status = 1
                message = 'unsupported file size'
            else
                allocate(text(bytes))
                read(file, iostat=status, iomsg=message) text
            end if
            close(file)
        end if
        if (status /= 0) then
            if (allocated(text)) deallocate(text)
            write(error_unit,'(a)') path//': '//trim(message)
        end if
    end subroutine

    ! Called under file_io. Return a private copy so recursive processing
    ! runs outside the lock. Only pinned snapshots must keep all probes,
    ! including misses, until the last consumer has finished.
    subroutine load_header(path, header, found, cache)
        type(header_cache), optional, intent(inout) :: cache
        character(*), intent(in) :: path
        character, allocatable, intent(out) :: header(:)
        logical, intent(out) :: found
        type(header_entry), allocatable :: more(:)
        integer :: i,h

        if (present(cache)) then
            if (.not.allocated(cache%headers)) then
                allocate(cache%headers(32))
                allocate(cache%heads(65),source=0)
            end if
            h=bucket(path,size(cache%heads))
            i=cache%heads(h)
            do while(i/=0)
                if (cache%headers(i)%path /= path) then
                    i=cache%headers(i)%next
                    cycle
                end if
                found = allocated(cache%headers(i)%bytes)
                if (found) header = cache%headers(i)%bytes
                return
            end do
        end if
        inquire(file=path,exist=found)
        if (found) then
            call read_source(path,header)
            if (.not. allocated(header)) return
        end if
        ! Remember failed probes too, e.g. an earlier -I directory.
        if (.not.present(cache)) return
        if (.not.cache%pinned.and.found) then
            if (size(header)>65536) return
        end if
        if (cache%cached == size(cache%headers)) then
            if (.not.cache%pinned) return
            allocate(more(2*cache%cached))
            deallocate(cache%heads)
            allocate(cache%heads(2*size(more)+1),source=0)
            do i=1,cache%cached
                call move_alloc(cache%headers(i)%path,more(i)%path)
                call move_alloc(cache%headers(i)%bytes,more(i)%bytes)
                h=bucket(more(i)%path,size(cache%heads))
                more(i)%next=cache%heads(h)
                cache%heads(h)=i
            end do
            call move_alloc(more,cache%headers)
            h=bucket(path,size(cache%heads))
        end if
        i=cache%cached+1
        cache%cached=i
        cache%headers(i)%path = path
        cache%headers(i)%next=cache%heads(h)
        cache%heads(h)=i
        if (found) cache%headers(i)%bytes = header
    end subroutine
end module source_input
