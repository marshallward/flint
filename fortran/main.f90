! Standalone source index. No Python runtime or build-time generator required.
program fast_flint_cli
    use iso_fortran_env, only: error_unit, int64
    use bulk_scanner, only: index_source
    implicit none
    type result
        character(:), allocatable :: path
        integer(int64) :: tokens = 0, statements = 0, units = 0, matches = 0
        logical :: failed = .false.
    end type
    type(result), allocatable :: results(:)
    character(:), allocatable :: query
    integer :: first, n, i
    logical :: show_units

    n = command_argument_count()
    first = 1
    show_units = .false.
    query = ''
    if (n > 0) then
        select case (argument(1))
        case ('--outline')
            show_units = .true.
            first = 2
        case ('--find')
            if (n < 3) call usage()
            query = lower(argument(2))
            if (len(query) == 0) call usage()
            first = 3
        case ('--help')
            call usage()
        end select
    end if
    if (first > n) call usage()
    allocate(results(first:n))
    ! Resolve variable-length arguments outside the threaded loop.
    do i = first, n
        results(i)%path = argument(i)
    end do
    ! Keep printed locations in input order; summary mode parallelizes files.
    !$omp parallel do schedule(dynamic) if(.not. show_units .and. len(query) == 0)
    do i = first, n
        call inspect(results(i))
    end do
    !$omp end parallel do
    if (any(results%failed)) error stop 1
    print '(4(a,i0),a)', 'Raw source: ', size(results), ' files, ', &
        sum(results%tokens), ' token fragments, ', sum(results%statements), &
        ' statements, ', sum(results%units), ' unit headers'
    if (len(query) > 0) print '(i0,a)', sum(results%matches), ' matches'
contains
    subroutine usage()
        print '(a)', 'Usage: '//argument(0)//' [--outline | --find NAME] FILE...', &
            'Indexes raw LF source, including all conditional branches.'
        if (n == 1) then
            if (argument(1) == '--help') stop
        end if
        error stop 1
    end subroutine

    function argument(k) result(value)
        integer, intent(in) :: k
        character(:), allocatable :: value
        integer :: length
        call get_command_argument(k, length=length)
        allocate(character(length) :: value)
        call get_command_argument(k, value=value)
    end function

    pure function lower(value) result(folded)
        character(*), intent(in) :: value
        character(len(value)) :: folded
        integer :: j
        folded = value
        do j = 1, len(value)
            select case (value(j:j))
            case ('A':'Z')
                folded(j:j) = achar(iachar(value(j:j))+32)
            end select
        end do
    end function

    subroutine read_source(path, text)
        character(*), intent(in) :: path
        character, allocatable :: text(:)
        integer :: file, status, m
        integer(int64) :: bytes
        character(256) :: message

        open(newunit=file, file=path, status='old', action='read', access='stream', &
             form='unformatted', iostat=status, iomsg=message)
        if (status /= 0) then
            write(error_unit,'(a)') path//': '//trim(message)
            return
        end if
        inquire(unit=file, size=bytes)
        if (bytes < 0 .or. bytes > (huge(m)-1)/2) then
            close(file)
            write(error_unit,'(a)') path//': unsupported file size'
            return
        end if
        m = int(bytes)
        allocate(text(m))
        read(file, iostat=status, iomsg=message) text
        close(file)
        if (status /= 0) then
            deallocate(text)
            write(error_unit,'(a)') path//': '//trim(message)
        end if
    end subroutine

    subroutine inspect(info)
        type(result), intent(inout) :: info
        character, allocatable :: text(:)
        integer, allocatable :: lo(:), hi(:), stmt(:), hash(:), event(:), candidate(:)
        integer :: counts(3), m, k, j, cursor, line, start

        info%failed = .true.
        ! Keep libgfortran file operations serialized across worker threads.
        !$omp critical(file_io)
        call read_source(info%path, text)
        !$omp end critical(file_io)
        if (.not. allocated(text)) return
        m = size(text)
        if (any(text == achar(13))) then
            write(error_unit,'(a)') info%path//': expected LF input'
            return
        end if
        allocate(lo(m), hi(m), stmt(m+1), hash(m), event(m), candidate(m))
        call index_source(text, lo, hi, stmt, hash, event, candidate, counts)
        if (counts(1) < 0) then
            write(error_unit,'(a,i0)') info%path//': scanner error at byte ', -counts(1)
            return
        end if
        info%failed = .false.
        info%tokens = counts(1)
        info%statements = counts(2)
        info%units = count(event(:counts(3)) > 0)
        cursor = 1
        line = 1
        start = 1
        if (show_units) then
            do k = 1, counts(3)
                j = event(k)
                if (j > 0) call display(info%path, text, lo(j)+1, hi(j+1), cursor, line, start)
            end do
        else if (len(query) > 0) then
            do j = 1, counts(1)
                if (hi(j)-lo(j) /= len(query)) cycle
                if (hash(j) == 0) cycle
                if (lower(transfer(text(lo(j)+1:hi(j)),query)) /= query) cycle
                call display(info%path, text, lo(j)+1, hi(j), cursor, line, start)
                info%matches = info%matches+1
            end do
        end if
    end subroutine

    subroutine display(path, text, a, b, cursor, line, start)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: a, b
        integer, intent(inout) :: cursor, line, start
        do while (cursor < a)
            if (text(cursor) == achar(10)) then
                line = line+1
                start = cursor+1
            end if
            cursor = cursor+1
        end do
        print '(a,i0,a,i0,a,*(a))', path//':', line, ':', a-start+1, ': ', text(a:b)
    end subroutine
end program
