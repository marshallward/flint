! Standalone source index. No Python runtime or build-time generator required.
program fast_flint_cli
    use iso_fortran_env, only: error_unit, int64, int8
    use bulk_scanner, only: index_source, kind_names, inactive_bit
    use preprocessing, only: options, preprocess, read_source
    use conditions, only: identifier
    implicit none
    type result
        character(:), allocatable :: path
        integer(int64) :: tokens = 0, statements = 0, units = 0, matches = 0
        logical :: failed = .false.
    end type
    type(result), allocatable :: results(:)
    type(options) :: config
    character(:), allocatable :: query, arg, value, label
    integer :: first, n, i, k
    logical :: show_units, show_lexemes

    n = command_argument_count()
    first = 1
    show_units = .false.
    show_lexemes = .false.
    query = ''
    allocate(config%dirs(n))
    do while (first <= n)
        arg = argument(first)
        select case (arg)
        case ('--outline','--lexemes')
            if (len(query) > 0 .or. show_units .or. show_lexemes) call usage()
            show_units = arg == '--outline'
            show_lexemes = arg == '--lexemes'
        case ('--find')
            if (first == n .or. show_units .or. show_lexemes .or. len(query) > 0) call usage()
            first = first+1
            query = lower(argument(first))
            if (len(query) == 0 .or. identifier(query) /= len(query)) call usage()
        case ('--cpp')
            config%enabled = .true.
        case ('--')
            first = first+1
            exit
        case ('--help')
            call usage()
        case default
            if (index(arg,'-') /= 1) exit
            if (len(arg) < 2) call usage()
            config%enabled = .true.
            value = arg(3:)
            if (len(value) == 0) then
                first = first+1
                if (first > n) call usage()
                value = argument(first)
            end if
            if (len(value) == 0) call usage()
            k = identifier(value)
            select case (arg(:2))
            case ('-I')
                config%ndirs = config%ndirs+1
                config%dirs(config%ndirs)%value = value
            case ('-D')
                if (k == 0) call usage()
                if (k == len(value)) then
                    call config%initial%define(value,'1')
                else
                    if (value(k+1:k+1) /= '=') call usage()
                    call config%initial%define(value(:k),' '//value(k+2:))
                end if
            case ('-U')
                if (k /= len(value)) call usage()
                call config%initial%undefine(value)
            case default
                call usage()
            end select
        end select
        first = first+1
    end do
    if (first > n) call usage()
    allocate(results(first:n))
    ! Resolve variable-length arguments outside the threaded loop.
    do i = first, n
        results(i)%path = argument(i)
    end do
    ! Keep printed locations in input order; summary mode parallelizes files.
    !$omp parallel do schedule(dynamic) if(.not. show_units .and. .not. show_lexemes .and. len(query) == 0)
    do i = first, n
        call inspect(results(i))
    end do
    !$omp end parallel do
    if (any(results%failed)) error stop 1
    label = 'Raw source: '
    if (config%enabled) label = 'Active source: '
    print '(4(a,i0),a)', label, size(results), ' files, ', &
        sum(results%tokens), ' token fragments, ', sum(results%statements), &
        ' statements, ', sum(results%units), ' unit headers'
    if (len(query) > 0) print '(i0,a)', sum(results%matches), ' matches'
contains
    subroutine usage()
        print '(a)', 'Usage: '//argument(0)//' [--outline | --lexemes | --find NAME] [OPTIONS] FILE...', &
            'Default: index raw source, including all conditional branches.', &
            '--lexemes  Show zero-based, half-open byte ranges and lexeme kinds.', &
            '--cpp  Select active branches. -DNAME[=N], -UNAME and -I DIR enable --cpp.', &
            'Headers supply definitions only. Search matches physical source names.'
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

    subroutine inspect(info)
        type(result), intent(inout) :: info
        character, allocatable :: text(:), mask(:)
        integer, allocatable :: lo(:), hi(:), stmt(:), hash(:), event(:), candidate(:), ends(:)
        integer(int8), allocatable :: kinds(:)
        integer :: counts(4), m, k, j, cursor, line, start
        logical :: ok

        info%failed = .true.
        ! Keep libgfortran file operations serialized across worker threads.
        !$omp critical(file_io)
        call read_source(info%path, text)
        !$omp end critical(file_io)
        if (.not. allocated(text)) return
        m = size(text)
        if (config%enabled) then
            allocate(mask(m))
            call preprocess(config,info%path,text,ok,mask)
            if (.not. ok) return
        end if
        allocate(lo(m), hi(m), stmt(m+1), hash(m), event(m), candidate(m))
        allocate(ends(2*m+1), kinds(2*m+1))
        call index_source(text, lo, hi, stmt, hash, event, candidate, ends, kinds, counts, mask)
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
        if (show_lexemes) then
            start = 0
            do j = 1, counts(4)
                k = kinds(j)
                print '(a,i0,a,i0,3a)',info%path//':',start,':',ends(j),': ', &
                    trim(kind_names(iand(k,inactive_bit-1))),trim(merge(' inactive','         ',k >= inactive_bit))
                start = ends(j)
            end do
        else if (show_units) then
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
            if (text(cursor) == achar(10) .or. text(cursor) == achar(13)) then
                if (text(cursor) == achar(13) .and. cursor+1 < a) then
                    if (text(cursor+1) == achar(10)) cursor = cursor+1
                end if
                line = line+1
                start = cursor+1
            end if
            cursor = cursor+1
        end do
        print '(a,i0,a,i0,a,*(a))', path//':', line, ':', a-start+1, ': ', text(a:b)
    end subroutine
end program
