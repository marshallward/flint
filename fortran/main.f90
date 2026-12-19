! Standalone source index. No Python runtime or build-time generator required.
program fast_flint_cli
    use iso_fortran_env, only: error_unit, output_unit, int64, int8
    use bulk_scanner, only: index_source, kind_names, inactive_bit
    use preprocessing, only: options, preprocess, read_source, string
    use conditions, only: identifier
    use paths
    use iso_c_binding, only: c_int
    implicit none
    interface
        integer(c_int) function is_terminal(fd) bind(c,name='isatty')
            import c_int
            integer(c_int), value :: fd
        end function
    end interface
    type result
        character(:), allocatable :: path
        integer(int64) :: tokens = 0, statements = 0, units = 0, matches = 0
        logical :: failed = .false.
    end type
    type(result), allocatable :: results(:)
    type(options) :: config
    type(string), allocatable :: components(:)
    character(:), allocatable :: query, arg, value, label
    integer :: first, n, i, k
    logical :: show_units, show_lexemes, modern, failed, color, json
    integer :: context, status
    include 'version.inc'

    n = command_argument_count()
    first = 1
    show_units = .false.
    show_lexemes = .false.
    modern = .false.
    failed = .false.
    json = .false.
    context = 0
    color = is_terminal(1) /= 0
    call get_environment_variable('NO_COLOR',status=status)
    if (status == 0) color = .false.
    query = ''
    allocate(config%dirs(n))
    do while (first <= n)
        arg = argument(first)
        select case (arg)
        case ('index','outline','lexemes','--outline','--lexemes')
            if (modern .or. len(query) > 0 .or. show_units .or. show_lexemes) exit
            modern = arg(1:1) /= '-'
            show_units = arg == 'outline' .or. arg == '--outline'
            show_lexemes = arg == 'lexemes' .or. arg == '--lexemes'
        case ('find','--find')
            if (modern .or. show_units .or. show_lexemes .or. len(query) > 0) exit
            if (first == n) call usage()
            if (argument(first+1) == '--help') call usage(output_unit)
            modern = arg == 'find'
            first = first+1
            query = lower(argument(first))
            call parse_query()
        case ('--json')
            if (.not. modern .or. len(query) == 0) call usage()
            json = .true.
        case ('-C','--context')
            if (.not. modern .or. len(query) == 0 .or. first == n) call usage()
            first = first+1
            value = argument(first)
            if (len(value) == 0 .or. verify(value,'0123456789') /= 0) call usage()
            read(value,*,iostat=status) context
            if (status /= 0) call usage()
        case ('--cpp')
            config%enabled = .true.
        case ('--')
            first = first+1
            exit
        case ('--help','-h')
            call usage(output_unit)
        case ('--version')
            print '(a)', 'flint '//version
            stop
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
    if (json .and. context > 0) call usage()
    if (first > n) then
        if (.not. modern) call usage()
        call collect('.',failed)
    end if
    do i = first, n
        call collect(argument(i),failed)
    end do
    allocate(results(nfiles))
    do i = 1, nfiles
        call move_alloc(files(i)%value,results(i)%path)
    end do
    ! Keep printed locations in input order; summary mode parallelizes files.
    !$omp parallel do schedule(dynamic) if(.not. show_units .and. .not. show_lexemes .and. len(query) == 0)
    do i = 1, nfiles
        call inspect(results(i))
    end do
    !$omp end parallel do
    if (failed .or. any(results%failed)) stop 2, quiet=.true.
    if (modern .and. len(query) > 0 .and. sum(results%matches) == 0) stop 1, quiet=.true.
    if (modern .and. (len(query) > 0 .or. show_units .or. show_lexemes)) stop
    label = 'Raw source: '
    if (config%enabled) label = 'Active source: '
    print '(4(a,i0),a)', label, size(results), ' files, ', &
        sum(results%tokens), ' token fragments, ', sum(results%statements), &
        ' statements, ', sum(results%units), ' unit headers'
    if (len(query) > 0) print '(i0,a)', sum(results%matches), ' matches'
contains
    subroutine parse_query()
        integer :: j, p, last, parts
        parts = 1
        do j = 1,len(query)
            if (query(j:j) == '%') parts = parts+1
        end do
        allocate(components(parts))
        p = 1
        do j = 1,parts
            last = index(query(p:),'%')+p-2
            if (j == parts) last = len(query)
            components(j)%value = trim(adjustl(query(p:last)))
            if (len(components(j)%value) == 0 .or. &
                identifier(components(j)%value) /= len(components(j)%value)) then
                write(error_unit,'(a)') 'flint: expected an identifier or component chain such as GV%ke'
                stop 2, quiet=.true.
            end if
            p = last+2
        end do
    end subroutine

    subroutine usage(unit)
        integer, optional, intent(in) :: unit
        integer :: out
        out = error_unit
        if (present(unit)) out = unit
        write(out,'(a)') 'Usage: flint COMMAND [OPTIONS] [PATH...]', '', &
            '  find NAME  Find identifiers or component chains (GV%ke), ignoring case, strings and comments', &
            '  outline    List program unit headers', &
            '  index      Summarize tokens, statements and units', &
            '  lexemes    List zero-based half-open byte ranges and kinds', '', &
            'Paths default to ".". Directories are searched recursively for free-form Fortran.', &
            '  --cpp                  Select active branches (default: all branches)', &
            '  -DNAME[=N] -UNAME      Define or undefine a macro; enables --cpp', &
            '  -I DIR                 Search for headers; enables --cpp', &
            '  -C N, --context N      Show N lines around each find match', &
            '  --json                 Emit one JSON object per find match', &
            '  -h, --help  --version  Show help or version', '', &
            'Example: flint find temperature -DDEBUG src/'
        if (present(unit)) stop
        stop 2, quiet=.true.
    end subroutine

    subroutine show_match(path,text,a,b,line,start,next_match,shown,name)
        character(*), intent(in) :: path,name
        character, intent(in) :: text(:)
        integer, intent(in) :: a,b,line,start,next_match
        integer, intent(inout) :: shown
        integer :: left,right,number
        character(*), parameter :: red = achar(27)//'[1;31m', reset = achar(27)//'[0m'

        if (json) then
            print '(3a,i0,a,i0,3a)', '{"path":',quoted(path),',"line":',line,',"column":',a-start+1, &
                ',"name":"',name,'"}'
            return
        end if
        left = start
        number = line
        do while (line-number < context .and. left > 1 .and. number > shown+1)
            left = left-1
            if (left > 1) then
                if (text(left) == achar(10) .and. text(left-1) == achar(13)) left = left-1
            end if
            do while (left > 1)
                if (text(left-1) == achar(10) .or. text(left-1) == achar(13)) exit
                left = left-1
            end do
            number = number-1
        end do
        do while (left <= size(text) .and. number-line <= context)
            right = left
            do while (right <= size(text))
                if (text(right) == achar(10) .or. text(right) == achar(13)) exit
                right = right+1
            end do
            if (number /= line .and. right > next_match) exit
            if (number /= line) then
                print '(a,i0,a,*(a))',path//'-',number,'- ',text(left:right-1)
            else if (color) then
                print '(a,i0,a,i0,a,*(a))',path//':',line,':',a-start+1,': ', &
                    text(left:a-1),red,text(a:min(b,right-1)),reset,text(min(b+1,right):right-1)
            else
                print '(a,i0,a,i0,a,*(a))',path//':',line,':',a-start+1,': ',text(left:right-1)
            end if
            shown = number
            left = right+1
            if (right < size(text)) then
                if (text(right) == achar(13) .and. text(right+1) == achar(10)) left = left+1
            end if
            number = number+1
        end do
    end subroutine

    function quoted(path) result(value)
        character(*), intent(in) :: path
        character(:), allocatable :: value
        integer :: j, pos
        allocate(character(6*len(path)+2) :: value)
        value(1:1) = '"'
        pos = 2
        do j = 1,len(path)
            select case (path(j:j))
            case ('"',achar(92))
                value(pos:pos+1) = achar(92)//path(j:j)
                pos = pos+2
            case (achar(0):achar(31))
                write(value(pos:pos+5),'(a,z4.4)') achar(92)//'u',iachar(path(j:j))
                pos = pos+6
            case default
                value(pos:pos) = path(j:j)
                pos = pos+1
            end select
        end do
        value = value(:pos-1)//'"'
    end function

    function argument(k) result(value)
        integer, intent(in) :: k
        character(:), allocatable :: value
        integer :: length
        call get_command_argument(k, length=length)
        allocate(character(length) :: value)
        call get_command_argument(k, value=value)
    end function

    subroutine inspect(info)
        type(result), intent(inout) :: info
        character, allocatable :: text(:), mask(:)
        integer, allocatable :: lo(:), hi(:), stmt(:), hash(:), event(:), candidate(:), ends(:)
        integer(int8), allocatable :: kinds(:)
        integer :: counts(4), m, k, j, cursor, line, start, pending, shown, s, last, t, width
        character(:), allocatable :: name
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
            ! One hit of lookahead keeps context from swallowing the next match.
            pending = 0
            shown = 0
            width = 2*size(components)-1
            do s = 1,counts(2)
                ! Whitespace and continuations are gaps, but a statement
                ! boundary must never join unrelated identifiers.
                hits: do j = stmt(s)+1,stmt(s+1)-width+1
                    last = j+width-1
                    do t = j,last,2
                        if (hash(t) == 0) cycle hits
                        k = (t-j)/2+1
                        if (hi(t)-lo(t) /= len(components(k)%value)) cycle hits
                        if (lower(transfer(text(lo(t)+1:hi(t)),components(k)%value)) /= components(k)%value) cycle hits
                        if (t == last) exit
                        if (hi(t+1)-lo(t+1) /= 1 .or. text(hi(t+1)) /= '%') cycle hits
                    end do
                    if (pending > 0) call display(info%path,text,lo(pending)+1,hi(pending+width-1), &
                        cursor,line,start,lo(j)+1,shown,name)
                    pending = j
                    name = transfer(text(lo(j)+1:hi(j)),components(1)%value)
                    do k = 2,size(components)
                        t = j+2*(k-1)
                        name = name//'%'//transfer(text(lo(t)+1:hi(t)),components(k)%value)
                    end do
                    info%matches = info%matches+1
                end do hits
            end do
            if (pending > 0) call display(info%path,text,lo(pending)+1,hi(pending+width-1), &
                cursor,line,start,m+1,shown,name)
        end if
    end subroutine

    subroutine display(path, text, a, b, cursor, line, start, next_match, shown, name)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: a, b
        integer, intent(inout) :: cursor, line, start
        integer, optional, intent(in) :: next_match
        integer, optional, intent(inout) :: shown
        character(*), optional, intent(in) :: name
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
        if (modern .and. len(query) > 0) then
            call show_match(path,text,a,b,line,start,next_match,shown,name)
        else
            print '(a,i0,a,i0,a,*(a))', path//':', line, ':', a-start+1, ': ', text(a:b)
        end if
    end subroutine
end program
