! Standalone source index. No Python runtime or build-time generator required.
program fast_flint_cli
    use iso_fortran_env, only: error_unit, output_unit, int64, int8
    use bulk_scanner, only: scan_file, index_lexemes, kind_names, inactive_bit, matches_key
    use preprocessing, only: options, preprocess, read_source, string, macro_history, validate_extensions, validate_macro
    use conditions, only: identifier
    use paths
    use line_checks, only: check_lines
    use tagging, only: tag_source, quoted
    use expansion, only: semantic_source, expand_source
    use documentation, only: document, extract, check_docs
    use rst, only: generate, doc_options
    use graphs, only: graph_options
    use formatting, only: policy, rules, select_rules, propose_spacing, indentation, addition
    use source_edits, only: edit, apply_edits
    use format_config, only: configure
    use omp_lib, only: omp_set_num_threads
    use format_diagnostics, only: diagnose
    use index_statistics, only: metrics, measure, report_index
    use syntax, only: unit, collect_units
    use iso_c_binding, only: c_int
    implicit none
    interface
        integer(c_int) function is_terminal(fd) bind(c,name='isatty')
            import c_int
            integer(c_int), value :: fd
        end function
    end interface
    type result
        type(metrics) :: stats
        character(:), allocatable :: path
        integer(int64) :: tokens = 0, statements = 0, units = 0, matches = 0
        logical :: failed = .false., changed = .false., issues=.false.
    end type
    type(result), allocatable :: results(:)
    type(document), allocatable :: docs(:)
    logical :: checking=.false., arguments=.false., strict=.false., generating=.false., generated
    character(:), allocatable :: destination
    character(:), allocatable :: markup
    integer :: omissions
    type(options) :: config
    type(graph_options) :: graph
    type(doc_options) :: output
    type(policy) :: style
    type(exclusions) :: omit,deferred
    integer :: jobs=0,log_unit
    character(:), allocatable :: config_file
    logical :: diagnostics=.false., valid
    type(string), allocatable :: components(:)
    character(:), allocatable :: query, arg, value, label
    character(16) :: command=''
    integer :: first, n, i, k
    logical :: show_units, show_lexemes, show_tags, modern, failed, color, json, formatting_mode, paths_given
    logical :: flat = .false., ascii = .false., printed_tree = .false.
    logical :: extended = .false.
    integer :: context, status
    include 'version.inc'

    n = command_argument_count()
    if (n==0) call usage(output_unit)
    if (n>0) then
        if (argument(1)=='completion') then
            if (n<3) call usage()
            if (argument(2)/='--') call usage()
            call candidates()
            stop
        end if
    end if
    first = 1
    show_units = .false.
    show_lexemes = .false.
    show_tags = .false.
    formatting_mode = .false.
    paths_given = .false.
    modern = .false.
    failed = .false.
    json = .false.
    context = 0
    color = is_terminal(1) /= 0
    call get_environment_variable('NO_COLOR',status=status)
    if (status == 0) color = .false.
    query = ''
    markup = 'plain'
    allocate(config%dirs(n))
    do while (first <= n)
        arg = argument(first)
        if (generating.and.index(arg,'-j')==1.and.len(arg)>2) then
            if (arg(3:3)/='=') arg='-j='//arg(3:)
        end if
        if (index(arg,'-')==1) then
            k=index(arg,'=')
            if (k==0) k=len(arg)+1
            select case(arg(:k-1))
            case ('--markup','--call-graphs','--graph-depth','--link-format','--index','--index-title', &
                  '--reports','--jobs','-j','--defer-include','--exclude','--include','--output','-o')
                if (k<=len(arg)) then
                    value=arg(k+1:)
                    arg=arg(:k-1)
                else
                    if (first==n) call usage()
                    first=first+1
                    value=argument(first)
                end if
                if (len(value)==0) call usage()
            end select
        end if
        if (modern) then
            if (index(arg,'-')/=1) then
                call collect(arg,failed)
                paths_given=.true.
                first=first+1
                cycle
            end if
        end if
        if (formatting_mode) then
            if (format_option(arg)) then
                first = first+1
                cycle
            end if
        end if
        if (arg == 'docs') then
            command='docs'
            if (first==n) call usage(output_unit)
            first=first+1
            select case(argument(first))
            case ('-h','--help')
                call usage(output_unit)
            case ('generate')
                arg='gendoc'
            case ('check')
                arg='check-docs'
            case default
                write(error_unit,'(a)') 'flint docs: expected generate or check'
                call usage()
            end select
        end if
        select case (arg)
        case ('check-docs','gendoc')
            modern=.true.
            checking=arg=='check-docs'
            generating=arg=='gendoc'
            if (checking) command='docs check'
            if (generating) command='docs generate'
            doc_discovery=generating
            config%enabled=.true.
        case ('--arguments','--strict')
            if (.not.checking) call usage()
            if (arg=='--arguments') arguments=.true.
            if (arg=='--strict') strict=.true.
        case ('--include')
            config%enabled=.true.
            config%ndirs=config%ndirs+1
            config%dirs(config%ndirs)%value=value
        case ('--exclude')
            call omit%add(value)
        case ('--defer-include')
            if (.not.checking) call usage()
            call deferred%add(value)
        case ('--jobs','-j')
            if (.not.generating.or.verify(value,'0123456789')/=0) call usage()
            read(value,*,iostat=status) jobs
            if (status/=0) call usage()
            if (jobs<1) call usage()
        case ('--link-format')
            if (.not.generating.or.value/='html') call usage()
            graph%html=.true.
        case ('--index')
            if (.not.generating.or.index(value,'/')/=0.or.len(value)<=4) call usage()
            if (value(len(value)-3:)/='.rst') call usage()
            output%index_file=value
        case ('--index-title')
            if (.not.generating) call usage()
            output%title=value
        case ('--reports')
            if (.not.generating) call usage()
            output%reports=value
        case ('-o','--output')
            if (.not.generating) call usage()
            destination=value
        case ('--include-private')
            if (.not.generating) call usage()
            graph%include_private=.true.
        case ('--graph-depth')
            if (.not.generating) call usage()
            if (len(value)==0.or.verify(value,'0123456789')/=0) call usage()
            read(value,*,iostat=status) graph%depth
            if (status/=0) call usage()
        case ('--call-graphs')
            if (.not.generating) call usage()
            if (value/='dot'.and.value/='d2') call usage()
            graph%format=value
        case ('--markup')
            if (.not.generating) call usage()
            markup=value
            select case(markup)
            case ('plain','rst','doxygen')
            case default
                write(error_unit,'(a)') 'Unknown documentation markup: '//markup
                stop 2,quiet=.true.
            end select
        case ('index','outline','lexemes','format','tag','--outline','--lexemes')
            if (modern .or. len(query) > 0 .or. show_units .or. show_lexemes) exit
            modern = arg(1:1) /= '-'
            if (modern) command=arg
            show_units = arg == 'outline' .or. arg == '--outline'
            show_lexemes = arg == 'lexemes' .or. arg == '--lexemes'
            show_tags = arg == 'tag'
            formatting_mode = arg == 'format'
        case ('find','--find')
            if (modern .or. show_units .or. show_lexemes .or. len(query) > 0) exit
            if (arg=='find') command='find'
            if (first == n) call usage()
            select case(argument(first+1))
            case ('--help','-h')
                call usage(output_unit)
            end select
            modern = arg == 'find'
            first = first+1
            query = lower(argument(first))
            call parse_query()
        case ('--flat','--ascii')
            if (command /= 'outline') call usage()
            if (arg == '--flat') flat = .true.
            if (arg == '--ascii') ascii = .true.
            if (flat .and. ascii) call usage()
        case ('--extended')
            if (command /= 'index') call usage()
            extended = .true.
        case ('--json')
            if (command /= 'index' .and. .not. show_tags .and. (.not. modern .or. len(query) == 0)) call usage()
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
        case ('--standard','--no-standard')
            config%standard=arg=='--standard'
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
    if (config%standard) then
        do i=1,config%initial%used
            call validate_macro('<command line>',1,config%initial%items(i)%replacement,valid)
            if (.not.valid) stop 2,quiet=.true.
        end do
    end if
    if (generating.and..not.allocated(destination)) then
        write(error_unit,'(a)') 'flint docs generate: specify an output directory with -o DIR'
        call usage()
    end if
    if (first > n .and. .not. paths_given) then
        if (formatting_mode) then
            write(error_unit,'(a)') 'flint format: provide a file or directory, or use --list-rules'
            stop 2, quiet=.true.
        end if
        if (.not. modern) call usage()
        call collect('.',failed)
    end if
    do i = first, n
        call collect(argument(i),failed)
    end do
    if (failed .and. formatting_mode) stop 2, quiet=.true.
    if (formatting_mode) then
        call configure(style,config_file,omit)
        if (.not.any(style%enabled)) stop
        diagnostics=any(style%enabled(indentation:addition))
    else if (allocated(output%reports)) then
        call open_output(output%reports,'excluded-dependencies.txt',log_unit)
        call filter(omit,log_unit)
        close(log_unit)
        call open_output(output%reports,'parse.log',config%log_unit)
    else
        call filter(omit)
    end if
    if (checking.or.generating) then
        call source_directories()
        if (nfiles==0.or.failed) then
            write(error_unit,'(a)') 'flint: unable to select Fortran sources'
            stop 2,quiet=.true.
        end if
        allocate(docs(nfiles))
        if (jobs>0) call omp_set_num_threads(min(jobs,nfiles))
    end if
    allocate(results(nfiles))
    do i = 1, nfiles
        call move_alloc(files(i)%value,results(i)%path)
    end do
    ! Keep printed locations in input order; summary mode parallelizes files.
    !$omp parallel do schedule(dynamic) if(.not. (show_units .or. show_lexemes &
    !$omp     .or. formatting_mode .or. show_tags .or. len(query) > 0))
    do i = 1, nfiles
        call inspect(results(i),i)
    end do
    !$omp end parallel do
    if (allocated(output%reports)) then
        do i=1,nfiles
            if (results(i)%failed) write(config%log_unit,'(a)') 'Incomplete parse of '//results(i)%path
        end do
        close(config%log_unit)
    end if
    if (failed .or. any(results%failed)) stop 2, quiet=.true.
    if (generating) then
        call generate(docs,destination,markup,graph,output,generated)
        if (.not.generated) stop 2,quiet=.true.
        stop
    end if
    if (checking) then
        omissions=0
        do i=1,nfiles
            call check_docs(docs(i),results(i)%path,strict,arguments,omissions,deferred)
        end do
        write(error_unit,'(a,i0,a,i0,a)') 'Checked ',nfiles,' source files: ',omissions,' undocumented API entities.'
        if (omissions>0) stop 1,quiet=.true.
        stop
    end if
    if (formatting_mode) then
        if (any(results%issues)) stop 1,quiet=.true.
        if (any(results%changed) .and. .not. style%write_file) stop 1, quiet=.true.
        stop
    end if
    if (modern .and. len(query) > 0 .and. sum(results%matches) == 0) stop 1, quiet=.true.
    if (modern .and. (len(query) > 0 .or. show_units .or. show_lexemes .or. show_tags)) stop
    if (command == 'index') then
        call report_index(results%stats,config%enabled,extended,json)
        stop
    end if
    label = 'Raw source: '
    if (config%enabled) label = 'Active source: '
    print '(4(a,i0),a)', label, size(results), ' files, ', &
        sum(results%tokens), ' token fragments, ', sum(results%statements), &
        ' statements, ', sum(results%units), ' unit headers'
    if (len(query) > 0) print '(i0,a)', sum(results%matches), ' matches'
contains
    include 'completion.inc'

    ! Match documentation projects' include search order: explicit -I paths
    ! first, then selected directories (including header-only directories
    ! for gendoc). Only free-form sources enter the parallel parser.
    subroutine source_directories()
        type(string), allocatable :: dirs(:)
        character(:), allocatable :: dir
        integer :: j,h,pos,kept
        allocate(dirs(config%ndirs+nfiles))
        dirs(:config%ndirs)=config%dirs(:config%ndirs)
        sources: do j=1,nfiles
            pos=index(files(j)%value,'/',back=.true.)
            dir='.'
            if (pos>0) dir=files(j)%value(:max(1,pos-1))
            do h=1,config%ndirs
                if (dirs(h)%value==dir) cycle sources
            end do
            config%ndirs=config%ndirs+1
            dirs(config%ndirs)%value=dir
        end do sources
        call move_alloc(dirs,config%dirs)
        if (.not.generating) return
        kept=0
        do j=1,nfiles
            if (.not.source_file(files(j)%value)) cycle
            kept=kept+1
            if (kept/=j) call move_alloc(files(j)%value,files(kept)%value)
        end do
        nfiles=kept
    end subroutine

    logical function format_option(option) result(handled)
        character(*), intent(in) :: option
        character(:), allocatable :: key,item
        integer :: pos
        handled = .true.
        pos = index(option,'=')
        key = option
        if (pos > 0) key = option(:pos-1)
        select case (key)
        case ('--only','--skip','--exclude-function','--config','--explain')
            if (pos > 0) then
                item = option(pos+1:)
            else
                first = first+1
                if (first > n) call usage()
                item = argument(first)
            end if
            select case (key)
            case ('--explain')
                select case(item)
                include 'explanations.inc'
                case default
                    write(error_unit,'(a)') 'Unknown rule: '//item//'. Use --list-rules to see available rules.'
                    stop 2,quiet=.true.
                end select
                stop
            case ('--config')
                config_file=item
            case ('--only')
                call select_rules(item,style%only)
            case ('--skip')
                call select_rules(item,style%skip)
            case ('--exclude-function')
                if (len(item) == 0 .or. identifier(item) /= len(item)) call usage()
                if (.not. allocated(style%excluded)) style%excluded = ','
                style%excluded = style%excluded//lower(item)//','
            end select
            return
        end select
        select case (option)
        case ('--list-rules')
            do pos = 1,size(rules)
                print '(a)',trim(rules(pos))
            end do
            stop
        case ('--diff')
            style%diff = .true.
        case ('--write')
            style%write_file = .true.
        case ('--strict','--no-strict')
            style%strict_set=.true.
            style%strict = option == '--strict'
        case ('--do-controls','--no-do-controls')
            style%controls_set=.true.
            style%controls = option == '--do-controls'
        case default
            handled = .false.
        end select
    end function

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

    subroutine find_help(out)
        integer, intent(in) :: out
        write(out,'(a)') 'Usage: flint find NAME [OPTIONS] [PATH...]', '', &
            'Find whole identifiers or component chains in Fortran source.', &
            'Directories are searched recursively. PATH defaults to ".".', '', &
            'Examples:', &
            '  flint find temperature src/', &
            '  flint find GV%ke -C 2 src/', &
            '  flint find GV%ke -DDEBUG -I include --json src/', '', &
            'Matching ignores case, comments and strings. GV%ke also matches', &
            'gv % KE and chains split across continuation lines. Names match', &
            'by spelling, even when they refer to different declarations.', '', &
            'Output:', &
            '  -C, --context N   Show N lines before and after each match', &
            '  --json            One JSON object per match, without context', '', &
            'Source selection:', &
            '  --exclude PATH    Skip a file or directory (repeatable)', &
            '  --cpp             Search active branches only (default: all branches)', &
            '  -DNAME[=VALUE]    Define a macro and enable --cpp', &
            '  -UNAME            Undefine a macro and enable --cpp', &
            '  -I, --include DIR Search for headers in DIR and enable --cpp', &
            '  --no-standard     Allow Q exponents (--standard is the default)', '', &
            'Exit status: 0 = match, 1 = no matches, 2 = error.'
    end subroutine

    include 'help.inc'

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

    function argument(k) result(value)
        integer, intent(in) :: k
        character(:), allocatable :: value
        integer :: length
        call get_command_argument(k, length=length)
        allocate(character(length) :: value)
        call get_command_argument(k, value=value)
    end function

    subroutine inspect(info,file_index)
        integer, intent(in) :: file_index
        type(result), intent(inout) :: info
        type(macro_history) :: history
        type(semantic_source) :: view
        type(unit), allocatable :: units(:)
        type(edit), allocatable :: changes(:)
        integer :: edits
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
            if (show_tags.or.checking.or.generating.or.diagnostics) then
                call preprocess(config,info%path,text,ok,mask,history,checking.or.generating)
            else
                call preprocess(config,info%path,text,ok,mask)
            end if
            if (.not. ok) return
        end if
        allocate(lo(m), hi(m), stmt(m+1), hash(m), event(m), candidate(m))
        allocate(ends(2*m+1), kinds(2*m+1))
        k=scan_file(text,ends,.true.,mask,kinds)
        if (k < 0) then
            write(error_unit,'(a,i0)') info%path//': scanner error at byte ', -k
            return
        end if
        if (config%standard) then
            call validate_extensions(info%path,text,ends(:k),kinds(:k),.not.config%enabled,ok)
            if (.not.ok) return
        end if
        call index_lexemes(text,lo,hi,stmt,hash,event,candidate,ends(:k),kinds(:k),counts)
        info%failed = .false.
        info%tokens = counts(1)
        info%statements = counts(2)
        info%units = count(event(:counts(3)) > 0)
        if (command=='index'.or.show_units.or.formatting_mode) then
            call collect_units(text,lo,hi,stmt(:counts(2)+1),event(:counts(3)),units)
        end if
        cursor = 1
        line = 1
        start = 1
        if (checking.or.generating.or.show_tags.or.diagnostics) then
            call expand_source(info%path,text,lo,hi,hash,stmt(:counts(2)+1),history,view,ok)
            info%failed=.not.ok
            if (.not.ok) return
        end if
        if (checking.or.generating) then
            call extract(view,history,ends(:counts(4)),kinds(:counts(4)),docs(file_index),ok)
            info%failed=.not.ok
            if (.not.ok) write(error_unit,'(a)') info%path//': incomplete documentation scope'
        else if (formatting_mode) then
            if (diagnostics) call diagnose(style,info%path,text,lo,hi,stmt(:counts(2)+1),view,info%issues)
            call propose_spacing(style,info%path,text,lo,hi,hash,stmt(:counts(2)+1),candidate, &
                                 units,changes,edits,ok)
            if (.not.ok) then
                info%failed=.true.
                return
            end if
            call check_lines(style,info%path,text,ends(:counts(4)),kinds(:counts(4)),color,info%issues,changes,edits)
            info%changed=edits>0
            if (info%changed) call apply_edits(info%path,text,changes(:edits),rules,style%diff,style%write_file,ok)
            info%failed = .not. ok
        else if (command == 'index') then
            call measure(info%stats,text,kinds(:counts(4)),lo,hi,hash,stmt(:counts(2)+1),units,extended)
        else if (show_tags) then
            call tag_source(json,quoted(info%path),text,lo,hi,stmt(:counts(2)+1),view)
        else if (show_lexemes) then
            start = 0
            do j = 1, counts(4)
                k = kinds(j)
                print '(a,i0,a,i0,3a)',info%path//':',start,':',ends(j),': ', &
                    trim(kind_names(iand(k,inactive_bit-1))),trim(merge(' inactive','         ',k >= inactive_bit))
                start = ends(j)
            end do
        else if (show_units .and. modern .and. .not. flat) then
            call outline_tree(info%path,text,lo,hi,hash,stmt(:counts(2)+1),units)
        else if (show_units) then
            do k = 1,size(units)
                j=units(k)%keyword
                if (j==0) then
                    t=lo(stmt(units(k)%first)+1)+1
                    call advance_line(text,t,cursor,line,start)
                    print '(a,i0,a,i0,a)',info%path//':',line,':',t-start+1,': program (unnamed)'
                else
                    call display(info%path,text,lo(j)+1,hi(units(k)%name),cursor,line,start)
                end if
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
                        if (.not. matches_key(text,lo(t),hi(t),components(k)%value)) cycle hits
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

    subroutine outline_tree(path,text,lo,hi,hash,stmt,units)
        use syntax, only: classify, statement
        use declarations, only: spelling
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        type(unit), intent(in) :: units(:)
        type(statement), allocatable :: items(:)
        integer, allocatable :: last_child(:), lines(:), order(:)
        integer :: s, p, t, cursor, line, start, width, j, nodes, pos
        character(16) :: number
        character(:), allocatable :: branch, elbow, bar, prefix, label

        call classify(text,lo,hi,hash,stmt,units,items)
        allocate(last_child(0:ubound(items,1)),lines(ubound(items,1)),order(ubound(items,1)),source=0)
        nodes=0
        cursor = 1
        line = 1
        start = 1
        do s = 1, size(stmt)-1
            p=items(s)%scope
            if (p>=size(stmt)) then
                if (lines(p)==0) then
                    nodes=nodes+1
                    order(nodes)=p
                    call advance_line(text,lo(items(p)%code)+1,cursor,line,start)
                    lines(p)=line
                end if
            end if
            if (items(s)%name == 0 .and. items(s)%kind /= 'interface') cycle
            ! Anonymous BLOCK scopes have no node in the outline.
            do while(items(p)%kind=='block')
                p=items(p)%scope
            end do
            items(s)%scope=p
            last_child(items(s)%scope) = s
            nodes=nodes+1
            order(nodes)=s
            call advance_line(text,lo(items(s)%code)+1,cursor,line,start)
            lines(s) = line
        end do
        if (nodes==0) return
        write(number,'(i0)') line
        width = len_trim(number)
        branch = '├── '
        elbow = '└── '
        bar = '│   '
        if (ascii) then
            branch = '|-- '
            elbow = '`-- '
            bar = '|   '
        end if
        if (printed_tree) print '(a)', ''
        print '(a)', path
        printed_tree = .true.
        do pos=1,nodes
            s=order(pos)
            p = items(s)%scope
            prefix = ''
            if (p > 0) prefix = merge(elbow,branch,last_child(p) == s)
            do while (p > 0)
                if (items(p)%scope == 0) exit
                if (last_child(items(p)%scope) == p) then
                    prefix = '    '//prefix
                else
                    prefix = bar//prefix
                end if
                p = items(p)%scope
            end do
            label = trim(items(s)%kind)
            t = items(s)%name
            if (s>=size(stmt)) then
                label='program (unnamed)'
            else if (t > 0) then
                label = label//' '
                do j = t, stmt(s+1)
                    label = label//transfer(text(lo(j)+1:hi(j)),repeat(' ',hi(j)-lo(j)))
                    if (items(s)%kind /= 'interface') exit
                end do
            else if (spelling(text,lo,hi,items(s)%code) == 'abstract') then
                label = 'abstract interface'
            end if
            write(number,'(i0)') lines(s)
            print '(4a)', adjustr(number(:width)), '  ', prefix, label
        end do
    end subroutine

    subroutine advance_line(text,a,cursor,line,start)
        character, intent(in) :: text(:)
        integer, intent(in) :: a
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
    end subroutine

    subroutine display(path, text, a, b, cursor, line, start, next_match, shown, name)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: a, b
        integer, intent(inout) :: cursor, line, start
        integer, optional, intent(in) :: next_match
        integer, optional, intent(inout) :: shown
        character(*), optional, intent(in) :: name
        call advance_line(text,a,cursor,line,start)
        if (modern .and. len(query) > 0) then
            call show_match(path,text,a,b,line,start,next_match,shown,name)
        else
            print '(a,i0,a,i0,a,*(a))', path//':', line, ':', a-start+1, ': ', text(a:b)
        end if
    end subroutine
end program
