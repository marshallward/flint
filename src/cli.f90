! Command selection, file traversal and presentation.
module flint_cli
    use termination, only: exit_status
    use iso_fortran_env, only: error_unit, output_unit, int64
    use bulk_scanner, only: fixed_form
    use flint_source, only: input_file => source_file, source_fragment, name_search, name_match, source_outline, outline_entry
    use preprocessing, only: options, string, validate_macro, header_cache
    use flint_source, only: index_file, metrics
    use flint_analysis, only: analysis_file, analysis_set, analysis_request, format_plan, format_request, document
    use conditions, only: identifier
    use paths, is_source_file => source_file
    use tagging, only: tag_source, tag_options, quoted, list_features, tag_expanded
    use flint_standards, only: catalog
    use doc_checks, only: check_docs
    use rst, only: generate, doc_options
    use graphs, only: graph_options
    use formatting, only: policy, rules, select_rules, addition
    use format_output, only: finish_spacing
    use format_config, only: configure
    use omp_lib, only: omp_set_num_threads, omp_get_max_threads, omp_get_num_procs
    use index_output, only: report_index
    use navigation, only: navigate
    use macro_inventory, only: report_macros
    use iso_c_binding, only: c_int
    implicit none
    private
    public :: run_cli
    interface
        integer(c_int) function is_terminal(fd) bind(c,name='isatty')
            import c_int
            integer(c_int), value :: fd
        end function
    end interface
    type result
        character, allocatable :: snapshot(:)
        character(:), allocatable :: path
        integer(int64) :: tokens = 0, statements = 0, units = 0, matches = 0
        logical :: failed = .false., changed = .false., issues=.false.
    end type
contains
subroutine run_cli()
    type(result), allocatable :: results(:)
    type(metrics), allocatable :: stats(:)
    type(document), allocatable :: docs(:)
    type(analysis_set), target :: project
    logical :: bind_names,linked_ok,project_types,directory_input
    logical :: checking=.false., arguments=.false., strict=.false., generating=.false., generated
    character(:), allocatable :: destination
    character(:), allocatable :: markup
    integer :: omissions
    type(options) :: config
    type(header_cache), target :: cache
    type(analysis_request) :: request
    type(graph_options) :: graph
    type(doc_options) :: output
    type(policy) :: style
    type(exclusions) :: omit,deferred,roots
    type(selection) :: policy_includes
    integer :: jobs=0,log_unit,workers
    character(:), allocatable :: config_file
    logical :: valid
    type(name_search) :: search
    character(:), allocatable :: query, arg, value, label
    character(16) :: command=''
    integer :: first, n, i, k
    logical :: show_units, show_lexemes, show_tags
    type(tag_options) :: tags
    logical :: modern, failed, color, json, formatting_mode, paths_given
    logical :: flat = .false., ascii = .false., printed_tree = .false.
    logical :: extended = .false.
    logical :: navigating=.false.,inventory=.false.
    integer :: context, status
    include 'version.inc'

    n = command_argument_count()
    directory_input=.false.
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
            case ('--fixed-line-length','--markup','--call-graphs','--graph-depth','--depth','--link-format','--index', &
                  '--index-title','--std','--enable-feature','--disable-feature','--cpp-mode', &
                  '--reports','--jobs','-j','--defer-include','--exclude','--include','--output','-o','-L','--lines')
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
                call select_source(arg)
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
            if (.not.checking.and..not.(show_tags.and.arg=='--strict')) call usage()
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
        case ('--graph-depth','--depth')
            if (arg=='--graph-depth'.and..not.generating) call usage()
            if (arg=='--depth'.and.(.not.navigating.or.command=='uses')) call usage()
            if (len(value)==0.or.verify(value,'0123456789')/=0) call usage()
            read(value,*,iostat=status) graph%depth
            if (status/=0) call usage()
            if (navigating.and.graph%depth<1) call usage()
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
                call exit_status(2)
            end select
        case ('index','outline','lexemes','format','tag','--outline','--lexemes')
            if (modern .or. len(query) > 0 .or. show_units .or. show_lexemes) exit
            modern = arg(1:1) /= '-'
            if (modern) command=arg
            show_units = arg == 'outline' .or. arg == '--outline'
            show_lexemes = arg == 'lexemes' .or. arg == '--lexemes'
            show_tags = arg == 'tag'
            formatting_mode = arg == 'format'
        case ('calls','callers','extends','uses')
            command=arg
            navigating=.true.
            modern=.true.
            if (first==n) call usage()
            first=first+1
            query=lower(argument(first))
            if (query=='--help'.or.query=='-h') call usage(output_unit)
            if (len(query)==0.or.index(query,'-')==1) call usage()
        case ('macros')
            command=arg
            inventory=.true.
            modern=.true.
            if (first<n) then
                value=argument(first+1)
                if (len(value)>0.and.identifier(value)==len(value)) then
                    inquire(file=value,exist=valid)
                    if (.not.valid) then
                        query=value
                        first=first+1
                    end if
                end if
            end if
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
            query = argument(first)
            call search%compile(query,valid)
            if (.not.valid) then
                write(error_unit,'(a)') 'flint: expected an identifier or component chain such as GV%ke'
                call exit_status(2)
            end if
        case ('--flat','--ascii')
            if (show_tags.and.arg=='--ascii') then
                tags%ascii=.true.
            else
                if (command/='outline'.and..not.(navigating.and.command/='uses'.and.arg=='--ascii')) call usage()
                if (arg == '--flat') flat = .true.
                if (arg == '--ascii') ascii = .true.
            end if
            if (flat .and. ascii) call usage()
        case ('--extended')
            if (command /= 'index') call usage()
            extended = .true.
        case ('--features','--list-features','--std','--enable-feature','--disable-feature')
            if (.not.show_tags) call usage()
            tags%features=.true.
            valid=.true.
            select case(arg)
            case ('--features')
                tags%inventory=.true.
            case ('--list-features')
                tags%list_features=.true.
            case ('--std')
                call tags%profile%select_standard(value,valid)
            case default
                call tags%profile%set_feature(value,arg=='--enable-feature',valid)
            end select
            if (.not.valid) then
                write(error_unit,'(a)') 'flint tag: unknown value for '//arg//': '//value
                call exit_status(2)
            end if
        case ('--grammar')
            if (.not.show_tags) call usage()
            tags%grammar=.true.
            json=.true.
        case ('--expanded')
            if (.not.show_tags) call usage()
            config%enabled=.true.
            tags%expanded=.true.
        case ('--expressions','--tree','--types','--access','--dependencies','--unresolved')
            if (.not.show_tags) call usage()
            tags%expressions=.true.
            if (arg/='--expressions') tags%trees=.true.
            if (arg=='--dependencies'.or.arg=='--unresolved') tags%dependencies=.true.
            if (arg=='--unresolved') tags%unresolved=.true.
            if (arg=='--access'.or.tags%dependencies) tags%access=.true.
            if (arg=='--types'.or.tags%access) tags%types=.true.
        case ('--compact')
            if (.not.show_tags) call usage()
            tags%compact=.true.
        case ('-L','--lines')
            if (.not.show_tags.or.tags%first/=0) call usage()
            k=scan(value,':-')
            if (k==0) k=len(value)+1
            if (k==1.or.verify(value(:k-1),'0123456789')/=0) call usage()
            read(value(:k-1),*,iostat=status) tags%first
            if (status/=0) call usage()
            if (tags%first<1) call usage()
            tags%last=tags%first
            if (k<=len(value)) then
                if (k==len(value).or.verify(value(k+1:),'0123456789')/=0) call usage()
                read(value(k+1:),*,iostat=status) tags%last
                if (status/=0) call usage()
                if (tags%last<tags%first) call usage()
            end if
        case ('--json')
            if (command/='index'.and..not.show_tags.and.command/='find'.and..not.navigating.and..not.inventory) call usage()
            json = .true.
        case ('-C','--context')
            if (command/='find'.or.first==n) call usage()
            first = first+1
            value = argument(first)
            if (len(value) == 0 .or. verify(value,'0123456789') /= 0) call usage()
            read(value,*,iostat=status) context
            if (status /= 0) call usage()
        case ('--cpp')
            config%enabled = .true.
        case ('--cpp-mode')
            select case(value)
            case ('default','traditional','paste')
                config%cpp_mode=value
                config%enabled=.true.
            case default
                call usage()
            end select
        case ('--fixed-form','--free-form')
            config%form=arg(3:index(arg,'-form')-1)
        case ('--fixed-line-length')
            if (verify(value,'0123456789')/=0) call usage()
            read(value,*,iostat=status) config%fixed_length
            if (status/=0) call usage()
            if (config%fixed_length/=0.and.(config%fixed_length<7.or.config%fixed_length>4096)) call usage()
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
    if (tags%features.and.tags%expressions) call usage()
    if (tags%expanded.and.(tags%features.or.tags%expressions)) call usage()
    if (tags%grammar.and.(tags%features.or.tags%expanded.or.tags%dependencies)) call usage()
    if (show_tags.and.strict.and.(.not.tags%features.or.tags%list_features)) call usage()
    if (tags%list_features) then
        if (paths_given.or.first<=n.or.tags%first/=0.or.tags%inventory) call usage()
        call list_features(json,tags%profile)
        return
    end if
    if ((tags%compact.or.tags%ascii).and..not.tags%trees) call usage()
    if (inventory.and.config%enabled) call usage()
    if (config%standard) then
        do i=1,config%initial%used
            call validate_macro('<command line>',1,config%initial%items(i)%replacement,valid)
            if (.not.valid) call exit_status(2)
        end do
    end if
    if (generating.and..not.allocated(destination)) then
        write(error_unit,'(a)') 'flint docs generate: specify an output directory with -o DIR'
        call usage()
    end if
    if (first > n .and. .not. paths_given) then
        if (formatting_mode) then
            write(error_unit,'(a)') 'flint format: provide a file or directory, or use --list-rules'
            call exit_status(2)
        end if
        if (.not. modern) call usage()
        call select_source('.')
    end if
    do i = first, n
        call select_source(argument(i))
    end do
    if (failed .and. formatting_mode) call exit_status(2)
    if (formatting_mode) then
        call configure(style,config_file,omit)
        do i=1,nfiles
            if (.not.fixed_form(files(i)%value,config%form)) cycle
            write(error_unit,'(a)') files(i)%value//': fixed-form formatting is unsupported; no files changed'
            call exit_status(2)
        end do
        if (.not.any(style%enabled)) stop
    else if (allocated(output%reports)) then
        call open_output(output%reports,'excluded-dependencies.txt',log_unit)
        call filter(omit,log_unit)
        close(log_unit)
        call open_output(output%reports,'parse.log',config%log_unit)
    else
        call filter(omit)
    end if
    if (navigating.or.inventory) then
        if (failed) call exit_status(2)
        if (nfiles==0) then
            write(error_unit,'(a)') 'flint: no Fortran sources selected'
            call exit_status(1)
        end if
        if (inventory) then
            call report_macros(files(:nfiles),query,json,status)
        else
            config%cache=>cache
            cache%pinned=.true.
            call navigate(files(:nfiles),config,trim(command),query,graph%depth,ascii,json,status,roots,omit)
        end if
        call exit_status(status)
    end if
    if (command=='index') then
        ! Keep metrics contiguous. Bulk indexing needs neither semantic
        ! workspaces nor a second copy of the per-file counts for output.
        config%cache=>cache
        allocate(stats(nfiles))
        !$omp parallel do schedule(dynamic) private(valid) reduction(.or.:failed)
        do i=1,nfiles
            call index_file(files(i)%value,stats(i),valid,config,extended)
            failed=failed.or..not.valid
        end do
        !$omp end parallel do
        if (failed) call exit_status(2)
        call report_index(stats,config%enabled,extended,json)
        stop
    end if
    if (checking.or.generating) then
        call source_directories()
        if (nfiles==0.or.failed) then
            write(error_unit,'(a)') 'flint: unable to select Fortran sources'
            call exit_status(2)
        end if
        allocate(docs(nfiles))
        if (jobs>0) call omp_set_num_threads(min(jobs,nfiles))
    end if
    allocate(results(nfiles))
    do i = 1, nfiles
        call move_alloc(files(i)%value,results(i)%path)
    end do
    if (.not.style%write_file) config%cache=>cache
    request%semantic=show_tags
    request%capture_headers=checking.or.generating.or.tags%types.or.tags%expanded
    if (formatting_mode) request=format_request(style,config)
    bind_names=formatting_mode.and.request%capture_headers
    if (tags%types) then
        policy_includes%roots=roots
        policy_includes%omit=omit
    end if
    linked_ok=.false.
    project_types=tags%types.and.nfiles>0.and.(directory_input.or.nfiles>1)
    if ((bind_names.and.nfiles>1).or.project_types) then
        ! Keep source bytes and include probes, not project-wide token tables.
        cache%pinned=.true.
        config%cache=>cache
        call project%reserve(nfiles)
        workers=min(nfiles,omp_get_max_threads(),omp_get_num_procs(),6)
        !$omp parallel do schedule(dynamic) num_threads(workers)
        do i=1,nfiles
            call summarize_path(i)
        end do
        !$omp end parallel do
        if (any(results%failed)) call exit_status(2)
        call project%link(project_types,linked_ok)
        if (project_types.and..not.linked_ok) call exit_status(2)
        if (bind_names) request%capture_headers=.false.
    end if
    if (bind_names.and.nfiles>1) then
        ! Each worker owns at most one reconstructed view. Retire all
        ! iterations in input order, including failed preparations.
        !$omp parallel do ordered schedule(dynamic,1) num_threads(workers)
        do i=1,nfiles
            call format_path(i)
        end do
        !$omp end parallel do
    else
        ! Keep printed locations in input order; summary mode parallelizes files.
        !$omp parallel do schedule(dynamic) if(.not. (show_units .or. show_lexemes &
        !$omp     .or. formatting_mode .or. show_tags .or. len(query) > 0))
        do i = 1, nfiles
            call inspect(results(i),i)
        end do
        !$omp end parallel do
    end if
    if (allocated(output%reports)) then
        do i=1,nfiles
            if (results(i)%failed) write(config%log_unit,'(a)') 'Incomplete parse of '//results(i)%path
        end do
        close(config%log_unit)
    end if
    if (failed .or. any(results%failed)) call exit_status(2)
    if (generating) then
        call generate(docs,destination,markup,graph,output,generated)
        if (.not.generated) call exit_status(2)
        stop
    end if
    if (checking) then
        omissions=0
        do i=1,nfiles
            call check_docs(docs(i),results(i)%path,strict,arguments,omissions,deferred)
        end do
        write(error_unit,'(a,i0,a,i0,a)') 'Checked ',nfiles,' source files: ',omissions,' undocumented API entities.'
        if (omissions>0) call exit_status(1)
        stop
    end if
    if (formatting_mode) then
        if (any(results%issues)) call exit_status(1)
        if (any(results%changed) .and. .not. style%write_file) call exit_status(1)
        stop
    end if
    if (modern .and. len(query) > 0 .and. sum(results%matches) == 0) call exit_status(1)
    if (show_tags.and.strict.and.any(results%issues)) call exit_status(1)
    if (modern .and. (len(query) > 0 .or. show_units .or. show_lexemes .or. show_tags)) stop
    label = 'Raw source: '
    if (config%enabled) label = 'Active source: '
    print '(4(a,i0),a)', label, size(results), ' files, ', &
        sum(results%tokens), ' token fragments, ', sum(results%statements), &
        ' statements, ', sum(results%units), ' unit headers'
    if (len(query) > 0) print '(i0,a)', sum(results%matches), ' matches'
contains
    include 'completion.inc'

    subroutine select_source(path)
        character(*), intent(in) :: path
        logical :: directory
        if (navigating.or.show_tags) then
            call collect(path,failed,roots,directory)
            directory_input=directory_input.or.directory
        else
            call collect(path,failed)
        end if
    end subroutine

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
            if (.not.is_source_file(files(j)%value)) cycle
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
                    call exit_status(2)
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

    subroutine show_match(path,input,hit,next_line,shown)
        character(*), intent(in) :: path
        type(input_file), intent(in) :: input
        type(name_match), intent(in) :: hit
        integer, intent(in) :: next_line
        integer, intent(inout) :: shown
        integer :: line,column,number,last,span(2),right
        character(:), allocatable :: text
        character(*), parameter :: red = achar(27)//'[1;31m', reset = achar(27)//'[0m'

        line=hit%line()
        column=hit%column()
        if (.not.modern) then
            print '(a,i0,a,i0,2a)',path//':',line,':',column,': ',hit%text()
            return
        else if (json) then
            print '(3a,i0,a,i0,3a)', '{"path":',quoted(path),',"line":',line,',"column":',column, &
                ',"name":"',hit%spelling(),'"}'
            return
        end if
        ! Never print the next hit as context. Multiple hits on one
        ! line each retain their own column and highlighted occurrence.
        last=line+min(context,max(0,next_line-line-1))
        do number=min(line,max(line-context,shown+1)),last
            text=input%line_text(number)
            if (number /= line) then
                print '(a,i0,2a)',path//'-',number,'- ',text
            else if (color) then
                span=hit%offsets()
                right=min(len(text),column-1+span(2)-span(1))
                print '(a,i0,a,i0,6a)',path//':',line,':',column,': ', &
                    text(:column-1),red,text(column:right),reset,text(right+1:)
            else
                print '(a,i0,a,i0,2a)',path//':',line,':',column,': ',text
            end if
            shown = number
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

    ! Keep allocatable worker state local to the call. ifx 2026.0 crashes
    ! privatizing these nested components in an OpenMP loop's BLOCK.
    subroutine format_path(i)
        integer, intent(in) :: i
        type(analysis_file) :: file
        type(format_plan) :: plan
        logical :: analyzed
        call file%load(results(i)%path,analyzed,config,request,results(i)%snapshot)
        if (analyzed) call file%prepare_format(style,plan,project,i)
        !$omp ordered
        results(i)%failed=.not.analyzed
        if (analyzed) call emit_format(results(i),file,plan)
        !$omp end ordered
    end subroutine

    subroutine summarize_path(i)
        integer, intent(in) :: i
        type(analysis_file) :: file
        logical :: ok
        if (project_types) then
            call file%load(results(i)%path,ok,config,request,includes=policy_includes)
        else
            call file%load(results(i)%path,ok,config,request)
        end if
        results(i)%failed=.not.ok
        if (.not.ok) return
        call project%capture(i,file,ok,project_types,style%enabled(addition))
        call file%take_snapshot(results(i)%snapshot)
    end subroutine

    subroutine emit_format(info,file,plan)
        type(result), intent(inout) :: info
        type(analysis_file), intent(in) :: file
        type(format_plan), intent(inout) :: plan
        logical :: ok
        if (allocated(plan%failure)) then
            info%failed=.true.
            write(error_unit,'(a)') info%path//': '//plan%failure
            return
        end if
        call file%check_format(style,plan,info%path,color,info%issues)
        info%changed=plan%changes%count>0
        if (.not.info%changed) return
        call finish_spacing(style,info%path,file%source%text,plan%changes%items(:plan%changes%count),ok)
        info%failed=.not.ok
    end subroutine

    subroutine inspect_source(info)
        type(result), intent(inout) :: info
        type(input_file), target :: input
        type(source_fragment) :: part
        type(name_match) :: hit,pending
        integer :: j,span(2),shown
        logical :: ok

        call input%load(info%path,ok,config)
        info%failed=.not.ok
        if (.not.ok) return
        info%tokens=input%token_fragment_count()
        info%statements=input%statement_count()
        info%units=input%unit_header_count()
        if (show_units) then
            call show_outline(info%path,input)
            return
        else if (.not.show_lexemes) then
            if (len(query)==0) return
            shown=0
            call search%start(input)
            do while(search%next(hit))
                if (info%matches>0) call show_match(info%path,input,pending,hit%line(),shown)
                pending=hit
                info%matches=info%matches+1
            end do
            if (info%matches>0) call show_match(info%path,input,pending,input%line_count()+1,shown)
            return
        end if
        do j=1,input%fragment_count()
            part=input%fragment(j)
            span=part%offsets()
            print '(a,i0,a,i0,3a)',info%path//':',span(1),':',span(2),': ', &
                trim(part%kind()),trim(merge(' inactive','         ',part%inactive()))
        end do
    end subroutine

    subroutine inspect(info,file_index)
        integer, intent(in) :: file_index
        type(result), intent(inout) :: info
        type(analysis_file), target :: file
        type(format_plan) :: plan
        logical :: ok

        if (.not.(checking.or.generating.or.formatting_mode.or.show_tags)) then
            call inspect_source(info)
            return
        end if
        if (project_types) then
            call file%load(info%path,ok,config,request,info%snapshot,policy_includes)
        else if (tags%types) then
            call file%load(info%path,ok,config,request,includes=policy_includes)
        else
            call file%load(info%path,ok,config,request)
        end if
        info%failed=.not.ok
        if (.not.ok) return
        if (checking.or.generating) then
            call file%documentation(docs(file_index),ok)
            info%failed=.not.ok
            if (.not.ok) write(error_unit,'(a)') info%path//': incomplete documentation scope'
        else if (formatting_mode) then
            call file%prepare_format(style,plan)
            call emit_format(info,file,plan)
        else if (tags%expanded) then
            call tag_expanded(json,tags,info%path,file,config,ok)
            info%failed=.not.ok
        else if (show_tags) then
            if (project_types) then
                call project%select_file(file_index,file,ok)
                if (.not.ok) then
                    write(error_unit,'(a)') info%path//': project source changed during type analysis'
                    info%failed=.true.
                    return
                end if
            end if
            call tag_source(json,tags,info%path,file,project%imports,info%issues)
        end if
    end subroutine

    subroutine show_outline(path,input)
        character(*), intent(in) :: path
        type(input_file), target, intent(in) :: input
        type(source_outline) :: tree
        type(outline_entry) :: node,ancestor
        integer :: p,width,pos
        character(16) :: number
        character(:), allocatable :: branch, elbow, bar, prefix, label, name

        call input%outline(tree,units_only=flat.or..not.modern)
        if (tree%count()==0) return
        if (flat.or..not.modern) then
            do pos=1,tree%count()
                node=tree%entry(pos)
                if (node%is_implicit()) then
                    label='program (unnamed)'
                else
                    label=node%text()
                end if
                print '(a,i0,a,i0,2a)',path//':',node%line(),':',node%column(),': ',label
            end do
            return
        end if
        node=tree%entry(tree%count())
        write(number,'(i0)') node%line()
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
        do pos=1,tree%count()
            node=tree%entry(pos)
            p=node%parent()
            prefix = ''
            if (p > 0) prefix = merge(elbow,branch,node%is_last_child())
            do while (p > 0)
                ancestor=tree%entry(p)
                p=ancestor%parent()
                if (p==0) exit
                if (ancestor%is_last_child()) then
                    prefix = '    '//prefix
                else
                    prefix = bar//prefix
                end if
            end do
            if (node%is_implicit()) then
                label='program (unnamed)'
            else if (node%is_abstract()) then
                label = 'abstract interface'
            else
                label=trim(node%kind())
                name=node%name()
                if (len(name)>0) label=label//' '//name
            end if
            write(number,'(i0)') node%line()
            print '(4a)', adjustr(number(:width)), '  ', prefix, label
        end do
    end subroutine
end subroutine run_cli
end module flint_cli
