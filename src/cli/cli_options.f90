! Parse command words and select inputs before allocating analysis workspaces.
module command_line
    use project_names, only: names
    use flint_processor, only: processor_model, gfortran_model
    use iso_fortran_env, only: output_unit, error_unit
    use iso_c_binding, only: c_int
    use termination, only: exit_status
    use cli_arguments, only: argument
    use cli_completion, only: candidates
    use cli_help, only: usage
    use paths, only: exclusions, lower, collect, doc_discovery
    use conditions, only: identifier
    use preprocessing, only: options, validate_macro
    use macro_records, only: cpp_mode_label
    use flint_source, only: name_search
    use project_queries, only: query_calls, query_callers, query_extends, query_uses, query_label
    use format_config, only: format_option
    use format_rules, only: policy
    use report_options, only: tag_options, doc_options, markup_plain, markup_label, graph_options, graph_label, &
        graph_none, cfg_options
    implicit none
    private
    public :: cli_options, parse_cli
    integer, parameter, public :: cmd_scan=0, cmd_index=1, cmd_outline=2, cmd_lexemes=3, cmd_format=4, cmd_tag=5, &
        cmd_find=6, cmd_navigate=7, cmd_macros=8, cmd_check=9, cmd_generate=10, cmd_dependencies=11, cmd_report=12, &
        cmd_complexity=13, cmd_cfg=14, cmd_symbol=15
    character(7), parameter :: source_commands(*) = [character(7) :: 'index','outline','lexemes','format','tag']

    type cli_options
        integer :: action=cmd_scan, navigation=0
        character(:), allocatable :: query, destination, config_file,replacement
        integer :: markup=markup_plain
        type(options) :: config
        type(policy) :: style
        type(tag_options) :: tags
        type(graph_options) :: graph
        type(doc_options) :: output
        type(exclusions) :: omit, deferred, roots
        type(names) :: dependencies, explicit_files, external_modules
        character(4) :: graph_mode=''
        logical :: coupling=.false.
        logical :: whole_expression=.false.
        type(cfg_options) :: cfg
        logical :: strict_includes=.false.
        character(10) :: report=''
        logical :: unused=.false.
        character(:), allocatable :: build_dir
        type(name_search) :: search
        integer :: jobs=0, context=0
        logical :: arguments=.false., strict=.false.
        logical :: modern=.false., color=.false., json=.false., flat=.false., ascii=.false., extended=.false.
        logical :: directory_input=.false.
    end type

    interface
        integer(c_int) function is_terminal(fd) bind(c,name='isatty')
            import c_int
            integer(c_int), value :: fd
        end function
    end interface
contains
    subroutine parse_cli(cli,failed)
        type(cli_options), intent(out) :: cli
        logical, intent(out) :: failed
        logical :: paths_given, valid, integer8,real8,double8,profile_set
        ! Legacy flags select an action but retain the top-level help.
        character(16) :: command
        character(:), allocatable :: arg, value
        integer :: first, n, i, k, status
        include 'version.inc'

        command = ''
        integer8=.false.
        real8=.false.
        double8=.false.
        profile_set=.false.
        n = command_argument_count()
        if (n==0) call usage(command,output_unit)
        if (n>0) then
            if (argument(1)=='completion') then
                if (n<3) call usage(command)
                if (argument(2)/='--') call usage(command)
                call candidates(n)
                stop
            end if
        end if
        first = 1
        paths_given = .false.
        failed = .false.
        cli%color = is_terminal(1) /= 0
        call get_environment_variable('NO_COLOR',status=status)
        if (status == 0) cli%color = .false.
        cli%query = ''
        cli%build_dir=''
        allocate(cli%config%dirs(n))
        do while (first <= n)
            call next_argument()
            if (cli%modern) then
                if (index(arg,'-')/=1) then
                    call select_source(arg)
                    paths_given=.true.
                    first=first+1
                    cycle
                end if
            end if
            if (cli%action==cmd_format) then
                if (format_option(arg,first,n,cli%style,cli%config_file)) then
                    first = first+1
                    cycle
                end if
            end if
            if (.not.consume_argument()) exit
            first = first+1
        end do
        call validate_options()
        if (cli%tags%list_features) return
        if (first > n .and. .not. paths_given) then
            if (cli%action==cmd_format) then
                write(error_unit,'(a)') 'flint format: provide a file or directory, or use --list-rules'
                call exit_status(2)
            end if
            if (.not. cli%modern) call usage(command)
            call select_source('.')
        end if
        do i = first, n
            call select_source(argument(i))
        end do
    contains

        ! False leaves the current word for legacy positional path handling.
        logical function consume_argument() result(consumed)
            consumed=.false.
            if (arg == 'docs') then
                command='docs'
                if (first==n) call usage(command,output_unit)
                first=first+1
                select case(argument(first))
                case ('-h','--help')
                    call usage(command,output_unit)
                case ('generate')
                    arg='gendoc'
                case ('check')
                    arg='check-docs'
                case default
                    write(error_unit,'(a)') 'flint docs: expected generate or check'
                    call usage(command)
                end select
            end if
            select case (arg)
            case ('definition','references','inspect','rename','explain')
                command=arg
                cli%modern=.true.
                cli%action=cmd_symbol
                cli%report=arg
                if (first==n) call usage(command)
                first=first+1
                cli%query=argument(first)
                if (cli%query=='--help'.or.cli%query=='-h') call usage(command,output_unit)
                if (len(cli%query)==0.or.index(cli%query,'-')==1) call usage(command)
                if (arg=='rename') then
                    if (first==n) call usage(command)
                    first=first+1
                    value=argument(first)
                    if (len(value)<1.or.len(value)>63.or.identifier(value)/=len(value)) call usage(command)
                    if (verify(lower(value(:1)),'abcdefghijklmnopqrstuvwxyz')/=0) call usage(command)
                    cli%replacement=value
                end if
            case ('symbols','imports','effects','procedures')
                command=arg
                cli%modern=.true.
                cli%action=cmd_report
                cli%report=arg
            case ('complexity')
                command=arg
                cli%modern=.true.
                cli%action=cmd_complexity
                cli%config%enabled=.true.
            case ('dependencies','coupling')
                command=arg
                cli%coupling=arg=='coupling'
                cli%modern=.true.
                cli%action=cmd_dependencies
                cli%config%enabled=.true.
            case ('check-docs','gendoc')
                cli%modern=.true.
                cli%action=merge(cmd_check,cmd_generate,arg=='check-docs')
                if (cli%action==cmd_check) command='docs check'
                if (cli%action==cmd_generate) command='docs generate'
                doc_discovery=cli%action==cmd_generate
                cli%config%enabled=.true.
            case (source_commands(cmd_index),source_commands(cmd_outline),source_commands(cmd_lexemes), &
                  source_commands(cmd_format),source_commands(cmd_tag),'--outline','--lexemes')
                if (cli%modern .or. len(cli%query) > 0 .or. any(cli%action==[cmd_outline,cmd_lexemes])) return
                cli%modern = arg(1:1) /= '-'
                if (cli%modern) then
                    command=arg
                    cli%action=findloc(source_commands,arg,dim=1)
                else
                    cli%action=findloc(source_commands,arg(3:),dim=1)
                end if
            case (query_label(query_calls),query_label(query_callers),query_label(query_extends),query_label(query_uses), &
                  'hierarchy','cfg')
                command=arg
                cli%action=merge(cmd_cfg,cmd_navigate,arg=='cfg')
                if (arg=='cfg') cli%config%enabled=.true.
                cli%navigation=findloc(query_label,arg,dim=1)
                if (arg=='hierarchy') then
                    cli%navigation=query_callers
                    cli%report='hierarchy'
                end if
                cli%modern=.true.
                if (first==n) call usage(command)
                first=first+1
                cli%query=lower(argument(first))
                if (cli%query=='--help'.or.cli%query=='-h') call usage(command,output_unit)
                if (arg=='cfg'.and.cli%query=='--unreachable') then
                    cli%query=''
                    cli%cfg%unreachable=.true.
                else if (len(cli%query)==0.or.index(cli%query,'-')==1) then
                    call usage(command)
                end if
            case ('macros')
                command=arg
                cli%action=cmd_macros
                cli%modern=.true.
                if (first<n) then
                    value=argument(first+1)
                    if (len(value)>0.and.identifier(value)==len(value)) then
                        inquire(file=value,exist=valid)
                        if (.not.valid) then
                            cli%query=value
                            first=first+1
                        end if
                    end if
                end if
            case ('find','--find')
                if (cli%modern .or. any(cli%action==[cmd_outline,cmd_lexemes]) .or. len(cli%query) > 0) return
                if (arg=='find') command='find'
                cli%action=cmd_find
                if (first == n) call usage(command)
                select case(argument(first+1))
                case ('--help','-h')
                    call usage(command,output_unit)
                end select
                cli%modern = arg == 'find'
                first = first+1
                cli%query = argument(first)
                call cli%search%compile(cli%query,valid)
                if (.not.valid) then
                    write(error_unit,'(a)') 'flint: expected an identifier or component chain such as GV%ke'
                    call exit_status(2)
                end if
            case ('--')
                first = first+1
                return
            case ('--help','-h')
                call usage(command,output_unit)
            case ('--version')
                print '(a)', 'flint '//version
                stop
            case default
                if (index(arg,'-') /= 1) return
                if (len(arg) < 2) call usage(command)
                call apply_option()
            end select
            consumed=.true.
        end function consume_argument

        subroutine validate_options()
            if (cli%report=='rename') then
                if (cli%json.or.cli%dependencies%n>0) call usage(command)
                if (cli%style%diff.and.cli%style%write_file) call usage(command)
            end if
            if (cli%json .and. cli%context > 0) call usage(command)
            associate(cfg=>cli%cfg)
                if (cfg%candidates.and.cfg%obstacles) call usage(command)
                if ((cfg%candidates.or.cfg%obstacles.or.cfg%detailed.or.cfg%strict_ieee).and..not.cfg%vectorize) &
                    call usage(command)
                if (cfg%detailed.and.cli%graph_mode=='json') call usage(command)
                if (count([cfg%unreachable,cfg%reaching,cfg%data_deps,cfg%loop_deps,cfg%vectorize])>1) call usage(command)
                if (cfg%unreachable.or.cfg%reaching.or.cfg%data_deps.or.cfg%loop_deps.or.cfg%vectorize) then
                    if (cfg%dominators.or.cfg%loops) call usage(command)
                    if (cli%graph_mode=='dot'.and..not.cfg%data_deps) call usage(command)
                end if
            end associate
            if (len(cli%build_dir)>0.and.cli%graph_mode/='make') call usage(command)
            call configure_processor()
            if (cli%tags%features.and.cli%tags%expressions) call usage(command)
            if (cli%tags%assignments.and.(cli%tags%grammar.or.cli%tags%dependencies.or.cli%tags%compact.or. &
                cli%tags%show_kinds.or.cli%tags%access)) call usage(command)
            if (cli%tags%expanded.and.(cli%tags%features.or.cli%tags%expressions)) call usage(command)
            if (cli%tags%grammar.and.(cli%tags%features.or.cli%tags%expanded.or.cli%tags%dependencies)) call usage(command)
            if (cli%action==cmd_tag.and.cli%strict.and.(.not.cli%tags%features.or.cli%tags%list_features)) call usage(command)
            if (cli%tags%list_features) then
                if (paths_given.or.first<=n.or.cli%tags%first/=0.or.cli%tags%inventory) call usage(command)
                return
            end if
            if ((cli%tags%compact.or.cli%tags%ascii).and..not.cli%tags%trees) call usage(command)
            if (cli%action==cmd_macros.and.(cli%config%enabled.or.cli%config%openmp)) call usage(command)
            if (cli%config%standard) then
                do i=1,cli%config%initial%used
                    call validate_macro('<command line>',1,cli%config%initial%items(i)%replacement,valid)
                    if (.not.valid) call exit_status(2)
                end do
            end if
            if (cli%action==cmd_generate.and..not.allocated(cli%destination)) then
                write(error_unit,'(a)') 'flint docs generate: specify an output directory with -o DIR'
                call usage(command)
            end if
        end subroutine validate_options

        subroutine configure_processor()
            if (double8.and..not.real8) call usage(command)
            associate(model=>cli%tags%processor)
                if (integer8) then
                    model%integer_kind=8
                    model%logical_kind=8
                end if
                if (real8) then
                    model%real_kind=8
                    model%double_kind=merge(8,16,double8)
                end if
            end associate
        end subroutine configure_processor

        subroutine next_argument()
            arg = argument(first)
            if (cli%action==cmd_generate.and.index(arg,'-j')==1.and.len(arg)>2) then
                if (arg(3:3)/='=') arg='-j='//arg(3:)
            end if
            if (index(arg,'-')==1) then
                k=index(arg,'=')
                if (k==0) k=len(arg)+1
                select case(arg(:k-1))
                case ('--fixed-line-length','--markup','--call-graphs','--graph-depth','--depth','--link-format','--index', &
                      '--index-title','--source-url','--std','--enable-feature','--disable-feature','--cpp-mode', &
                      '--processor','--processor-file','--dependency','--build-dir','--external', &
                      '--reports','--jobs','-j','--defer-include','--exclude','--include','--output','-o','-L','--lines')
                    if (k<=len(arg)) then
                        value=arg(k+1:)
                        arg=arg(:k-1)
                    else
                        if (first==n) call usage(command)
                        first=first+1
                        value=argument(first)
                    end if
                    if (len(value)==0) call usage(command)
                end select
            end if
        end subroutine next_argument

        subroutine apply_option()
            if (graph_option()) return
            if (report_option()) return
            if (source_option()) return
            if (documentation_option()) return
            if (tag_option()) return
            select case (arg(:2))
            case ('-I','-D','-U')
                call macro_option()
            case default
                call usage(command)
            end select
        end subroutine apply_option

        logical function graph_option() result(handled)
            handled=.true.
            select case(arg)
            case ('--loop-deps')
                if (cli%action/=cmd_cfg.or.cli%cfg%loop_deps) call usage(command)
                cli%cfg%loop_deps=.true.
            case ('--vectorize')
                if (cli%action/=cmd_cfg.or.cli%cfg%vectorize) call usage(command)
                cli%cfg%vectorize=.true.
            case ('--strict-ieee')
                if (cli%action/=cmd_cfg.or.cli%cfg%strict_ieee) call usage(command)
                cli%cfg%strict_ieee=.true.
            case ('--candidates')
                if (cli%action/=cmd_cfg.or.cli%cfg%candidates) call usage(command)
                cli%cfg%candidates=.true.
            case ('--obstacles')
                if (cli%action/=cmd_cfg.or.cli%cfg%obstacles) call usage(command)
                cli%cfg%obstacles=.true.
            case ('--detailed')
                if (cli%action/=cmd_cfg.or.cli%cfg%detailed) call usage(command)
                cli%cfg%detailed=.true.
            case ('--data-deps')
                if (cli%action/=cmd_cfg.or.cli%cfg%data_deps) call usage(command)
                cli%cfg%data_deps=.true.
            case ('--reaching')
                if (cli%action/=cmd_cfg.or.cli%cfg%reaching) call usage(command)
                cli%cfg%reaching=.true.
            case ('--loops')
                if (cli%action/=cmd_cfg.or.cli%cfg%loops) call usage(command)
                cli%cfg%loops=.true.
            case ('--dominators')
                if (cli%action/=cmd_cfg.or.cli%cfg%dominators) call usage(command)
                cli%cfg%dominators=.true.
            case ('--unreachable')
                if (cli%action/=cmd_cfg.or.cli%cfg%unreachable) call usage(command)
                cli%cfg%unreachable=.true.
            case ('--make','--dot')
                if (cli%action==cmd_cfg) then
                    if (arg/='--dot') call usage(command)
                else if (cli%action/=cmd_dependencies.or.cli%coupling) then
                    call usage(command)
                end if
                if (cli%graph_mode/='') call usage(command)
                cli%graph_mode=arg(3:)
            case ('--external')
                if (cli%action/=cmd_dependencies.or.identifier(value)/=len(value)) call usage(command)
                call cli%external_modules%add(lower(value))
            case ('--build-dir')
                if (cli%action/=cmd_dependencies.or.cli%coupling.or.len(cli%build_dir)>0) call usage(command)
                cli%build_dir=value
                cli%config%ndirs=cli%config%ndirs+1
                cli%config%dirs(cli%config%ndirs)%value=value
            case default
                handled=.false.
            end select
        end function graph_option

        logical function report_option() result(handled)
            handled=.true.
            select case(arg)
            case ('--whole')
                if (cli%report/='explain') call usage(command)
                cli%whole_expression=.true.
            case ('--diff','--write')
                if (cli%report/='rename') call usage(command)
                if (arg=='--diff') cli%style%diff=.true.
                if (arg=='--write') cli%style%write_file=.true.
            case ('--unused')
                if (cli%unused.or.(cli%report/='imports'.and.cli%report/='procedures')) call usage(command)
                cli%unused=.true.
            case ('--unused-arguments')
                if (cli%unused.or.cli%report/='procedures') call usage(command)
                cli%report='arguments'
            case ('--arguments','--strict')
                if (cli%action/=cmd_check.and..not.((cli%action==cmd_tag.or.cli%coupling).and.arg=='--strict')) &
                    call usage(command)
                if (arg=='--arguments') cli%arguments=.true.
                if (arg=='--strict') cli%strict=.true.
            case ('--flat','--ascii')
                if (cli%action==cmd_tag.and.arg=='--ascii') then
                    cli%tags%ascii=.true.
                else
                    if (.not.cli%modern) call usage(command)
                    if (cli%action/=cmd_outline) then
                        if (cli%action/=cmd_navigate.or.cli%navigation==query_uses.or.arg/='--ascii') call usage(command)
                    end if
                    if (arg == '--flat') cli%flat = .true.
                    if (arg == '--ascii') cli%ascii = .true.
                end if
                if (cli%flat .and. cli%ascii) call usage(command)
            case ('--extended')
                if (cli%action /= cmd_index) call usage(command)
                cli%extended = .true.
            case ('--json')
                if (cli%action==cmd_dependencies.or.cli%action==cmd_cfg) then
                    if (cli%graph_mode/='') call usage(command)
                    cli%graph_mode='json'
                else
                    if (.not.cli%modern.or..not.any(cli%action==[cmd_index,cmd_tag,cmd_find,cmd_navigate,cmd_macros, &
                        cmd_report,cmd_complexity,cmd_symbol])) call usage(command)
                    cli%json = .true.
                end if
            case ('-C','--context')
                if (.not.cli%modern.or.cli%action/=cmd_find.or.first==n) call usage(command)
                first = first+1
                value = argument(first)
                if (len(value) == 0 .or. verify(value,'0123456789') /= 0) call usage(command)
                read(value,*,iostat=status) cli%context
                if (status /= 0) call usage(command)
            case default
                handled=.false.
            end select
        end function report_option

        logical function documentation_option() result(handled)
            handled = .true.
            select case (arg)
            case ('--jobs','-j')
                if (cli%action/=cmd_generate.or.verify(value,'0123456789')/=0) call usage(command)
                read(value,*,iostat=status) cli%jobs
                if (status/=0) call usage(command)
                if (cli%jobs<1) call usage(command)
            case ('--module-links')
                if (cli%action/=cmd_generate) call usage(command)
                cli%output%module_links=.true.
            case ('--source-url')
                if (cli%action/=cmd_generate.or.index(value,'{path}')==0) call usage(command)
                if (scan(value,' <>`'//achar(10)//achar(13))/=0) call usage(command)
                cli%output%source_url=value
            case ('--link-format')
                if (cli%action/=cmd_generate.or.value/='html') call usage(command)
                cli%graph%html=.true.
            case ('--index')
                if (cli%action/=cmd_generate.or.index(value,'/')/=0.or.len(value)<=4) call usage(command)
                if (value(len(value)-3:)/='.rst') call usage(command)
                cli%output%index_file=value
            case ('--index-title')
                if (cli%action/=cmd_generate) call usage(command)
                cli%output%title=value
            case ('--reports')
                if (cli%action/=cmd_generate) call usage(command)
                cli%output%reports=value
            case ('-o','--output')
                if (cli%action/=cmd_generate) call usage(command)
                cli%destination=value
            case ('--include-private')
                if (cli%action/=cmd_generate) call usage(command)
                cli%graph%include_private=.true.
            case ('--graph-depth','--depth')
                if (arg=='--graph-depth'.and.cli%action/=cmd_generate) call usage(command)
                if (arg=='--depth'.and.(cli%action/=cmd_navigate.or.cli%navigation==query_uses)) call usage(command)
                if (len(value)==0.or.verify(value,'0123456789')/=0) call usage(command)
                read(value,*,iostat=status) cli%graph%depth
                if (status/=0) call usage(command)
                if (cli%action==cmd_navigate.and.cli%graph%depth<1) call usage(command)
            case ('--call-graphs')
                if (cli%action/=cmd_generate) call usage(command)
                cli%graph%format=findloc(graph_label,value,dim=1)
                if (cli%graph%format==graph_none) call usage(command)
            case ('--markup')
                if (cli%action/=cmd_generate) call usage(command)
                cli%markup=findloc(markup_label,value,dim=1)
                if (cli%markup==0) then
                    write(error_unit,'(a)') 'Unknown documentation markup: '//value
                    call exit_status(2)
                end if
            case default
                handled = .false.
            end select
        end function documentation_option

        logical function tag_option() result(handled)
            character(:), allocatable :: message
            handled = cli%action==cmd_tag
            if (cli%report=='explain') then
                select case(arg)
                case ('--processor','--processor-file','-fdefault-integer-8','--default-integer-8', &
                      '-fdefault-real-8','--default-real-8','-fdefault-double-8','--default-double-8')
                    handled=.true.
                end select
            end if
            if (.not.handled) return
            select case (arg)
            case ('--processor','--processor-file')
                if (profile_set) call usage(command)
                profile_set=.true.
                if (arg=='--processor-file') then
                    call cli%tags%processor%load(value,valid,message)
                    if (.not.valid) then
                        write(error_unit,'(a)') 'flint '//trim(command)//': '//message
                        call exit_status(2)
                    end if
                else
                    select case(value)
                    case('standard')
                        cli%tags%processor=processor_model()
                    case('gfortran')
                        cli%tags%processor=gfortran_model
                    case default
                        write(error_unit,'(a)') 'flint '//trim(command)//': unknown processor: '//value
                        call exit_status(2)
                    end select
                end if
            case ('-fdefault-integer-8','--default-integer-8')
                integer8=.true.
            case ('-fdefault-real-8','--default-real-8')
                real8=.true.
            case ('-fdefault-double-8','--default-double-8')
                double8=.true.
            case ('--kind-values','--assignments')
                if (arg=='--kind-values') cli%tags%show_kinds=.true.
                if (arg=='--assignments') cli%tags%assignments=.true.
                cli%tags%expressions=.true.
                cli%tags%trees=.true.
                cli%tags%types=.true.
                cli%json=.true.
            case ('--features','--list-features','--std','--enable-feature','--disable-feature')
                cli%tags%features=.true.
                valid=.true.
                select case(arg)
                case ('--features')
                    cli%tags%inventory=.true.
                case ('--list-features')
                    cli%tags%list_features=.true.
                case ('--std')
                    call cli%tags%profile%select_standard(value,valid)
                case default
                    call cli%tags%profile%set_feature(value,arg=='--enable-feature',valid)
                end select
                if (.not.valid) then
                    write(error_unit,'(a)') 'flint tag: unknown value for '//arg//': '//value
                    call exit_status(2)
                end if
            case ('--grammar')
                cli%tags%grammar=.true.
                cli%json=.true.
            case ('--expanded')
                cli%config%enabled=.true.
                cli%tags%expanded=.true.
            case ('--expressions','--tree','--types','--access','--dependencies','--unresolved')
                cli%tags%expressions=.true.
                if (arg/='--expressions') cli%tags%trees=.true.
                if (arg=='--dependencies'.or.arg=='--unresolved') cli%tags%dependencies=.true.
                if (arg=='--unresolved') cli%tags%unresolved=.true.
                if (arg=='--access'.or.cli%tags%dependencies) cli%tags%access=.true.
                if (arg=='--types'.or.cli%tags%access) cli%tags%types=.true.
            case ('--compact')
                cli%tags%compact=.true.
            case ('-L','--lines')
                if (cli%tags%first/=0) call usage(command)
                k=scan(value,':-')
                if (k==0) k=len(value)+1
                if (k==1.or.verify(value(:k-1),'0123456789')/=0) call usage(command)
                read(value(:k-1),*,iostat=status) cli%tags%first
                if (status/=0) call usage(command)
                if (cli%tags%first<1) call usage(command)
                cli%tags%last=cli%tags%first
                if (k<=len(value)) then
                    if (k==len(value).or.verify(value(k+1:),'0123456789')/=0) call usage(command)
                    read(value(k+1:),*,iostat=status) cli%tags%last
                    if (status/=0) call usage(command)
                    if (cli%tags%last<cli%tags%first) call usage(command)
                end if
            case default
                handled = .false.
            end select
        end function tag_option

        logical function source_option() result(handled)
            handled = .true.
            select case (arg)
            case ('--include')
                cli%config%enabled=.true.
                cli%config%ndirs=cli%config%ndirs+1
                cli%config%dirs(cli%config%ndirs)%value=value
            case ('--strict-includes')
                if (cli%action==cmd_macros) call usage(command)
                cli%strict_includes=.true.
            case ('--exclude')
                call cli%omit%add(value)
            case ('--dependency')
                if (.not.any(cli%action==[cmd_tag,cmd_navigate,cmd_report,cmd_symbol])) call usage(command)
                call cli%dependencies%add(value)
                if (cli%action==cmd_tag) then
                    cli%tags%expressions=.true.
                    cli%tags%trees=.true.
                    cli%tags%types=.true.
                end if
            case ('--defer-include')
                if (cli%action/=cmd_check) call usage(command)
                call cli%deferred%add(value)
            case ('--cpp')
                cli%config%enabled = .true.
            case ('--openmp')
                cli%config%openmp = .true.
            case ('--cpp-mode')
                if (.not.any(cpp_mode_label==value)) call usage(command)
                cli%config%cpp_mode=value
                cli%config%enabled=.true.
            case ('--fixed-form','--free-form')
                cli%config%form=arg(3:index(arg,'-form')-1)
            case ('--fixed-line-length')
                if (verify(value,'0123456789')/=0) call usage(command)
                read(value,*,iostat=status) cli%config%fixed_length
                if (status/=0) call usage(command)
                if (cli%config%fixed_length/=0.and.(cli%config%fixed_length<7.or.cli%config%fixed_length>4096)) &
                    call usage(command)
            case ('--standard','--no-standard')
                cli%config%standard=arg=='--standard'
            case default
                handled = .false.
            end select
        end function source_option

        subroutine macro_option()
            cli%config%enabled = .true.
            value = arg(3:)
            if (len(value) == 0) then
                first = first+1
                if (first > n) call usage(command)
                value = argument(first)
            end if
            if (len(value) == 0) call usage(command)
            k = identifier(value)
            select case (arg(:2))
            case ('-I')
                cli%config%ndirs = cli%config%ndirs+1
                cli%config%dirs(cli%config%ndirs)%value = value
            case ('-D')
                if (k == 0) call usage(command)
                if (k == len(value)) then
                    call cli%config%initial%define(value,'1')
                else
                    if (value(k+1:k+1) /= '=') call usage(command)
                    call cli%config%initial%define(value(:k),' '//value(k+2:))
                end if
            case ('-U')
                if (k /= len(value)) call usage(command)
                call cli%config%initial%undefine(value)
            case default
                call usage(command)
            end select
        end subroutine macro_option

        subroutine select_source(path)
            character(*), intent(in) :: path
            logical :: directory
            if (any(cli%action==[cmd_navigate,cmd_tag,cmd_report,cmd_symbol])) then
                call collect(path,failed,cli%roots,directory)
                if (.not.directory) call cli%explicit_files%add(path)
                cli%directory_input=cli%directory_input.or.directory
            else
                call collect(path,failed)
            end if
        end subroutine
    end subroutine parse_cli
end module command_line
