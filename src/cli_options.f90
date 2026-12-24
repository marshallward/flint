! Parse command words and select inputs before allocating analysis workspaces.
module command_line
    use iso_fortran_env, only: output_unit, error_unit
    use iso_c_binding, only: c_int
    use termination, only: exit_status
    use cli_help, only: argument, candidates, usage
    use paths, only: exclusions, lower, collect, doc_discovery
    use conditions, only: identifier
    use preprocessing, only: options, validate_macro
    use flint_source, only: name_search
    use format_config, only: format_option
    use formatting, only: policy
    use tag_reports, only: tag_options
    use rst, only: doc_options
    use graphs, only: graph_options
    implicit none
    private
    public :: cli_options, parse_cli

    type cli_options
        character(16) :: command=''
        character(:), allocatable :: query, destination, markup, config_file
        type(options) :: config
        type(policy) :: style
        type(tag_options) :: tags
        type(graph_options) :: graph
        type(doc_options) :: output
        type(exclusions) :: omit, deferred, roots
        type(name_search) :: search
        integer :: jobs=0, context=0
        logical :: checking=.false., generating=.false., arguments=.false., strict=.false.
        logical :: show_units=.false., show_lexemes=.false., show_tags=.false., formatting_mode=.false.
        logical :: modern=.false., color=.false., json=.false., flat=.false., ascii=.false., extended=.false.
        logical :: navigating=.false., inventory=.false., directory_input=.false.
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
        logical :: paths_given, valid
        character(:), allocatable :: arg, value
        integer :: first, n, i, k, status
        include 'version.inc'

        n = command_argument_count()
        if (n==0) call usage(cli%command,output_unit)
        if (n>0) then
            if (argument(1)=='completion') then
                if (n<3) call usage(cli%command)
                if (argument(2)/='--') call usage(cli%command)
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
        cli%markup = 'plain'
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
            if (cli%formatting_mode) then
                if (format_option(arg,first,n,cli%style,cli%config_file)) then
                    first = first+1
                    cycle
                end if
            end if
            if (arg == 'docs') then
                cli%command='docs'
                if (first==n) call usage(cli%command,output_unit)
                first=first+1
                select case(argument(first))
                case ('-h','--help')
                    call usage(cli%command,output_unit)
                case ('generate')
                    arg='gendoc'
                case ('check')
                    arg='check-docs'
                case default
                    write(error_unit,'(a)') 'flint docs: expected generate or check'
                    call usage(cli%command)
                end select
            end if
            select case (arg)
            case ('check-docs','gendoc')
                cli%modern=.true.
                cli%checking=arg=='check-docs'
                cli%generating=arg=='gendoc'
                if (cli%checking) cli%command='docs check'
                if (cli%generating) cli%command='docs generate'
                doc_discovery=cli%generating
                cli%config%enabled=.true.
            case ('--arguments','--strict')
                if (.not.cli%checking.and..not.(cli%show_tags.and.arg=='--strict')) call usage(cli%command)
                if (arg=='--arguments') cli%arguments=.true.
                if (arg=='--strict') cli%strict=.true.
            case ('--include')
                cli%config%enabled=.true.
                cli%config%ndirs=cli%config%ndirs+1
                cli%config%dirs(cli%config%ndirs)%value=value
            case ('--exclude')
                call cli%omit%add(value)
            case ('--defer-include')
                if (.not.cli%checking) call usage(cli%command)
                call cli%deferred%add(value)
            case ('index','outline','lexemes','format','tag','--outline','--lexemes')
                if (cli%modern .or. len(cli%query) > 0 .or. cli%show_units .or. cli%show_lexemes) exit
                cli%modern = arg(1:1) /= '-'
                if (cli%modern) cli%command=arg
                cli%show_units = arg == 'outline' .or. arg == '--outline'
                cli%show_lexemes = arg == 'lexemes' .or. arg == '--lexemes'
                cli%show_tags = arg == 'tag'
                cli%formatting_mode = arg == 'format'
            case ('calls','callers','extends','uses')
                cli%command=arg
                cli%navigating=.true.
                cli%modern=.true.
                if (first==n) call usage(cli%command)
                first=first+1
                cli%query=lower(argument(first))
                if (cli%query=='--help'.or.cli%query=='-h') call usage(cli%command,output_unit)
                if (len(cli%query)==0.or.index(cli%query,'-')==1) call usage(cli%command)
            case ('macros')
                cli%command=arg
                cli%inventory=.true.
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
                if (cli%modern .or. cli%show_units .or. cli%show_lexemes .or. len(cli%query) > 0) exit
                if (arg=='find') cli%command='find'
                if (first == n) call usage(cli%command)
                select case(argument(first+1))
                case ('--help','-h')
                    call usage(cli%command,output_unit)
                end select
                cli%modern = arg == 'find'
                first = first+1
                cli%query = argument(first)
                call cli%search%compile(cli%query,valid)
                if (.not.valid) then
                    write(error_unit,'(a)') 'flint: expected an identifier or component chain such as GV%ke'
                    call exit_status(2)
                end if
            case ('--flat','--ascii')
                if (cli%show_tags.and.arg=='--ascii') then
                    cli%tags%ascii=.true.
                else
                    if (cli%command/='outline'.and..not.(cli%navigating.and.cli%command/='uses' &
                        .and.arg=='--ascii')) call usage(cli%command)
                    if (arg == '--flat') cli%flat = .true.
                    if (arg == '--ascii') cli%ascii = .true.
                end if
                if (cli%flat .and. cli%ascii) call usage(cli%command)
            case ('--extended')
                if (cli%command /= 'index') call usage(cli%command)
                cli%extended = .true.
            case ('--json')
                if (cli%command/='index'.and..not.cli%show_tags.and.cli%command/='find'.and..not.cli%navigating &
                    .and..not.cli%inventory) call usage(cli%command)
                cli%json = .true.
            case ('-C','--context')
                if (cli%command/='find'.or.first==n) call usage(cli%command)
                first = first+1
                value = argument(first)
                if (len(value) == 0 .or. verify(value,'0123456789') /= 0) call usage(cli%command)
                read(value,*,iostat=status) cli%context
                if (status /= 0) call usage(cli%command)
            case ('--')
                first = first+1
                exit
            case ('--help','-h')
                call usage(cli%command,output_unit)
            case ('--version')
                print '(a)', 'flint '//version
                stop
            case default
                if (index(arg,'-') /= 1) exit
                if (len(arg) < 2) call usage(cli%command)
                call apply_option()
            end select
            first = first+1
        end do
        if (cli%json .and. cli%context > 0) call usage(cli%command)
        if (cli%tags%features.and.cli%tags%expressions) call usage(cli%command)
        if (cli%tags%expanded.and.(cli%tags%features.or.cli%tags%expressions)) call usage(cli%command)
        if (cli%tags%grammar.and.(cli%tags%features.or.cli%tags%expanded.or.cli%tags%dependencies)) call usage(cli%command)
        if (cli%show_tags.and.cli%strict.and.(.not.cli%tags%features.or.cli%tags%list_features)) call usage(cli%command)
        if (cli%tags%list_features) then
            if (paths_given.or.first<=n.or.cli%tags%first/=0.or.cli%tags%inventory) call usage(cli%command)
            return
        end if
        if ((cli%tags%compact.or.cli%tags%ascii).and..not.cli%tags%trees) call usage(cli%command)
        if (cli%inventory.and.cli%config%enabled) call usage(cli%command)
        if (cli%config%standard) then
            do i=1,cli%config%initial%used
                call validate_macro('<command line>',1,cli%config%initial%items(i)%replacement,valid)
                if (.not.valid) call exit_status(2)
            end do
        end if
        if (cli%generating.and..not.allocated(cli%destination)) then
            write(error_unit,'(a)') 'flint docs generate: specify an output directory with -o DIR'
            call usage(cli%command)
        end if
        if (first > n .and. .not. paths_given) then
            if (cli%formatting_mode) then
                write(error_unit,'(a)') 'flint format: provide a file or directory, or use --list-rules'
                call exit_status(2)
            end if
            if (.not. cli%modern) call usage(cli%command)
            call select_source('.')
        end if
        do i = first, n
            call select_source(argument(i))
        end do
    contains

        subroutine next_argument()
            arg = argument(first)
            if (cli%generating.and.index(arg,'-j')==1.and.len(arg)>2) then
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
                        if (first==n) call usage(cli%command)
                        first=first+1
                        value=argument(first)
                    end if
                    if (len(value)==0) call usage(cli%command)
                end select
            end if
        end subroutine next_argument

        subroutine apply_option()
            if (source_option()) return
            if (documentation_option()) return
            if (tag_option()) return
            select case (arg(:2))
            case ('-I','-D','-U')
                call macro_option()
            case default
                call usage(cli%command)
            end select
        end subroutine apply_option

        logical function documentation_option() result(handled)
            handled = .true.
            select case (arg)
            case ('--jobs','-j')
                if (.not.cli%generating.or.verify(value,'0123456789')/=0) call usage(cli%command)
                read(value,*,iostat=status) cli%jobs
                if (status/=0) call usage(cli%command)
                if (cli%jobs<1) call usage(cli%command)
            case ('--link-format')
                if (.not.cli%generating.or.value/='html') call usage(cli%command)
                cli%graph%html=.true.
            case ('--index')
                if (.not.cli%generating.or.index(value,'/')/=0.or.len(value)<=4) call usage(cli%command)
                if (value(len(value)-3:)/='.rst') call usage(cli%command)
                cli%output%index_file=value
            case ('--index-title')
                if (.not.cli%generating) call usage(cli%command)
                cli%output%title=value
            case ('--reports')
                if (.not.cli%generating) call usage(cli%command)
                cli%output%reports=value
            case ('-o','--output')
                if (.not.cli%generating) call usage(cli%command)
                cli%destination=value
            case ('--include-private')
                if (.not.cli%generating) call usage(cli%command)
                cli%graph%include_private=.true.
            case ('--graph-depth','--depth')
                if (arg=='--graph-depth'.and..not.cli%generating) call usage(cli%command)
                if (arg=='--depth'.and.(.not.cli%navigating.or.cli%command=='uses')) call usage(cli%command)
                if (len(value)==0.or.verify(value,'0123456789')/=0) call usage(cli%command)
                read(value,*,iostat=status) cli%graph%depth
                if (status/=0) call usage(cli%command)
                if (cli%navigating.and.cli%graph%depth<1) call usage(cli%command)
            case ('--call-graphs')
                if (.not.cli%generating) call usage(cli%command)
                if (value/='dot'.and.value/='d2') call usage(cli%command)
                cli%graph%format=value
            case ('--markup')
                if (.not.cli%generating) call usage(cli%command)
                cli%markup=value
                select case(cli%markup)
                case ('plain','rst','doxygen')
                case default
                    write(error_unit,'(a)') 'Unknown documentation markup: '//cli%markup
                    call exit_status(2)
                end select
            case default
                handled = .false.
            end select
        end function documentation_option

        logical function tag_option() result(handled)
            handled = cli%show_tags
            if (.not.handled) return
            select case (arg)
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
                if (cli%tags%first/=0) call usage(cli%command)
                k=scan(value,':-')
                if (k==0) k=len(value)+1
                if (k==1.or.verify(value(:k-1),'0123456789')/=0) call usage(cli%command)
                read(value(:k-1),*,iostat=status) cli%tags%first
                if (status/=0) call usage(cli%command)
                if (cli%tags%first<1) call usage(cli%command)
                cli%tags%last=cli%tags%first
                if (k<=len(value)) then
                    if (k==len(value).or.verify(value(k+1:),'0123456789')/=0) call usage(cli%command)
                    read(value(k+1:),*,iostat=status) cli%tags%last
                    if (status/=0) call usage(cli%command)
                    if (cli%tags%last<cli%tags%first) call usage(cli%command)
                end if
            case default
                handled = .false.
            end select
        end function tag_option

        logical function source_option() result(handled)
            handled = .true.
            select case (arg)
            case ('--cpp')
                cli%config%enabled = .true.
            case ('--cpp-mode')
                select case(value)
                case ('default','traditional','paste')
                    cli%config%cpp_mode=value
                    cli%config%enabled=.true.
                case default
                    call usage(cli%command)
                end select
            case ('--fixed-form','--free-form')
                cli%config%form=arg(3:index(arg,'-form')-1)
            case ('--fixed-line-length')
                if (verify(value,'0123456789')/=0) call usage(cli%command)
                read(value,*,iostat=status) cli%config%fixed_length
                if (status/=0) call usage(cli%command)
                if (cli%config%fixed_length/=0.and.(cli%config%fixed_length<7.or.cli%config%fixed_length>4096)) &
                    call usage(cli%command)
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
                if (first > n) call usage(cli%command)
                value = argument(first)
            end if
            if (len(value) == 0) call usage(cli%command)
            k = identifier(value)
            select case (arg(:2))
            case ('-I')
                cli%config%ndirs = cli%config%ndirs+1
                cli%config%dirs(cli%config%ndirs)%value = value
            case ('-D')
                if (k == 0) call usage(cli%command)
                if (k == len(value)) then
                    call cli%config%initial%define(value,'1')
                else
                    if (value(k+1:k+1) /= '=') call usage(cli%command)
                    call cli%config%initial%define(value(:k),' '//value(k+2:))
                end if
            case ('-U')
                if (k /= len(value)) call usage(cli%command)
                call cli%config%initial%undefine(value)
            case default
                call usage(cli%command)
            end select
        end subroutine macro_option

        subroutine select_source(path)
            character(*), intent(in) :: path
            logical :: directory
            if (cli%navigating.or.cli%show_tags) then
                call collect(path,failed,cli%roots,directory)
                cli%directory_input=cli%directory_input.or.directory
            else
                call collect(path,failed)
            end if
        end subroutine
    end subroutine parse_cli
end module command_line
