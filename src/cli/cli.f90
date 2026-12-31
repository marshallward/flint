! Execute a validated command. Analysis and output workspaces live for one invocation.
module flint_cli
    use command_line, only: cli_options, parse_cli, cmd_index, cmd_outline, cmd_lexemes, cmd_format, cmd_tag, &
        cmd_navigate, cmd_macros, cmd_check, cmd_generate, cmd_dependencies, cmd_report, cmd_complexity, cmd_cfg
    use cfg_command, only: report_cfg
    use complexity_output, only: report_complexity
    use semantic_reports, only: report_semantics
    use build_dependencies, only: build_unit, collect_dependencies, coupling_node
    use dependency_output, only: report_dependencies, report_coupling
    use termination, only: exit_status
    use iso_fortran_env, only: error_unit, int64
    use bulk_scanner, only: fixed_form
    use flint_source, only: input_file => source_file, source_fragment, name_match, index_file, metrics
    use preprocessing, only: header_cache
    use flint_analysis, only: analysis_file, analysis_set, analysis_request, format_plan, format_request, document
    use paths, only: files, nfiles, selection, filter, open_output, discover_headers, add_dependencies, canonical
    use tagging, only: tag_source, list_features, tag_expanded
    use source_output, only: show_match, show_outline
    use doc_checks, only: check_docs
    use rst, only: generate
    use format_rules, only: addition
    use format_output, only: finish_spacing
    use format_config, only: configure
    use omp_lib, only: omp_set_num_threads, omp_get_max_threads, omp_get_num_procs
    use index_output, only: report_index
    use navigation, only: navigate
    use command_line, only: cmd_symbol
    use symbol_queries, only: query_symbols
    use macro_inventory, only: report_macros
    implicit none
    private
    public :: run_cli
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
        type(build_unit), allocatable :: units(:)
        type(coupling_node), allocatable :: nodes(:)
        type(document), allocatable :: docs(:)
        type(analysis_set), target :: project
        logical :: bind_names,linked_ok,project_types,summary_failed,typed,references
        type(cli_options) :: cli
        logical :: generated, valid, failed, printed_tree
        character(:), allocatable :: label
        integer :: i, log_unit, workers, status, omissions, inputs
        type(header_cache), target :: cache
        type(analysis_request) :: request
        type(selection) :: policy_includes

        call parse_cli(cli,failed)
        printed_tree = .false.
        if (cli%tags%list_features) then
            call list_features(cli%json,cli%tags%profile)
            return
        end if
        if (failed .and. cli%action==cmd_format) call exit_status(2)
        if (cli%action==cmd_format) then
            call configure(cli%style,cli%config_file,cli%omit)
            do i=1,nfiles
                if (.not.fixed_form(files(i)%value,cli%config%form)) cycle
                write(error_unit,'(a)') files(i)%value//': fixed-form formatting is unsupported; no files changed'
                call exit_status(2)
            end do
            if (.not.any(cli%style%enabled)) stop
        else if (allocated(cli%output%reports)) then
            call open_output(cli%output%reports,'excluded-dependencies.txt',log_unit)
            call filter(cli%omit,log_unit)
            close(log_unit)
            call open_output(cli%output%reports,'parse.log',cli%config%log_unit)
        else
            call filter(cli%omit)
        end if
        if (any(cli%action==[cmd_check,cmd_generate])) then
            if (nfiles==0.or.failed) then
                write(error_unit,'(a)') 'flint: unable to select Fortran sources'
                call exit_status(2)
            end if
            allocate(docs(nfiles))
            if (cli%jobs>0) call omp_set_num_threads(min(cli%jobs,nfiles))
        end if
        ! Only linking and navigation consume the suffix of dependency
        ! files. All output workspaces are sized by the primary count.
        call add_dependencies(cli%dependencies,cli%explicit_files,cli%roots,cli%omit,inputs,failed)
        if (cli%dependencies%n>0.and.failed) call exit_status(2)
        if (.not.cli%strict_includes) call discover_headers(cli%config,cli%omit,any(cli%action==[cmd_check,cmd_generate]))
        if (any(cli%action==[cmd_navigate,cmd_macros,cmd_dependencies,cmd_complexity,cmd_cfg,cmd_symbol])) then
            if (failed) call exit_status(2)
            if (nfiles==0) then
                write(error_unit,'(a)') 'flint: no Fortran sources selected'
                call exit_status(1)
            end if
            if (cli%action==cmd_cfg) then
                cli%config%cache=>cache
                call report_cfg(files(:nfiles),cli%config,cli%query,cli%graph_mode,cli%cfg,status)
                call exit_status(status)
            else if (cli%action==cmd_complexity) then
                cli%config%cache=>cache
                call report_complexity(files(:nfiles),cli%config,cli%json,valid)
                if (.not.valid) call exit_status(2)
                return
            else if (cli%action==cmd_dependencies) then
                cli%config%cache=>cache
                if (cli%coupling) then
                    call collect_dependencies(files(:nfiles),cli%config,cli%external_modules,units,valid,nodes,cli%strict)
                    if (valid) call report_coupling(nodes,cli%graph_mode=='json')
                else
                    call collect_dependencies(files(:nfiles),cli%config,cli%external_modules,units,valid)
                    if (valid) call report_dependencies(units,cli%graph_mode,cli%build_dir,valid)
                end if
                if (.not.valid) call exit_status(2)
                return
            else if (cli%action==cmd_macros) then
                call report_macros(files(:nfiles),cli%query,cli%json,status)
            else
                cli%config%cache=>cache
                cache%pinned=.true.
                if (cli%action==cmd_symbol) then
                    policy_includes%roots=cli%roots
                    policy_includes%omit=cli%omit
                    call query_symbols(files(:inputs),cli,policy_includes,status)
                else
                    call navigate(files(:inputs),cli%config,cli%navigation,cli%query,cli%graph%depth,cli%ascii,cli%json, &
                        status,cli%roots,cli%omit,cli%report=='hierarchy')
                end if
            end if
            call exit_status(status)
        end if
        if (cli%action==cmd_index) then
            ! Keep metrics contiguous. Bulk indexing needs neither semantic
            ! workspaces nor a second copy of the per-file counts for output.
            cli%config%cache=>cache
            allocate(stats(nfiles))
            !$omp parallel do schedule(dynamic) private(valid) reduction(.or.:failed)
            do i=1,nfiles
                call index_file(files(i)%value,stats(i),valid,cli%config,cli%extended)
                failed=failed.or..not.valid
            end do
            !$omp end parallel do
            if (failed) call exit_status(2)
            call report_index(stats,cli%config%enabled,cli%extended,cli%json)
            stop
        end if
        allocate(results(nfiles))
        do i = 1, nfiles
            call move_alloc(files(i)%value,results(i)%path)
        end do
        if (.not.cli%style%write_file) cli%config%cache=>cache
        typed=cli%tags%types.or.cli%action==cmd_report
        references=cli%unused.and.cli%report=='procedures'
        request%semantic=any(cli%action==[cmd_tag,cmd_report])
        request%capture_headers=any(cli%action==[cmd_check,cmd_generate]).or.typed.or.cli%tags%expanded
        if (cli%action==cmd_format) request=format_request(cli%style,cli%config)
        bind_names=cli%action==cmd_format.and.request%capture_headers
        if (typed) then
            policy_includes%roots=cli%roots
            policy_includes%omit=cli%omit
            if (cli%unused.or.cli%report=='arguments') then
                do i=1,cli%config%ndirs
                    call policy_includes%roots%add(cli%config%dirs(i)%value)
                end do
            end if
        end if
        linked_ok=.false.
        project_types=typed.and.nfiles>0.and.(cli%directory_input.or.nfiles>1.or.cli%dependencies%n>0.or.cli%unused)
        if ((bind_names.and.nfiles>1).or.project_types) then
            ! Keep source bytes and include probes, not project-wide token tables.
            cache%pinned=.true.
            cli%config%cache=>cache
            call project%reserve(inputs)
            workers=min(inputs,omp_get_max_threads(),omp_get_num_procs(),6)
            summary_failed=.false.
            !$omp parallel do schedule(dynamic) num_threads(workers) private(valid) reduction(.or.:summary_failed)
            do i=1,inputs
                call summarize_path(i,valid)
                summary_failed=summary_failed.or..not.valid
            end do
            !$omp end parallel do
            if (summary_failed) call exit_status(2)
            call project%link(project_types,linked_ok)
            if (project_types.and..not.linked_ok) call exit_status(2)
            if (references) call project%imports%index_consumers()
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
            !$omp parallel do schedule(dynamic) if(len(cli%query)==0 .and. &
            !$omp     .not.any(cli%action==[cmd_outline,cmd_lexemes,cmd_format,cmd_tag,cmd_report]))
            do i = 1, nfiles
                call inspect(results(i),i)
            end do
            !$omp end parallel do
        end if
        if (allocated(cli%output%reports)) then
            do i=1,nfiles
                if (results(i)%failed) write(cli%config%log_unit,'(a)') 'Incomplete parse of '//results(i)%path
            end do
            close(cli%config%log_unit)
        end if
        if (failed .or. any(results%failed)) call exit_status(2)
        if (cli%action==cmd_generate) then
            call generate(docs,cli%destination,cli%markup,cli%graph,cli%output,generated)
            if (.not.generated) call exit_status(2)
            stop
        end if
        if (cli%action==cmd_check) then
            omissions=0
            do i=1,nfiles
                call check_docs(docs(i),results(i)%path,cli%strict,cli%arguments,omissions,cli%deferred)
            end do
            write(error_unit,'(a,i0,a,i0,a)') 'Checked ',nfiles,' source files: ',omissions,' undocumented API entities.'
            if (omissions>0) call exit_status(1)
            stop
        end if
        if (cli%action==cmd_format) then
            if (any(results%issues)) call exit_status(1)
            if (any(results%changed) .and. .not. cli%style%write_file) call exit_status(1)
            stop
        end if
        if (cli%modern .and. len(cli%query) > 0 .and. sum(results%matches) == 0) call exit_status(1)
        if (cli%action==cmd_tag.and.cli%strict.and.any(results%issues)) call exit_status(1)
        if (cli%modern .and. (len(cli%query) > 0 .or. any(cli%action==[cmd_outline,cmd_lexemes,cmd_tag,cmd_report]))) stop
        label = 'Raw source: '
        if (cli%config%enabled) label = 'Active source: '
        print '(4(a,i0),a)', label, size(results), ' files, ', &
            sum(results%tokens), ' token fragments, ', sum(results%statements), &
            ' statements, ', sum(results%units), ' unit headers'
        if (len(cli%query) > 0) print '(i0,a)', sum(results%matches), ' matches'
    contains

        ! Keep allocatable worker state local to the call. ifx 2026.0 crashes
        ! privatizing these nested components in an OpenMP loop's BLOCK.
        subroutine format_path(i)
            integer, intent(in) :: i
            type(analysis_file) :: file
            type(format_plan) :: plan
            logical :: analyzed
            call file%load(results(i)%path,analyzed,cli%config,request,results(i)%snapshot)
            if (analyzed) call file%prepare_format(cli%style,plan,project,i,format_path_key(results(i)%path))
            !$omp ordered
            results(i)%failed=.not.analyzed
            if (analyzed) call emit_format(results(i),file,plan)
            !$omp end ordered
        end subroutine

        subroutine summarize_path(i,loaded)
            integer, intent(in) :: i
            logical, intent(out) :: loaded
            type(analysis_file) :: file
            logical :: ok
            if (i>nfiles) then
                call file%load(files(i)%value,loaded,cli%config,request,includes=policy_includes)
                if (.not.loaded) return
                call project%capture(i,file,loaded,types=.true.,operands=.false.,dependency_path=files(i)%value, &
                                     references=references)
                if (.not.loaded) write(error_unit,'(a)') 'flint: cannot summarize dependency: '//files(i)%value
                return
            end if
            if (project_types) then
                call file%load(results(i)%path,loaded,cli%config,request,includes=policy_includes)
            else
                call file%load(results(i)%path,loaded,cli%config,request)
            end if
            if (.not.loaded) return
            call project%capture(i,file,ok,project_types,cli%style%enabled(addition),references=references)
            if (references.and..not.ok) then
                write(error_unit,'(a)') 'flint: cannot analyze procedure references: '//results(i)%path
                loaded=.false.
                return
            end if
            ! An unfinished primary can still be reported from its snapshot.
            ! The linker skips its incomplete summary. Explicit dependencies
            ! above must supply a usable summary because that is their only role.
            call file%take_snapshot(results(i)%snapshot)
        end subroutine

        function format_path_key(path) result(key)
            character(*), intent(in) :: path
            character(:), allocatable :: key
            key=''
            if (allocated(cli%style%protect)) key=canonical(path)
        end function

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
            call file%check_format(cli%style,plan,info%path,cli%color,info%issues)
            info%changed=plan%changes%count>0
            if (.not.info%changed) return
            call finish_spacing(cli%style,info%path,file%source%text,plan%changes%items(:plan%changes%count),ok)
            info%failed=.not.ok
        end subroutine

        subroutine inspect_source(info)
            type(result), intent(inout) :: info
            type(input_file), target :: input
            type(source_fragment) :: part
            type(name_match) :: hit,pending
            integer :: j,span(2),shown
            logical :: ok

            call input%load(info%path,ok,cli%config)
            info%failed=.not.ok
            if (.not.ok) return
            info%tokens=input%token_fragment_count()
            info%statements=input%statement_count()
            info%units=input%unit_header_count()
            if (cli%action==cmd_outline) then
                call show_outline(info%path,input,cli%flat.or..not.cli%modern,cli%ascii,printed_tree)
                return
            else if (cli%action/=cmd_lexemes) then
                if (len(cli%query)==0) return
                shown=0
                call cli%search%start(input)
                do while(cli%search%next(hit))
                    if (info%matches>0) &
                        call show_match(info%path,input,pending,hit%line(),shown,cli%modern,cli%json,cli%color,cli%context)
                    pending=hit
                    info%matches=info%matches+1
                end do
                if (info%matches>0) &
                    call show_match(info%path,input,pending,input%line_count()+1,shown, &
                                    cli%modern,cli%json,cli%color,cli%context)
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

            if (.not.any(cli%action==[cmd_check,cmd_generate,cmd_format,cmd_tag,cmd_report])) then
                call inspect_source(info)
                return
            end if
            if (project_types) then
                call file%load(info%path,ok,cli%config,request,info%snapshot,policy_includes)
            else if (typed) then
                call file%load(info%path,ok,cli%config,request,includes=policy_includes)
            else
                call file%load(info%path,ok,cli%config,request)
            end if
            info%failed=.not.ok
            if (.not.ok) return
            if (any(cli%action==[cmd_check,cmd_generate])) then
                call file%documentation(docs(file_index),ok)
                docs(file_index)%path=info%path
                info%failed=.not.ok
                if (.not.ok) write(error_unit,'(a)') info%path//': incomplete documentation scope'
            else if (cli%action==cmd_format) then
                call file%prepare_format(cli%style,plan,path=format_path_key(info%path))
                call emit_format(info,file,plan)
            else if (cli%tags%expanded) then
                call tag_expanded(cli%json,cli%tags,info%path,file,cli%config,ok)
                info%failed=.not.ok
            else if (any(cli%action==[cmd_tag,cmd_report])) then
                if (project_types) then
                    call project%select_file(file_index,file,ok)
                    if (.not.ok) then
                        write(error_unit,'(a)') info%path//': project source changed during type analysis'
                        info%failed=.true.
                        return
                    end if
                end if
                if (cli%action==cmd_report) then
                    call report_semantics(cli%report,cli%json,cli%unused,info%path,file,project%imports)
                else
                    call tag_source(cli%json,cli%tags,info%path,file,project%imports,info%issues)
                end if
            end if
        end subroutine

    end subroutine run_cli
end module flint_cli
