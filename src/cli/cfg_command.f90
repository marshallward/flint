! Select procedures, run the requested analyses, and dispatch their results.
module cfg_command
    use iso_fortran_env, only: error_unit
    use preprocessing, only: string, options
    use bulk_scanner, only: lower
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph, build_flow, reachable, unreachable
    use flow_dominance, only: dominance_info, analyze_dominance
    use flow_loops, only: loop_info, analyze_loops
    use flint_analysis, only: analysis_set
    use flint_semantics, only: semantic_index, analysis_file
    use reaching_definitions, only: reaching_info, analyze_reaching
    use flint_statements, only: stmt_end_construct, stmt_guard, stmt_branch, stmt_continue, stmt_entry
    use report_options, only: cfg_options
    use cfg_output, only: finding, report_findings, render, tokens, num
    use reaching_output, only: reaching_report
    use data_dependencies, only: data_graph
    use data_output, only: data_report
    use loop_dependencies, only: loop_summary, analyze_dependencies
    use vectorization, only: vector_advice, analyze_vectorization
    use loop_dependency_output, only: loop_dependency_report
    implicit none
    private
    public :: report_cfg
contains
    subroutine report_cfg(files,config,query,mode,request,status)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: query,mode
        type(cfg_options), intent(in) :: request
        integer, intent(out) :: status
        type(procedure_file), allocatable, target :: file,selected
        type(analysis_set), target :: project
        type(flow_graph) :: graph
        character(:), allocatable :: name
        type(finding), allocatable :: findings(:)
        integer :: i,j,match,found,count,selected_id
        logical :: ok,link_reads

        status=2
        match=0
        selected_id=0
        link_reads=(request%reaching.or.request%data_deps.or.request%loop_deps.or.request%vectorize).and.size(files)>1
        if (link_reads) call project%reserve(size(files))
        count=0
        allocate(findings(8))
        do i=1,size(files)
            if (.not.allocated(file)) allocate(file)
            call file%load(files(i)%value,config,ok)
            if (.not.ok) return
            if (link_reads) then
                block
                    type(analysis_file) :: expanded
                    expanded%source%index%view=file%view()
                    call project%capture(i,expanded,ok,.true.,.false.)
                    if (.not.ok) then
                        write(error_unit,'(a)') 'flint cfg: cannot summarize '//files(i)%value
                        return
                    end if
                end block
            end if
            found=0
            do j=1,size(file%bodies)
                if (query=='') then
                    call inspect(file,file%bodies(j))
                    if (allocated(graph%problem)) return
                    cycle
                end if
                name=lower(file%bodies(j)%name)
                if (name/=query.and.name(index(name,':',back=.true.)+1:)/=query) cycle
                if (match/=0.or.found/=0) then
                    write(error_unit,'(a)') 'flint cfg: ambiguous procedure: '//query//'; qualify the name or narrow the paths'
                    if (match/=0) then
                        call candidate(selected%bodies(match))
                    else
                        call candidate(file%bodies(found))
                    end if
                    call candidate(file%bodies(j))
                    return
                end if
                found=j
            end do
            if (found/=0) then
                match=found
                selected_id=i
                call move_alloc(file,selected)
            end if
        end do
        if (match/=0) then
            if (link_reads) then
                call project%link(.true.,ok)
                if (.not.ok) then
                    write(error_unit,'(a)') 'flint cfg: cannot link project declarations'
                    return
                end if
            end if
            call inspect(selected,selected%bodies(match))
            if (allocated(graph%problem).or..not.ok) return
        else if (query/='') then
            write(error_unit,'(a)') 'flint cfg: no matching definition: '//query
            status=1
            return
        end if
        if (request%unreachable) call report_findings(findings(:count),mode=='json')
        status=0
    contains
        subroutine inspect(input,body)
            type(procedure_file), target, intent(in) :: input
            type(procedure_body), intent(in) :: body
            type(semantic_source), pointer :: v
            type(finding), allocatable :: more(:)
            type(dominance_info) :: info
            type(loop_info) :: natural
            integer :: b,k
            v=>input%view()
            call build_flow(v,input%items,body%first,body%last,body%closing,graph)
            if (allocated(graph%problem)) then
                write(error_unit,'(a)') body%path//':'//num(body%line)//': invalid CFG for '//body%name//': '//graph%problem
                return
            end if
            if (request%reaching.or.request%data_deps.or.request%loop_deps.or.request%vectorize) then
                call inspect_reads(input,body,graph,mode,request,project,selected_id,ok)
                return
            end if
            if (.not.request%unreachable) then
                if (request%dominators.or.request%loops) then
                    call analyze_dominance(graph,info)
                    if (.not.info%complete) write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer in '// &
                        body%name//'; dominance unavailable'
                    if (request%loops) then
                        call analyze_loops(graph,info,natural)
                        if (natural%irreducible) write(error_unit,'(a)') 'flint cfg: irreducible flow in '// &
                            body%name//'; some cycles have no single entry'
                    end if
                end if
                call render(input,body,graph,mode,request%dominators,request%loops,info,natural)
                return
            end if
            do b=1,size(graph%blocks)
                associate(block=>graph%blocks(b))
                    if (block%kind=='unresolved'.and.block%reach==reachable) then
                        write(error_unit,'(a)') body%path//':'//num(body%line)//': warning: unresolved transfer in '// &
                            body%name//'; reachability incomplete'
                    end if
                    if (block%reach/=unreachable.or.block%kind/='block') cycle
                    ! Report the first executable action, not an empty join
                    ! after two returning arms or a loop's unused latch.
                    do k=block%first,block%last
                        associate(a=>graph%actions(k))
                            select case(a%kind)
                            case(stmt_end_construct,stmt_guard,stmt_branch,stmt_continue,stmt_entry)
                                cycle
                            end select
                            if (count==size(findings)) then
                                allocate(more(2*count))
                                more(:count)=findings
                                call move_alloc(more,findings)
                            end if
                            count=count+1
                            associate(f=>findings(count))
                                f%name=body%name
                                f%block=b
                                f%statement=a%statement
                                f%text=tokens(v,a%first,a%last)
                                call input%locations%locate(v%source_lo(a%first),f%path,f%line)
                            end associate
                            exit
                        end associate
                    end do
                end associate
            end do
        end subroutine
    end subroutine

    subroutine candidate(body)
        type(procedure_body), intent(in) :: body
        write(error_unit,'(a,i0)') '  '//body%name//'  '//body%path//':',body%line
    end subroutine

    subroutine inspect_reads(file,body,g,mode,request,project,file_id,ok)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        character(*), intent(in) :: mode
        type(cfg_options), intent(in) :: request
        type(analysis_set), target, intent(inout) :: project
        integer, intent(in) :: file_id
        logical, intent(out) :: ok
        type(analysis_file), target :: expanded
        type(semantic_index), target :: idx
        type(reaching_info) :: info
        type(data_graph) :: deps
        type(loop_summary), allocatable :: loops(:)
        type(vector_advice), allocatable :: advice(:)

        ! Use the expanded view as primary so included statements are
        ! queryable in exactly the same coordinate system as CFG actions.
        expanded%source%index%view=file%view()
        ok=.true.
        if (allocated(project%imports)) then
            call project%select_file(file_id,expanded,ok)
            if (.not.ok) then
                write(error_unit,'(a)') 'flint cfg: cannot select linked source for '//body%name
                return
            end if
            call idx%build(expanded,lookup=project%imports)
        else
            call idx%build(expanded)
        end if
        if (request%vectorize) then
            call analyze_vectorization(idx,g,deps,loops,advice,file_id,strict_ieee=request%strict_ieee)
            call loop_dependency_report(file,body,g,deps,loops,mode,advice,request)
        else if (request%loop_deps) then
            call analyze_dependencies(idx,g,deps,loops,file_id)
            call loop_dependency_report(file,body,g,deps,loops,mode)
        else if (request%data_deps) then
            call analyze_dependencies(idx,g,deps,file_id=file_id)
            call data_report(file,body,g,deps,mode)
        else
            call analyze_reaching(idx,g,info,file_id,include_writes=.false.)
            call reaching_report(file,body,g,info,mode=='json')
        end if
    end subroutine
end module cfg_command
