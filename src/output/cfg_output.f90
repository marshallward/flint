module cfg_output
    use iso_fortran_env, only: error_unit
    use preprocessing, only: string, options
    use bulk_scanner, only: lower
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph, build_flow, reachable, unreachable, unknown_reach
    use flow_dominance, only: dominance_info, analyze_dominance
    use flow_loops, only: loop_info, analyze_loops
    use flint_semantics, only: semantic_index, analysis_file
    use reaching_definitions, only: reaching_info, analyze_reaching
    use flint_statements, only: stmt_label, stmt_end_construct, stmt_guard, stmt_branch, stmt_continue, stmt_entry
    use json_output, only: quoted
    implicit none
    private
    public :: report_cfg
    type finding
        character(:), allocatable :: name,path,text
        integer :: line,block,statement
    end type
contains
    subroutine report_cfg(files,config,query,mode,diagnose,dominators,loops,reaching,status)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: query,mode
        logical, intent(in) :: diagnose,dominators,loops,reaching
        integer, intent(out) :: status
        type(procedure_file), allocatable, target :: file,selected
        type(flow_graph) :: graph
        character(:), allocatable :: name
        type(finding), allocatable :: findings(:)
        integer :: i,j,match,found,count
        logical :: ok

        status=2
        match=0
        count=0
        allocate(findings(8))
        do i=1,size(files)
            if (.not.allocated(file)) allocate(file)
            call file%load(files(i)%value,config,ok)
            if (.not.ok) return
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
                call move_alloc(file,selected)
            end if
        end do
        if (match/=0) then
            call inspect(selected,selected%bodies(match))
            if (allocated(graph%problem)) return
        else if (query/='') then
            write(error_unit,'(a)') 'flint cfg: no matching definition: '//query
            status=1
            return
        end if
        if (diagnose) call report_findings(findings(:count),mode=='json')
        status=0
    contains
        subroutine inspect(input,body)
            type(procedure_file), target, intent(in) :: input
            type(procedure_body), intent(in) :: body
            type(semantic_source), pointer :: v
            type(finding), allocatable :: more(:)
            integer :: b,k
            v=>input%view()
            call build_flow(v,input%items,body%first,body%last,body%closing,graph)
            if (allocated(graph%problem)) then
                write(error_unit,'(a)') body%path//':'//num(body%line)//': invalid CFG for '//body%name//': '//graph%problem
                return
            end if
            if (reaching) then
                call reaching_report(input,body,graph,mode=='json')
                return
            end if
            if (.not.diagnose) then
                call render(input,body,graph,mode,dominators,loops)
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

    subroutine report_findings(rows,json)
        type(finding), intent(in) :: rows(:)
        logical, intent(in) :: json
        integer :: i
        if (json) print '(a)', '['
        do i=1,size(rows)
            associate(f=>rows(i))
                if (json) then
                    print '(a)', '  {"name":'//quoted(f%name)//',"path":'//quoted(f%path)//',"line":'//num(f%line)// &
                        ',"block":'//num(f%block)//',"statement":'//num(f%statement)//',"text":'//quoted(f%text)// &
                        '}'//trim(merge(',',' ',i<size(rows)))
                else
                    print '(a)', f%path//':'//num(f%line)//': unreachable code in '//f%name//' (B'//num(f%block)//'): '//f%text
                end if
            end associate
        end do
        if (json) print '(a)', ']'
    end subroutine

    function tokens(v,first,last) result(text)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first,last
        character(:), allocatable :: text
        integer :: t
        text=''
        do t=first,last
            if (t>first) text=text//' '
            text=text//transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
        end do
    end function

    subroutine candidate(body)
        type(procedure_body), intent(in) :: body
        write(error_unit,'(a,i0)') '  '//body%name//'  '//body%path//':',body%line
    end subroutine

    function num(n) result(text)
        integer, intent(in) :: n
        character(:), allocatable :: text
        character(24) :: digits
        write(digits,'(i0)') n
        text=trim(digits)
    end function

    subroutine reaching_report(file,body,g,json)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        logical, intent(in) :: json
        type(analysis_file), target :: expanded
        type(semantic_index), target :: idx
        type(semantic_source), pointer :: v
        type(reaching_info) :: info
        character(:), allocatable :: row,name
        integer :: i,j

        ! Use the expanded view as primary so included statements are
        ! queryable in exactly the same coordinate system as CFG actions.
        v=>file%view()
        expanded%source%index%view=v
        call idx%build(expanded)
        call analyze_reaching(idx,g,info)
        if (json) then
            print '(a)', '{"name":'//quoted(body%name)//','
        else
            print '(a)', body%name//'  '//body%path//':'//num(body%line)
        end if
        if (.not.allocated(info%reads)) then
            write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer; reaching definitions unavailable'
            if (json) print '(a)', '"reads":null,"barriers":null}'
            return
        end if
        if (json) print '(a)', '"reads":['
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                name=tokens(v,r%token,r%token)
                row=site(r%action,r%token)
                if (json) then
                    row='{"read":'//row//',"variable":'//quoted(name)//',"declaration_token":'//num(r%declaration)// &
                        ',"entry":'//trim(merge('true ','false',r%entry))//',"unknown":'// &
                        trim(merge('true ','false',r%unknown))//',"definitions":['
                else
                    row=row//'  '//name//' <-'
                end if
                do j=1,size(r%definitions)
                    if (j>1) row=row//','
                    row=row//' '//site(r%definitions(j))
                end do
                if (json) then
                    row=row//']}'//trim(merge(',',' ',i<size(info%reads)))
                else
                    if (r%entry) row=row//' entry'
                    if (r%unknown) row=row//' [unknown]'
                end if
                print '(a)', row
            end associate
        end do
        if (json) print '(a)', '],"barriers":['
        do i=1,size(info%barriers)
            row=site(info%barriers(i))
            if (json.and.i<size(info%barriers)) row=row//','
            if (.not.json) row='Incomplete effects: '//row
            print '(a)', row
        end do
        if (json) print '(a)', ']}'
    contains
        function site(a,token) result(text)
            integer, intent(in) :: a
            integer, optional, intent(in) :: token
            character(:), allocatable :: text,path
            integer :: line,t
            t=g%actions(a)%first
            if (present(token)) t=token
            call file%locations%locate(v%source_lo(t),path,line)
            if (json) then
                text='{"path":'//quoted(path)//',"line":'//num(line)//',"statement":'//num(g%actions(a)%statement)//'}'
            else
                text=num(line)
                if (path/=body%path) text=path//':'//text
            end if
        end function
    end subroutine

    function parent_label(id,json) result(label)
        integer, intent(in) :: id
        logical, intent(in) :: json
        character(:), allocatable :: label
        if (id==0) then
            label=trim(merge('null','-   ',json))
        else
            label=num(id)
            if (.not.json) label='B'//label
        end if
    end function

    subroutine dominance_table(file,body,g,info)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(dominance_info), intent(in) :: info
        type(semantic_source), pointer :: v
        character(:), allocatable :: path,description
        integer :: i,line
        v=>file%view()
        print '(a)', body%name//'  '//body%path//':'//num(body%line), &
            '   Block    idom   ipdom  First action'
        do i=1,size(g%blocks)
            associate(b=>g%blocks(i))
                description=trim(b%kind)
                if (b%first/=0) then
                    associate(a=>g%actions(b%first))
                        call file%locations%locate(v%source_lo(a%first),path,line)
                        description=num(line)//': '//tokens(v,a%first,a%last)
                        if (path/=body%path) description=path//':'//description
                    end associate
                end if
                if (b%reach==unreachable) description='[unreachable] '//description
                if (b%reach==unknown_reach) description='[reachability unknown] '//description
                print '(3a8,2x,a)', 'B'//num(i),parent_label(info%idom(i),.false.), &
                    parent_label(info%ipdom(i),.false.),description
            end associate
        end do
    end subroutine

    function block_list(ids,json) result(text)
        integer, intent(in) :: ids(:)
        logical, intent(in) :: json
        character(:), allocatable :: text
        integer :: i
        text=''
        do i=1,size(ids)
            if (i>1) text=text//', '
            text=text//parent_label(ids(i),json)
        end do
        if (json) text='['//text//']'
    end function

    subroutine loop_report(file,body,g,loops,json)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(loop_info), intent(in) :: loops
        logical, intent(in) :: json
        type(semantic_source), pointer :: v
        character(:), allocatable :: path,description
        integer :: i,j,line
        v=>file%view()
        if (.not.allocated(loops%loops)) then
            if (json) print '(a)', '"loops":null,"irreducible":null,'
            if (.not.json) print '(a)', body%name//': natural loops unknown'
            return
        end if
        if (json) then
            print '(a)', '"irreducible":'//trim(merge('true ','false',loops%irreducible))//',"loops":['
        else
            print '(a)', body%name//'  '//body%path//':'//num(body%line)
            if (size(loops%loops)==0) print '(a)', 'No natural loops.'
        end if
        do i=1,size(loops%loops)
            associate(loop=>loops%loops(i))
                associate(a=>g%actions(g%blocks(loop%header)%first))
                    call file%locations%locate(v%source_lo(a%first),path,line)
                    description=tokens(v,a%first,a%last)
                end associate
                if (json) then
                    print '(a)', '  {"header":'//num(loop%header)//',"depth":'//num(loop%depth)// &
                        ',"parent":'//parent_label(loop%parent,.true.)//',"path":'//quoted(path)//',"line":'//num(line)// &
                        ',"blocks":'//block_list(loop%blocks,.true.)//',"latches":'//block_list(loop%latches,.true.)//',"exits":['
                else
                    print '(a)', 'B'//num(loop%header)//'  depth '//num(loop%depth)//'  parent '// &
                        parent_label(loop%parent,.false.)//'  '//path//':'//num(line)//'  '//description
                    print '(a)', '  Blocks: '//block_list(loop%blocks,.false.)
                    print '(a)', '  Back to B'//num(loop%header)//' from: '//block_list(loop%latches,.false.)
                    if (size(loop%exits)==0) print '(a)', '  No exits.'
                end if
                do j=1,size(loop%exits)
                    associate(edge=>g%edges(loop%exits(j)))
                        if (json) then
                            print '(a)', '    {"from":'//num(edge%source)//',"to":'//num(edge%target)// &
                                ',"kind":'//quoted(trim(edge%kind))//'}'//trim(merge(',',' ',j<size(loop%exits)))
                        else
                            print '(a)', '  Exit: B'//num(edge%source)//' -> B'//num(edge%target)//'  '//trim(edge%kind)
                        end if
                    end associate
                end do
                if (json) print '(a)', '  ]}'//trim(merge(',',' ',i<size(loops%loops)))
            end associate
        end do
        if (json) print '(a)', '],'
    end subroutine

    subroutine render(file,body,g,mode,dominators,loops)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        character(*), intent(in) :: mode
        logical, intent(in) :: dominators,loops
        type(dominance_info) :: info
        type(loop_info) :: natural
        type(semantic_source), pointer :: v
        integer :: i,j,line
        character(:), allocatable :: label,path,text,kind,id,comma,part,state,style
        v=>file%view()
        if (dominators.or.loops) then
            call analyze_dominance(g,info)
            if (.not.info%complete) write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer in '// &
                body%name//'; dominance unavailable'
            if (loops) then
                call analyze_loops(g,info,natural)
                if (natural%irreducible) write(error_unit,'(a)') 'flint cfg: irreducible flow in '// &
                    body%name//'; some cycles have no single entry'
            end if
            if (mode=='') then
                if (dominators) call dominance_table(file,body,g,info)
                if (loops) call loop_report(file,body,g,natural,.false.)
                return
            end if
        end if
        select case(mode)
        case('json')
            part=''
            if (dominators) part=',"dominance_complete":'//trim(merge('true ','false',info%complete))
            print '(a)', '{"name":'//quoted(body%name)//',"path":'//quoted(body%path)//',"line":'//num(body%line)// &
                part//','
            if (loops) call loop_report(file,body,g,natural,.true.)
            print '(a)', '"blocks":['
        case('dot')
            print '(a)', 'digraph cfg {','  label='//quoted(body%name)//';','  node [shape=box];'
        case default
            print '(a)', body%name//'  '//body%path//':'//num(body%line)
        end select
        do i=1,size(g%blocks)
            associate(block=>g%blocks(i))
                id=num(i)
                label='B'//id//' '//trim(block%kind)
                state='true'
                style=''
                if (mode=='dot'.and.allocated(natural%loops)) then
                    j=natural%by_header(i)
                    if (j>0) then
                        label=label//' [loop depth '//num(natural%loops(j)%depth)//']'
                        style='style=filled,fillcolor="lightblue",'
                    end if
                end if
                select case(block%reach)
                case(unreachable)
                    state='false'
                    label=label//' [unreachable]'
                    style='style="filled,dashed",fillcolor="mistyrose",'
                case(unknown_reach)
                    state='null'
                    label=label//' [reachability unknown]'
                    style='style=filled,fillcolor="lightyellow",'
                end select
                if (mode=='json') then
                    part=''
                    if (dominators) part=',"idom":'//parent_label(info%idom(i),.true.)// &
                        ',"ipdom":'//parent_label(info%ipdom(i),.true.)
                    print '(a)', '  {"id":'//id//',"kind":'//quoted(trim(block%kind))//',"reachable":'//state// &
                        part//',"statements":['
                else if (mode=='dot'.and.dominators) then
                    label=label//achar(92)//'lidom: '//parent_label(info%idom(i),.false.)// &
                        '   ipdom: '//parent_label(info%ipdom(i),.false.)
                else if (mode/='dot') then
                    print '(a)', label
                end if
                do j=max(1,block%first),block%last
                    associate(action=>g%actions(j))
                        call file%locations%locate(v%source_lo(action%first),path,line)
                        kind=trim(stmt_label(action%kind))
                        text=tokens(v,action%first,action%last)
                        select case(mode)
                        case('json')
                            comma=trim(merge(',',' ',j<block%last))
                            print '(a)', '    {"statement":'//num(action%statement)//',"kind":'//quoted(kind)// &
                                ',"path":'//quoted(path)//',"line":'//num(line)//',"text":'//quoted(text)//'}'//comma
                        case('dot')
                            part=quoted(num(line)//': '//text)
                            label=label//achar(92)//'l'//part(2:len(part)-1)
                        case default
                            print '(a)', '  '//path//':'//num(line)//'  '//text
                        end select
                    end associate
                end do
                if (mode=='dot') print '(a)', '  B'//id//' ['//style//'label="'//label//achar(92)//'l"];'
                if (mode=='json') print '(a)', '  ]}'//trim(merge(',',' ',i<size(g%blocks)))
            end associate
        end do
        if (mode=='json') print '(a)', '],"edges":['
        do i=1,size(g%edges)
            associate(edge=>g%edges(i))
                kind=trim(edge%kind)
                select case(mode)
                case('json')
                    comma=trim(merge(',',' ',i<size(g%edges)))
                    print '(a)', '  {"from":'//num(edge%source)//',"to":'//num(edge%target)//',"kind":'//quoted(kind)//'}'//comma
                case('dot')
                    style=''
                    if (allocated(natural%loops)) then
                        if (natural%leaves(i)) style='color="darkorange3",penwidth=2,'
                        if (natural%back(i)) style='color="blue3",penwidth=2,'
                        if (natural%back(i).and.natural%leaves(i)) style='color="blue3:darkorange3",penwidth=2,'
                    end if
                    print '(a)', '  B'//num(edge%source)//' -> B'//num(edge%target)//' ['//style//'label='//quoted(kind)//'];'
                case default
                    print '(a)', 'B'//num(edge%source)//' -> B'//num(edge%target)//'  '//kind
                end select
            end associate
        end do
        if (mode=='json') print '(a)', ']}'
        if (mode=='dot') print '(a)', '}'
    end subroutine
end module cfg_output
