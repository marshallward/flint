module cfg_output
    use iso_fortran_env, only: error_unit
    use preprocessing, only: string, options
    use bulk_scanner, only: lower
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph, build_flow, reachable, unreachable, unknown_reach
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
    subroutine report_cfg(files,config,query,mode,diagnose,status)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: query,mode
        logical, intent(in) :: diagnose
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
            if (.not.diagnose) then
                call render(input,body,graph,mode)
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

    subroutine render(file,body,g,mode)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        character(*), intent(in) :: mode
        type(semantic_source), pointer :: v
        integer :: i,j,line
        character(:), allocatable :: label,path,text,kind,id,comma,part,state,style
        v=>file%view()
        select case(mode)
        case('json')
            print '(a)', '{"name":'//quoted(body%name)//',"path":'//quoted(body%path)//',"line":'//num(body%line)//',"blocks":['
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
                    print '(a)', '  {"id":'//id//',"kind":'//quoted(trim(block%kind))//',"reachable":'//state//',"statements":['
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
                    print '(a)', '  B'//num(edge%source)//' -> B'//num(edge%target)//' [label='//quoted(kind)//'];'
                case default
                    print '(a)', 'B'//num(edge%source)//' -> B'//num(edge%target)//'  '//kind
                end select
            end associate
        end do
        if (mode=='json') print '(a)', ']}'
        if (mode=='dot') print '(a)', '}'
    end subroutine
end module cfg_output
