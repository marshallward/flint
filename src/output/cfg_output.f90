module cfg_output
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph, unreachable, unknown_reach
    use flow_dominance, only: dominance_info
    use flow_loops, only: loop_info
    use flint_statements, only: stmt_label
    use json_output, only: quoted
    implicit none
    private
    public :: finding, report_findings, render, tokens, num
    type finding
        character(:), allocatable :: name,path,text
        integer :: line,block,statement
    end type
contains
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

    function num(n) result(text)
        integer, intent(in) :: n
        character(:), allocatable :: text
        character(24) :: digits
        write(digits,'(i0)') n
        text=trim(digits)
    end function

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

    subroutine render(file,body,g,mode,dominators,loops,info,natural)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        character(*), intent(in) :: mode
        logical, intent(in) :: dominators,loops
        type(dominance_info), intent(in) :: info
        type(loop_info), intent(in) :: natural
        type(semantic_source), pointer :: v
        integer :: i,j,line
        character(:), allocatable :: label,path,text,kind,id,comma,part,state,style
        v=>file%view()
        if (dominators.or.loops) then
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
