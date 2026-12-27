module cfg_output
    use iso_fortran_env, only: error_unit
    use preprocessing, only: string, options
    use bulk_scanner, only: lower
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph, build_flow
    use flint_statements, only: stmt_label
    use json_output, only: quoted
    implicit none
    private
    public :: report_cfg
contains
    subroutine report_cfg(files,config,query,mode,status)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: query,mode
        integer, intent(out) :: status
        type(procedure_file), allocatable, target :: file,selected
        type(flow_graph) :: graph
        character(:), allocatable :: name
        integer :: i,j,match,found
        logical :: ok

        status=2
        match=0
        do i=1,size(files)
            if (.not.allocated(file)) allocate(file)
            call file%load(files(i)%value,config,ok)
            if (.not.ok) return
            found=0
            do j=1,size(file%bodies)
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
        if (match==0) then
            write(error_unit,'(a)') 'flint cfg: no matching definition: '//query
            status=1
            return
        end if
        associate(body=>selected%bodies(match))
            call build_flow(selected%view(),selected%items,body%first,body%last,body%closing,graph)
            call render(selected,body,graph,mode)
        end associate
        status=0
    end subroutine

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
        integer :: i,j,t,line
        character(:), allocatable :: label,path,text,kind,id,comma,part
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
                if (mode=='json') then
                    print '(a)', '  {"id":'//id//',"kind":'//quoted(trim(block%kind))//',"statements":['
                else if (mode/='dot') then
                    print '(a)', label
                end if
                do j=max(1,block%first),block%last
                    associate(action=>g%actions(j))
                        call file%locations%locate(v%source_lo(action%first),path,line)
                        kind=trim(stmt_label(action%kind))
                        text=''
                        do t=action%first,action%last
                            if (t>action%first) text=text//' '
                            text=text//transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                        end do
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
                if (mode=='dot') print '(a)', '  B'//id//' [label="'//label//achar(92)//'l"];'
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
