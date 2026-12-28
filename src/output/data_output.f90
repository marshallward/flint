module data_output
    use iso_fortran_env, only: error_unit
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph
    use data_dependencies, only: data_graph
    use cfg_output, only: tokens, num
    use json_output, only: quoted
    use flint_statements, only: stmt_label
    implicit none
    private
    public :: data_report
contains
    subroutine data_report(file,body,g,graph,mode)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(in) :: graph
        character(*), intent(in) :: mode
        type(semantic_source), pointer :: v
        character(:), allocatable :: path,text,kind,label,id,source,target,variable,style
        character(:), allocatable :: vector,indices,extra
        integer :: i,line,s,j,t

        if (.not.allocated(graph%nodes)) then
            write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer; data dependencies unavailable'
            if (mode=='json') print '(a)', '{"name":'//quoted(body%name)//',"nodes":null,"edges":null}'
            return
        end if
        v=>file%view()
        select case(mode)
        case('json')
            print '(a)', '{"name":'//quoted(body%name)//',"nodes":['
        case('dot')
            print '(a)', 'digraph data {','  label='//quoted(body%name)//';','  node [shape=box];'
        case default
            print '(a)', body%name//'  '//body%path//':'//num(body%line)
        end select
        do i=1,size(graph%nodes)
            associate(node=>graph%nodes(i))
                id=num(node%action)
                if (node%action==1) then
                    kind='entry'
                    text='entry'
                    label=text
                    path=body%path
                    line=body%line
                    s=0
                else
                    associate(a=>g%actions(node%action))
                        s=a%statement
                        kind=trim(stmt_label(a%kind))
                        text=tokens(v,a%first,a%last)
                        call file%locations%locate(v%source_lo(a%first),path,line)
                    end associate
                    label=num(line)//': '//text
                    if (path/=body%path) label=path//':'//label
                end if
                if (node%barrier) label=label//' [incomplete effects]'
                if (node%unknown) label=label//' [unknown]'
                if (node%order_unknown) label=label//' [order unknown]'
                if (node%array_unknown) label=label//' [array unknown]'
                extra=''
                if (node%array_access) extra=',"array_access":true,"array_unknown":'//boolean(node%array_unknown)
                if (allocated(node%array_issues)) then
                    extra=extra//',"array_issues":['
                    do j=1,size(node%array_issues)
                        associate(issue=>node%array_issues(j))
                            variable=tokens(v,issue%token,issue%token)
                            if (j>1) extra=extra//','
                            extra=extra//'{"cause":'//quoted(trim(issue%cause))//',"variable":'//quoted(variable)// &
                                ',"token":'//num(issue%token)//'}'
                            label=label//' ['//trim(issue%cause)//' '//variable//'@#'//num(issue%token)//']'
                        end associate
                    end do
                    extra=extra//']'
                end if
                if (node%ieee_gap) then
                    label=label//' [ieee-environment]'
                    extra=extra//',"ieee_environment":true'
                end if
                select case(mode)
                case('json')
                    print '(a)', '{"id":'//id//',"kind":'//quoted(kind)//',"statement":'//num(s)// &
                        ',"path":'//quoted(path)//',"line":'//num(line)//',"text":'//quoted(text)// &
                        ',"barrier":'//boolean(node%barrier)//',"unknown":'//boolean(node%unknown)// &
                        ',"order_unknown":'//boolean(node%order_unknown)//extra//'}'// &
                        trim(merge(',',' ',i<size(graph%nodes)))
                case('dot')
                    print '(a)', '  A'//id//' [label='//quoted(label)//'];'
                case default
                    print '(a)', '  A'//id//'  '//label
                end select
            end associate
        end do
        if (mode=='json') print '(a)', '],"edges":['
        do i=1,size(graph%edges)
            associate(e=>graph%edges(i))
                source=num(e%source)
                target=num(e%target)
                variable=tokens(v,e%token,e%token)
                label=variable
                if (e%kind/='RAW') label=e%kind//' '//variable
                extra=''
                if (allocated(e%axes)) then
                    vector='['
                    indices='['
                    do j=1,size(e%axes)
                        if (j>1) then
                            vector=vector//','
                            indices=indices//','
                        end if
                        t=e%axes(j)%index_token
                        vector=vector//num(e%axes(j)%distance)
                        indices=indices//quoted(tokens(v,t,t))
                    end do
                    vector=vector//']'
                    label=e%kind//' '//variable//' distance '//vector
                    extra=',"distance":'//vector//',"indices":'//indices//'],"source_token":'//num(e%source_token)// &
                        ',"target_token":'//num(e%target_token)
                end if
                select case(mode)
                case('json')
                    text=''
                    if (e%kind/='WAW') text=',"read_token":'//num(e%token)
                    if (e%kind/='RAW') text=text//',"write_token":'//num(e%write_token)
                    print '(a)', '{"from":'//source//',"to":'//target//',"kind":'//quoted(e%kind)// &
                        ',"variable":'//quoted(variable)//text//',"declaration_token":'//num(e%declaration)// &
                        ',"unknown":'//boolean(e%unknown)//extra//'}'//trim(merge(',',' ',i<size(graph%edges)))
                case('dot')
                    style=''
                    if (e%unknown) style='style=dashed,'
                    print '(a)', '  A'//source//' -> A'//target//' ['//style//'label='//quoted(label)//'];'
                case default
                    if (e%unknown) label=label//' [unknown]'
                    print '(a)', '  A'//source//' -> A'//target//'  '//label
                end select
            end associate
        end do
        if (mode=='json') print '(a)', ']}'
        if (mode=='dot') print '(a)', '}'
    end subroutine

    function boolean(value) result(text)
        logical, intent(in) :: value
        character(:), allocatable :: text
        text=trim(merge('true ','false',value))
    end function
end module data_output
