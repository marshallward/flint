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
        integer :: i,line,s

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
                select case(mode)
                case('json')
                    print '(a)', '{"id":'//id//',"kind":'//quoted(kind)//',"statement":'//num(s)// &
                        ',"path":'//quoted(path)//',"line":'//num(line)//',"text":'//quoted(text)// &
                        ',"barrier":'//boolean(node%barrier)//',"unknown":'//boolean(node%unknown)//'}'// &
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
                select case(mode)
                case('json')
                    print '(a)', '{"from":'//source//',"to":'//target//',"variable":'//quoted(variable)// &
                        ',"read_token":'//num(e%token)//',"declaration_token":'//num(e%declaration)// &
                        ',"unknown":'//boolean(e%unknown)//'}'//trim(merge(',',' ',i<size(graph%edges)))
                case('dot')
                    style=''
                    if (e%unknown) style='style=dashed,'
                    print '(a)', '  A'//source//' -> A'//target//' ['//style//'label='//quoted(variable)//'];'
                case default
                    if (e%unknown) variable=variable//' [unknown]'
                    print '(a)', '  A'//source//' -> A'//target//'  '//variable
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
