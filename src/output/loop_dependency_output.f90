module loop_dependency_output
    use iso_fortran_env, only: error_unit
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph
    use data_dependencies, only: data_graph
    use loop_dependencies, only: loop_summary, loop_issue
    use cfg_output, only: tokens, num
    use json_output, only: quoted
    implicit none
    private
    public :: loop_dependency_report
contains
    subroutine loop_dependency_report(file,body,g,deps,loops,mode)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(in) :: deps
        type(loop_summary), allocatable, intent(in) :: loops(:)
        character(*), intent(in) :: mode
        type(semantic_source), pointer :: v
        character(:), allocatable :: text,path,label,variable,distance
        integer :: i,j,k,line
        logical :: json

        json=mode=='json'
        if (.not.allocated(loops)) then
            write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer; loop dependencies unavailable'
            if (json) print '(a)', '{"name":'//quoted(body%name)//',"loops":null}'
            return
        end if
        v=>file%view()
        if (json) then
            print '(a)', '{"name":'//quoted(body%name)//',"loops":['
        else
            print '(a)', body%name//'  (candidate dependencies; independence is not proven)'
        end if
        do i=1,size(loops)
            associate(loop=>loops(i),a=>g%actions(loops(i)%header))
                text=tokens(v,a%first,a%last)
                call file%locations%locate(v%source_lo(a%first),path,line)
                if (json) then
                    print '(a)', '{"header":'//num(loop%header)//',"path":'//quoted(path)//',"line":'//num(line)// &
                        ',"text":'//quoted(text)//',"status":'//quoted(trim(loop%status))//',"carried":['
                else
                    print '(a)', path//':'//num(line)//'  '//text//'  ['//trim(loop%status)//']'
                end if
                do j=1,size(loop%carried)
                    associate(e=>deps%edges(loop%carried(j)))
                        variable=tokens(v,e%token,e%token)
                        label=e%kind//' '//variable
                        distance='null'
                        if (allocated(e%axes)) then
                            distance='['
                            do k=1,size(e%axes)
                                if (k>1) distance=distance//','
                                distance=distance//num(e%axes(k)%distance)
                            end do
                            distance=distance//']'
                            label=label//' distance '//distance
                        end if
                        if (json) then
                            print '(a)', '{"from":'//num(e%source)//',"to":'//num(e%target)//',"kind":'//quoted(e%kind)// &
                                ',"source_location":'//quoted(location(e%source))// &
                                ',"target_location":'//quoted(location(e%target))// &
                                ',"variable":'//quoted(variable)//',"distance":'//distance//',"unknown":'// &
                                trim(merge('true ','false',e%unknown))//'}'//trim(merge(',',' ',j<size(loop%carried)))
                        else
                            if (e%unknown) label=label//' [unknown]'
                            print '(a)', '  '//label//'  '//location(e%source)//' -> '//location(e%target)
                        end if
                    end associate
                end do
                call diagnostics('issues',loop%issues,'')
                call diagnostics('warnings',loop%warnings,'warning: ')
                if (json) print '(a)', ']}'//trim(merge(',',' ',i<size(loops)))
            end associate
        end do
        if (json) print '(a)', ']}'
    contains
        subroutine diagnostics(key,items,prefix)
            character(*), intent(in) :: key,prefix
            type(loop_issue), intent(in) :: items(:)
            integer :: j,t,token
            character(:), allocatable :: detail,name
            if (json) print '(a)', '],'//quoted(key)//':['
            do j=1,size(items)
                t=items(j)%action
                token=items(j)%token
                detail=''
                if (token>0) then
                    name=tokens(v,token,token)
                    if (json) then
                        detail=',"variable":'//quoted(name)//',"token":'//num(token)
                        if (items(j)%cause/='') detail=detail//',"cause":'//quoted(trim(items(j)%cause))
                    else
                        if (items(j)%cause/='') detail=' '//trim(items(j)%cause)
                        detail=detail//' '//name//'@#'//num(token)
                    end if
                end if
                if (json) then
                    print '(a)', '{"action":'//num(t)//',"reason":'//quoted(trim(items(j)%reason))//',"location":'// &
                        quoted(location(t))//detail//'}'//trim(merge(',',' ',j<size(items)))
                else
                    print '(a)', '  '//prefix//trim(items(j)%reason)//detail//'  '//location(t)
                end if
            end do
        end subroutine

        function location(action) result(place)
            integer, intent(in) :: action
            character(:), allocatable :: place,p
            integer :: l
            call file%locations%locate(v%source_lo(g%actions(action)%first),p,l)
            place=p//':'//num(l)
        end function
    end subroutine
end module loop_dependency_output
