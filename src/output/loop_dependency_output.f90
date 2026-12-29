module loop_dependency_output
    use iso_fortran_env, only: error_unit
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph
    use data_dependencies, only: data_graph
    use loop_dependencies, only: loop_summary, loop_issue
    use vectorization, only: vector_advice
    use report_options, only: cfg_options
    use vector_output, only: vector_selection, vector_overview, reduction_label
    use cfg_output, only: tokens, num
    use json_output, only: quoted
    implicit none
    private
    public :: loop_dependency_report
contains
    subroutine loop_dependency_report(file,body,g,deps,loops,mode,advice,request)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(in) :: deps
        type(loop_summary), allocatable, intent(in) :: loops(:)
        character(*), intent(in) :: mode
        type(vector_advice), allocatable, optional, intent(in) :: advice(:)
        type(cfg_options), optional, intent(in) :: request
        type(semantic_source), pointer :: v
        character(:), allocatable :: text,path,label,variable,distance
        integer :: i,j,k,line,row
        integer, allocatable :: selected(:)
        logical :: json

        json=mode=='json'
        if (.not.allocated(loops)) then
            write(error_unit,'(a)') 'flint cfg: reachable unresolved transfer; loop dependencies unavailable'
            if (json) then
                if (present(advice)) then
                    print '(a)', '{"name":'//quoted(body%name)//',"advisory":true,"loops":null}'
                else
                    print '(a)', '{"name":'//quoted(body%name)//',"loops":null}'
                end if
            end if
            return
        end if
        v=>file%view()
        selected=[(i,i=1,size(loops))]
        if (present(advice).and.present(request)) then
            call vector_selection(advice,request,selected)
            if (.not.json.and..not.request%detailed) then
                call vector_overview(file,body,g,deps,loops,advice,selected,request)
                return
            end if
        end if
        if (present(advice).and.json) then
            print '(a)', '{"name":'//quoted(body%name)//',"advisory":true,"loops":['
        else if (present(advice)) then
            print '(a)', body%name//'  (SIMD advice; safety and speedup are not proven)'
        else if (json) then
            print '(a)', '{"name":'//quoted(body%name)//',"loops":['
        else
            print '(a)', body%name//'  (candidate dependencies; independence is not proven)'
        end if
        do row=1,size(selected)
            i=selected(row)
            associate(loop=>loops(i),a=>g%actions(loops(i)%header))
                text=tokens(v,a%first,a%last)
                call file%locations%locate(v%source_lo(a%first),path,line)
                if (present(advice)) then
                    if (json) then
                        print '(a)', '{"header":'//num(loop%header)//',"path":'//quoted(path)//',"line":'//num(line)// &
                            ',"text":'//quoted(text)//',"status":'//quoted(trim(loop%status))//','
                    else
                        print '(a)', path//':'//num(line)//'  '//text//'  ['//trim(advice(i)%priority)//']'
                    end if
                    call show_advice(v,advice(i),json)
                else if (json) then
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
                            if (present(advice)) then
                                select case(e%kind)
                                case('RAW')
                                    label=label//' (read after write)'
                                case('WAR')
                                    label=label//' (write after read)'
                                case('WAW')
                                    label=label//' (write after write)'
                                end select
                            end if
                            print '(a)', '  '//label//'  '//location(e%source)//' -> '//location(e%target)
                        end if
                    end associate
                end do
                call diagnostics('issues',loop%issues,'')
                call diagnostics('warnings',loop%warnings,'warning: ')
                if (json) print '(a)', ']}'//trim(merge(',',' ',row<size(selected)))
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

    subroutine show_advice(v,item,json)
        type(semantic_source), intent(in) :: v
        type(vector_advice), intent(in) :: item
        logical, intent(in) :: json
        integer :: j
        character(:), allocatable :: name,step,trips,example,detail
        if (json) then
            print '(a)', '"priority":'//quoted(trim(item%priority))//',"recommendation":'//quoted(item%recommendation)// &
                ',"contains_loop":'//trim(merge('true ','false',item%nested))//',"axes":['
        else
            print '(a)', '  '//item%recommendation
            if (item%ieee) print '(a)', '  Check IEEE exceptions and rounding requirements before changing evaluation order.'
            if (item%incoming) print '(a)', '  Verify the incoming scalar values before the loop.'
            if (item%read_only_alias) print '(a)', '  Check pointer association and input strides.'
            if (item%pointer_destination) print '(a)', '  Verify destination pointer association and actual storage strides.'
        end if
        do j=1,size(item%axes)
            associate(axis=>item%axes(j))
                name=tokens(v,axis%index_token,axis%index_token)
                step=num(axis%step)
                trips=num(axis%trips)
                if (axis%step==0) step='null'
                if (axis%trips<0) trips='null'
                example=''
                if (axis%later_example/=0) example=tokens(v,axis%later_example,axis%later_example)
                if (json) then
                    detail=''
                    if (example/='') detail=',"later_example":'//quoted(example)
                    print '(a)', '{"index":'//quoted(name)//',"step":'//step//',"trips":'//trips// &
                        ',"pattern":'//quoted(trim(axis%pattern))// &
                        ',"first_subscript":'//num(axis%first)//',"later_subscript":'//num(axis%later)// &
                        ',"indexed_write":'//trim(merge('true ','false',axis%indexed_write))//detail//'}'// &
                        trim(merge(',',' ',j<size(item%axes)))
                else
                    if (step=='null') step='unknown'
                    if (trips=='null') trips='unknown'
                    detail='  '//name//': step '//step//', trips '//trips//'; first subscript '//num(axis%first)// &
                        ', later subscripts '//num(axis%later)
                    if (example/='') detail=detail//' (e.g. '//example//')'
                    if (axis%indexed_write.and.axis%pattern=='first-unit-step'.and.axis%trips/=1.and.axis%trips/=0) &
                        detail=detail//'; favorable first-index pattern'
                    print '(a)', detail
                end if
            end associate
        end do
        if (json) print '(a)', '],"reductions":['
        do j=1,size(item%reductions)
            associate(r=>item%reductions(j))
                if (json) then
                    name=tokens(v,r%token,r%token)
                    print '(a)', '{"variable":'//quoted(name)//',"action":'//num(r%action)// &
                        ',"operation":'//quoted(trim(r%operation))//',"type":'//quoted(trim(r%value_type))// &
                        ',"array_element":'//trim(merge('true ','false',r%element))//',"caution":'//quoted(r%caution())// &
                        '}'//trim(merge(',',' ',j<size(item%reductions)))
                else
                    print '(a)', '  '//reduction_label(v,r)
                end if
            end associate
        end do
        if (json) print '(a)', '],"carried":['
    end subroutine
end module loop_dependency_output
