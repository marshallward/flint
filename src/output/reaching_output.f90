module reaching_output
    use iso_fortran_env, only: error_unit
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph
    use reaching_definitions, only: reaching_info
    use cfg_output, only: tokens, num
    use json_output, only: quoted
    implicit none
    private
    public :: reaching_report
contains
    subroutine reaching_report(file,body,g,info,json)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        logical, intent(in) :: json
        type(semantic_source), pointer :: v
        type(reaching_info), intent(in) :: info
        character(:), allocatable :: row,name
        integer :: i,j

        v=>file%view()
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

end module reaching_output
