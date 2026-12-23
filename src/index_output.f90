module index_output
    use iso_fortran_env, only: int64, real64, output_unit
    use flint_source, only: metrics
    implicit none
    private
    public :: report_index
contains
    subroutine report_index(files,active,extended,json)
        type(metrics), intent(in) :: files(:)
        logical, intent(in) :: active,extended,json
        character(32) :: amount
        character(:), allocatable :: heading
        integer(int64) :: bytes

        if (json) write(output_unit,'(a)',advance='no') '{"active":'//trim(merge('true ','false',active))
        heading = 'Source'
        if (active) heading = 'Source (active branches; physical lines and size)'
        call row('Files','files',size(files,kind=int64))
        call row('Lines','lines',sum(files%lines))
        call row('Statements','statements',sum(files%statements))
        bytes = sum(files%bytes)
        if (json) then
            call row('Size','bytes',bytes)
        else
            if (bytes >= 1024**2) then
                write(amount,'(f28.1,a)') real(bytes,real64)/1024**2,' MiB'
            else if (bytes >= 1024) then
                write(amount,'(f28.1,a)') real(bytes,real64)/1024,' KiB'
            else
                write(amount,'(i30,a)') bytes,' B'
            end if
            print '(a)', '  Size'//amount(7:)
        end if
        heading = 'Structure'
        call row('Programs','programs',sum(files%programs))
        call row('Modules','modules',sum(files%modules))
        call row('Submodules','submodules',sum(files%submodules))
        call row('Separate procedures','separate_procedures',sum(files%separate_procedures))
        call row('Functions','functions',sum(files%functions))
        call row('Subroutines','subroutines',sum(files%subroutines))
        if (extended) then
            call row('Derived types','derived_types',sum(files%types))
            call row('Interfaces','interfaces',sum(files%interfaces))
            heading = 'Physical lines'
            call row('Code','code_lines',sum(files%code))
            call row('Comments','comment_lines',sum(files%comments))
            call row('Blank','blank_lines',sum(files%blank))
            call row('Preprocessor','preprocessor_lines',sum(files%directives))
            heading = 'Declarations'
            call row('Variables','variables',sum(files%variables))
            call row('Parameters','parameters',sum(files%parameters))
            call row('Dummy arguments','dummy_arguments',sum(files%arguments))
            call row('Type components','type_components',sum(files%components))
        end if
        if (json) print '(a)', '}'
    contains
        subroutine row(label,key,value)
            character(*), intent(in) :: label,key
            integer(int64), intent(in) :: value
            character(32) :: digits
            integer :: j
            if (json) then
                write(output_unit,'(a,i0)',advance='no') ',"'//key//'":',value
                return
            end if
            if (value == 0 .and. key /= 'files') return
            if (len(heading) > 0) then
                if (key /= 'files') print '(a)', ''
                print '(a)', heading
                heading = ''
            end if
            write(digits,'(i0)') value
            do j = len_trim(digits)-3, 1, -3
                digits = digits(:j)//','//trim(digits(j+1:))
            end do
            print '(a)', '  '//label//repeat(' ',max(2,30-len(label)-len_trim(digits)))//trim(digits)
        end subroutine
    end subroutine
end module
