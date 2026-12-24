! JSON string escaping and optional fields for command output.
module json_output
    use iso_fortran_env, only: output_unit
    use declarations, only: span
    implicit none
    private
    public :: quoted, field, number
contains
    function quoted(path) result(value)
        character(*), intent(in) :: path
        character(:), allocatable :: value
        integer :: j, pos
        allocate(character(6*len(path)+2) :: value)
        value(1:1) = '"'
        pos = 2
        do j = 1,len(path)
            select case (path(j:j))
            case ('"',achar(92))
                value(pos:pos+1) = achar(92)//path(j:j)
                pos = pos+2
            case (achar(0):achar(31))
                write(value(pos:pos+5),'(a,z4.4)') achar(92)//'u',iachar(path(j:j))
                pos = pos+6
            case default
                value(pos:pos) = path(j:j)
                pos = pos+1
            end select
        end do
        value = value(:pos-1)//'"'
    end function

    subroutine number(key,n)
        character(*), intent(in) :: key
        integer, intent(in) :: n
        if (n/=0) write(output_unit,'(a,i0)',advance='no') ',"'//key//'":',n
    end subroutine

    subroutine field(key,r)
        character(*), intent(in) :: key
        type(span), intent(in) :: r
        if (r%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') ',"'//key//'":[',r%first,',',r%last,']'
    end subroutine
end module json_output
