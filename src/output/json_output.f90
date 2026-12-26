! JSON string escaping and optional fields for command output.
module json_output
    use iso_fortran_env, only: output_unit
    use declarations, only: span
    implicit none
    private
    public :: quoted, field, number, json_buffer

    ! Nonadvancing formatted writes incur a runtime lock and can flush
    ! stdout for each field. Batch a run of fields, even for very long
    ! records. Drain before passing output back to an unbuffered writer.
    type json_buffer
        private
        character(16384) :: data
        integer :: used=0
    contains
        procedure :: put
        procedure :: string
        procedure :: pair
        procedure :: drain
        procedure :: finish
    end type
contains
    subroutine finish(self)
        class(json_buffer), intent(inout) :: self
        write(output_unit,'(a)') self%data(:self%used)
        self%used=0
    end subroutine

    subroutine drain(self)
        class(json_buffer), intent(inout) :: self
        if (self%used>0) write(output_unit,'(a)',advance='no') self%data(:self%used)
        self%used=0
    end subroutine

    subroutine put(self,text,n)
        class(json_buffer), intent(inout) :: self
        character(*), intent(in) :: text
        integer, optional, intent(in) :: n
        character(range(0)+2) :: digits
        integer :: i,x
        if (len(text)>len(self%data)-self%used) call self%drain()
        if (len(text)>len(self%data)) then
            write(output_unit,'(a)',advance='no') text
        else
            self%data(self%used+1:self%used+len(text))=text
            self%used=self%used+len(text)
        end if
        if (.not.present(n)) return
        ! I0 without a formatted transfer. Only take ABS of a remainder
        ! so the most negative representable integer is safe too.
        x=n
        i=len(digits)+1
        do
            i=i-1
            digits(i:i)=achar(48+abs(mod(x,10)))
            x=x/10
            if (x==0) exit
        end do
        if (n<0) then
            i=i-1
            digits(i:i)='-'
        end if
        if (len(digits)-i+1>len(self%data)-self%used) call self%drain()
        self%data(self%used+1:self%used+len(digits)-i+1)=digits(i:)
        self%used=self%used+len(digits)-i+1
    end subroutine

    subroutine pair(self,prefix,a,b)
        class(json_buffer), intent(inout) :: self
        character(*), intent(in) :: prefix
        integer, intent(in) :: a,b
        call self%put(prefix)
        call self%put('[',a)
        call self%put(',',b)
        call self%put(']')
    end subroutine

    subroutine string(self,prefix,value)
        class(json_buffer), intent(inout) :: self
        character(*), intent(in) :: prefix,value
        integer :: i
        call self%put(prefix)
        ! Most tokens need no escaping. Keep the general escaping rules
        ! in quoted, including control characters and embedded quotes.
        do i=1,len(value)
            if (iachar(value(i:i))<32.or.value(i:i)=='"'.or.value(i:i)==achar(92)) then
                call self%put(quoted(value))
                return
            end if
        end do
        call self%put('"')
        call self%put(value)
        call self%put('"')
    end subroutine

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
