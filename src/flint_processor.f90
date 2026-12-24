! A target description is data, independent of the compiler building Flint.
! Zero means no evidence. The supported profiles use positive kind values.
module flint_processor
    use iso_fortran_env, only: iostat_end, iostat_eor
    use intrinsic_modules, only: parameter_name
    implicit none
    private
    public :: processor_model, gfortran_model, decimal_kind
    character(24), parameter :: keys(*)=[character(24) :: &
        'default_integer','default_logical','default_real','double_precision','default_character', &
        'int8','int16','int32','int64','real32','real64','real128', &
        'c_int','c_float','c_double','c_bool','c_char','c_int32_t','c_int64_t','c_size_t','c_long']
    type processor_model
        integer :: integer_kind=0, logical_kind=0, real_kind=0, double_kind=0, character_kind=0
        integer :: parameters(size(keys)-5)=0
        logical :: gnu_order=.false.
    contains
        procedure :: load
        procedure :: parameter_value
        procedure :: active
        procedure :: wider_integer
    end type
    ! Common GNU Fortran defaults. Leave ABI-dependent C sizes unspecified.
    type(processor_model), parameter :: gfortran_model=processor_model(4,4,4,8,1, &
        [1,2,4,8,4,8,16,4,4,8,1,1,4,8,0,0],.true.)
contains
    ! The INTxx entries are in increasing storage width. Only use this
    ! ordering for the GNU profile, whose signed integer ranges follow it.
    integer function wider_integer(self,a,b) result(kind)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: a,b
        kind=0
        if (a==b) kind=a
        if (.not.self%gnu_order) return
        if (any(a==[1,2,4,8,16]).and.any(b==[1,2,4,8,16])) kind=max(a,b)
    end function

    logical function active(self)
        class(processor_model), intent(in) :: self
        active=self%integer_kind>0.or.self%real_kind>0.or.self%logical_kind>0.or. &
            self%character_kind>0.or.self%double_kind>0.or.any(self%parameters>0)
    end function

    integer function decimal_kind(key) result(value)
        character(*), intent(in) :: key
        integer :: j,d
        value=0
        do j=1,len_trim(key)
            d=iachar(key(j:j))-iachar('0')
            if (d<0.or.d>9.or.value>(huge(value)-9)/10) then
                value=0
                return
            end if
            value=10*value+d
        end do
    end function

    integer function parameter_value(self,id) result(value)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: id
        character(48) :: name
        integer :: i
        value=0
        name=parameter_name(id)
        i=findloc(keys,name(index(name,'::')+2:),dim=1)
        if (i>5) value=self%parameters(i-5)
    end function

    ! Flat TOML subset emitted by tools/processor_probe.f90. Loading
    ! replaces a profile atomically; omitted fields remain unknown.
    subroutine load(self,path,ok,message)
        class(processor_model), intent(inout) :: self
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        integer :: unit,status,line,i,k,values(size(keys))
        character(512) :: text
        character(32) :: number
        ok=.false.
        message='cannot open processor file: '//path
        open(newunit=unit,file=path,action='read',status='old',iostat=status)
        if (status/=0) return
        values=0
        line=0
        do
            text=''
            read(unit,'(a)',advance='no',iostat=status) text
            if (status==iostat_end) exit
            line=line+1
            if (status/=iostat_eor) goto 100
            k=index(text,'#')
            if (k/=0) text(k:)=''
            text=adjustl(text)
            if (text=='') cycle
            k=index(text,'=')
            if (k<2) goto 100
            i=findloc(keys,text(:k-1),dim=1)
            if (i==0) goto 100
            if (values(i)/=0) goto 100
            values(i)=decimal_kind(adjustl(text(k+1:)))
            if (values(i)==0) goto 100
        end do
        close(unit)
        if (all(values==0)) then
            message='empty processor file: '//path
            return
        end if
        self%integer_kind=values(1)
        self%logical_kind=values(2)
        self%real_kind=values(3)
        self%double_kind=values(4)
        self%character_kind=values(5)
        self%parameters=values(6:)
        self%gnu_order=.false.
        message=''
        ok=.true.
        return
100     close(unit)
        write(number,'(i0)') line
        message=path//':'//trim(number)//': invalid or duplicate processor setting'
    end subroutine
end module
