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
        'c_int','c_float','c_double','c_bool','c_char','c_int32_t','c_int64_t','c_size_t','c_long', &
        'ascii','iso_10646','c_int8_t','c_int16_t','c_signed_char','c_short','c_long_long', &
        'c_float_complex','c_double_complex','c_long_double','c_long_double_complex','c_intptr_t','c_ptrdiff_t', &
        'c_int_least8_t','c_int_least16_t','c_int_least32_t','c_int_least64_t', &
        'c_int_fast8_t','c_int_fast16_t','c_int_fast32_t','c_int_fast64_t','c_intmax_t']
    integer, parameter :: max_kinds=16
    type selection
        integer :: kind=0, digits=0, exponent=0
    end type
    type processor_model
        integer :: integer_kind=0, logical_kind=0, real_kind=0, double_kind=0, character_kind=0
        integer :: parameters(size(keys)-5)=0
        logical :: gnu_order=.false.
        type(selection) :: integers(max_kinds),reals(max_kinds),logicals(max_kinds)
    contains
        procedure :: load
        procedure :: parameter_value
        procedure :: active
        procedure :: wider_integer
        procedure :: select_integer
        procedure :: select_logical
        procedure :: select_real
        procedure :: select_character
    end type
    ! Common GNU Fortran defaults. Leave ABI-dependent C sizes unspecified.
    type(processor_model), parameter :: gfortran_model=processor_model(4,4,4,8,1, &
        [1,2,4,8,4,8,16,4,4,8,1,1,4,8,0,0,1,4,1,2,1,2,8,4,8,0,0,0,0,1,2,4,8,0,0,0,0,0],.true., &
        [selection(1,2),selection(2,4),selection(4,9),selection(8,18),selection(16,38), &
         spread(selection(),1,max_kinds-5)], &
        [selection(4,6,37),selection(8,15,307),selection(10,18,4931),selection(16,33,4931), &
         spread(selection(),1,max_kinds-4)], &
        [selection(1,8),selection(2,16),selection(4,32),selection(8,64),selection(16,128), &
         spread(selection(),1,max_kinds-5)])
contains
    ! Zero is an unresolved or unusable selector, never a default kind.
    integer function choose(table,digits,exponent) result(value)
        type(selection), intent(in) :: table(:)
        integer, intent(in) :: digits,exponent
        integer :: i,best
        value=0
        best=huge(best)
        do i=1,size(table)
            associate(s=>table(i))
                if (s%kind==0.or.s%digits<digits.or.s%exponent<exponent) cycle
                if (s%digits>best.or.(s%digits==best.and.s%kind>=value)) cycle
                best=s%digits
                value=s%kind
            end associate
        end do
    end function

    integer function select_integer(self,r) result(value)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: r
        value=choose(self%integers,r,0)
    end function

    integer function select_logical(self,bits) result(value)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: bits
        value=choose(self%logicals,bits,0)
    end function

    integer function select_real(self,p,r,radix) result(value)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: p,r,radix
        value=0
        if (radix==2) value=choose(self%reals,p,r)
    end function

    integer function select_character(self,name) result(value)
        class(processor_model), intent(in) :: self
        character(*), intent(in) :: name
        value=0
        select case(name)
        case('default')
            value=self%character_kind
        case('ascii','iso_10646')
            value=self%parameters(findloc(keys,name,dim=1)-5)
        end select
    end function

    ! File profiles may number their kinds in any order.
    integer function wider_integer(self,a,b) result(kind)
        class(processor_model), intent(in) :: self
        integer, intent(in) :: a,b
        integer :: i,ra,rb
        kind=0
        if (a==b) then
            kind=a
            return
        end if
        if (self%gnu_order) then
            if (any(a==[1,2,4,8,16]).and.any(b==[1,2,4,8,16])) kind=max(a,b)
            return
        end if
        ra=0
        rb=0
        do i=1,size(self%integers)
            associate(s=>self%integers(i))
                if (s%kind==0) exit
                if (s%kind==a) ra=s%digits
                if (s%kind==b) rb=s%digits
            end associate
        end do
        if (ra>0.and.rb>0.and.ra/=rb) kind=merge(a,b,ra>rb)
    end function

    logical function active(self)
        class(processor_model), intent(in) :: self
        active=self%integer_kind>0.or.self%real_kind>0.or.self%logical_kind>0.or. &
            self%character_kind>0.or.self%double_kind>0.or.any(self%parameters>0).or. &
            self%integers(1)%kind>0.or.self%logicals(1)%kind>0.or.self%reals(1)%kind>0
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
        type(processor_model) :: profile
        integer :: v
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
            v=decimal_kind(adjustl(text(k+1:)))
            if (v==0) goto 100
            if (i==0) then
                if (.not.add_selection(profile,trim(text(:k-1)),v)) goto 100
                cycle
            end if
            if (values(i)/=0) goto 100
            values(i)=v
        end do
        close(unit)
        if (all(values==0).and..not.profile%active()) then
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
        self%integers=profile%integers
        self%reals=profile%reals
        self%logicals=profile%logicals
        message=''
        ok=.true.
        return
100     close(unit)
        write(number,'(i0)') line
        message=path//':'//trim(number)//': invalid or duplicate processor setting'
    end subroutine

    logical function add_selection(profile,key,value) result(ok)
        type(processor_model), target, intent(inout) :: profile
        character(*), intent(in) :: key
        integer, intent(in) :: value
        type(selection), pointer :: table(:)
        integer :: n,p,r,i
        ok=.false.
        n=index(key,'_')
        if (n==0) return
        r=0
        select case(key(:n-1))
        case('integer')
            table=>profile%integers
            p=decimal_kind(key(n+1:))
        case('logical')
            table=>profile%logicals
            p=decimal_kind(key(n+1:))
        case('real')
            table=>profile%reals
            i=index(key,'_',back=.true.)
            if (i==n) return
            p=decimal_kind(key(n+1:i-1))
            r=decimal_kind(key(i+1:))
            if (r==0) return
        case default
            return
        end select
        if (p==0) return
        do i=1,size(table)
            if (table(i)%digits==p.and.table(i)%exponent==r) return
            if (table(i)%kind/=0) cycle
            table(i)=selection(value,p,r)
            ok=.true.
            return
        end do
    end function
end module
