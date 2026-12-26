! Bounded arithmetic for expression facts, declarations and stored formulas.
! The caller resolves names and checks intrinsic visibility in its own scope.
module integer_values
    use iso_fortran_env, only: int64
    use array_characteristics, only: unknown_bound
    use expressions, only: literal_node,name_node,negative,reference_node,add,subtract,multiply,divide,power
    use intrinsic_catalog, only: procedures
    implicit none
    private
    public :: integer_operation,integer_intrinsic,integer_stack,integer_instruction,reduce_integer
    ! Implementation limits, independent of the selected Fortran processor.
    integer, parameter, public :: max_terms=128,integer_limit=huge(0)/2-1
    integer, parameter, public :: max_integer_args=16, evaluation_depth=24
    ! Names in a closed procedure formula have already become dummy slots.
    type integer_instruction
        integer :: op=0,value=0
    end type
    type integer_stack
        private
        integer :: values(max_terms),n=0
    contains
        procedure :: reset
        procedure :: apply
        procedure :: result
    end type
contains
    pure subroutine reset(self)
        class(integer_stack), intent(inout) :: self
        self%n=0
    end subroutine

    pure integer function result(self) result(x)
        class(integer_stack), intent(in) :: self
        x=unknown_bound
        if (self%n==1) x=self%values(1)
    end function

    ! Operand: literal or resolved value, or argument count for an intrinsic.
    ! Stop on the first unsupported operation, missing operand or overflow.
    logical function apply(self,op,operand,id) result(ok)
        class(integer_stack), intent(inout) :: self
        integer, intent(in) :: op,operand
        integer, optional, intent(in) :: id
        integer :: n,x
        ok=.false.
        n=self%n
        select case(op)
        case(name_node,literal_node)
            if (n==size(self%values)) return
            n=n+1
            x=operand
        case(negative)
            if (n<1) return
            x=-self%values(n)
        case(reference_node)
            if (.not.present(id).or.operand<1.or.operand>n) return
            n=n-operand+1
            x=integer_intrinsic(id,self%values(n:self%n))
        case default
            if (n<2) return
            n=n-1
            x=integer_operation(op,self%values(n),self%values(n+1))
        end select
        if (x==unknown_bound) return
        self%values(n)=x
        self%n=n
        ok=.true.
    end function

    pure integer function integer_operation(op,l,r) result(x)
        integer, intent(in) :: op,l,r
        integer(int64) :: wide,factor
        integer :: exponent
        x=unknown_bound
        if (l==unknown_bound.or.r==unknown_bound) return
        wide=l
        select case(op)
        case(add)
            wide=wide+r
        case(subtract)
            wide=wide-r
        case(multiply)
            wide=wide*r
        case(divide)
            if (r==0) return
            wide=wide/r
        case(power)
            if (l==0.and.r<=0) return
            if (r<0.and.abs(l)>1) then
                x=0
                return
            end if
            exponent=abs(r)
            factor=l
            wide=1
            do while(exponent>0)
                if (btest(exponent,0)) wide=wide*factor
                if (abs(wide)>integer_limit) return
                exponent=exponent/2
                if (exponent==0) exit
                factor=factor*factor
                if (abs(factor)>integer_limit) return
            end do
        case default
            return
        end select
        if (abs(wide)<=integer_limit) x=int(wide)
    end function

    pure integer function reduce_integer(name,values) result(x)
        character(*), intent(in) :: name
        integer, intent(in) :: values(:)
        integer :: i,op
        x=unknown_bound
        if (any(values==unknown_bound)) return
        select case(name)
        case('sum','product')
            op=merge(add,multiply,name=='sum')
            x=merge(0,1,op==add)
            do i=1,size(values)
                x=integer_operation(op,x,values(i))
                if (x==unknown_bound) return
            end do
        case('minval')
            if (size(values)>0) x=minval(values)
        case('maxval')
            if (size(values)>0) x=maxval(values)
        end select
    end function

    pure integer function integer_intrinsic(id,values) result(x)
        integer, intent(in) :: id,values(:)
        integer :: n
        x=unknown_bound
        n=size(values)
        if (id<=0.or.id>size(procedures).or.n<1.or.any(values==unknown_bound)) return
        select case(procedures(id)%name)
        case('abs')
            if (n==1) x=abs(values(1))
        case('max')
            if (n>=2) x=maxval(values)
        case('min')
            if (n>=2) x=minval(values)
        case('mod','modulo','sign','dim')
            if (n/=2) return
            associate(a=>values(1),b=>values(2))
                select case(procedures(id)%name)
                case('mod')
                    if (b/=0) x=mod(a,b)
                case('modulo')
                    if (b/=0) x=modulo(a,b)
                case('sign')
                    x=sign(a,b)
                case('dim')
                    x=dim(a,b)
                    if (x>integer_limit) x=unknown_bound
                end select
            end associate
        end select
    end function
end module
