program driver
    implicit none
    integer :: i,n,result
    real :: a,b,c,x(260),y(260),expected(260)
    a=-1.25
    b=2.5
    call add(a,b,c)
    if (c/=1.25) error stop 'add'
    call difference(result,7,3)
    if (result/=28) error stop 'difference'
    do i=1,size(x)
        x(i)=real(i-130)/8
    end do
    ! Include empty arrays, vector tails, and a guard on each side.
    do n=-2,257
        y=x+0.5
        expected=y
        if (n>0) expected(2:n+1)=a*x(2:n+1)+y(2:n+1)
        call axpy(n,a,x(2),y(2))
        if (any(y/=expected)) error stop 'axpy'
        call update(y(2),x(2),n)
        if (n>0) expected(2:n+1)=x(2:n+1)-expected(2:n+1)
        if (any(y/=expected)) error stop 'update'
        call array_sum(n,x(2),y(2))
        if (n>0) expected(2:n+1)=x(2:n+1)+expected(2:n+1)
        if (any(y/=expected)) error stop 'array_sum'
        do i=1,size(x)
            if (x(i)/=real(i-130)/8) error stop 'input modified'
        end do
        write(*,'(*(z8.8))') transfer(y,[0])
    end do
end program
