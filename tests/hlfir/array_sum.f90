subroutine array_sum(n,x,y)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: x(n)
    real, intent(inout) :: y(n)
    y = x + y
end subroutine
