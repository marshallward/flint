module geometry
  implicit none
#define SCALE 2
contains
  integer function area(width, height)
    integer, intent(in) :: width, height
#ifdef DEBUG
    print *, 'area', width, height
#endif
    area = SCALE * width * &
           height
  end function area
end module geometry
