program demo
  use geometry, only: area
  integer :: x; x = 2
  if (x.gt.1) print *, AREA(x, 3) ! area
  print *, 'continued &
   &area'
end program demo
