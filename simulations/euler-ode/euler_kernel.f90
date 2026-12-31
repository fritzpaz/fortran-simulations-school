! From deSolve.for, CMS 495, March 2021. Return every step for plotting.
subroutine solve(h,n,ys) bind(C)
  implicit none
  real, value :: h
  integer, value :: n
  real :: x, y, ys(0:n)
  integer :: i
  x = 0.0
  y = 1.0
  ys(0) = y
  do i = 1,n
    x = x + h
    y = y + (h * f(x, y))
    ys(i) = y
  end do
contains
  real function f(x,y)
    real :: x,y
    f = (x**3) * (exp(-2*x)) - (2*y)
  end function
end subroutine
