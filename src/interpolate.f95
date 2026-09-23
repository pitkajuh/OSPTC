module interpolate
  use search
  implicit none

contains

  function interpolation_function(x_left, x_middle, y_left,  y_middle, x_value) result(r)
    real(kind(1.d0)), intent(in) :: y_left, x_left, y_middle, x_middle, x_value
    real(kind(1.d0)) :: r
    r=y_left+(x_value-x_left)*(y_middle-y_left)/(x_middle-x_left)
  end function interpolation_function

  function linear_interpolation2(array, x, nx, axis1, axis2) result(r)
    integer, intent(in) :: nx, axis1, axis2
    real(kind(1.d0)), intent(in) :: x
    real(kind(1.d0)), intent(in), dimension(:, :) :: array
    integer :: i
    real(kind(1.d0)) :: r
    r=0.0_8
    i=1

    if(array(axis1, 1)==x) then
       print *, "array(axis1, 1)==x 22"
       i=1
       r=array(axis2, i)
    else if(array(axis1, nx)==x) then
       print *, "array(axis1, nx)==x 22"
       i=nx
       r=array(axis2, i)
    else if(array(axis1, 1)<x .and. array(axis1, 2)>x) then
       print *, "array(axis1, 1)<x .and. array(axis1, 2)>x"
       i=2
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! print *, r
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
       ! print *, r
    else if(array(axis1, 2)<x .and. array(axis1, 3)>x) then
       print *, "array(axis1, 2)<x .and. array(axis1, 3)>x"
       i=3
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
    else if(x>array(axis1, nx)) then
       ! Needs extrapolation
       print *, "Houston, we have a problem, want extrapolation", x
       print *, array(axis1, 1), array(axis2, 1)
       print *, array(axis1, 2), array(axis2, 2)
       print *, array(axis1, 3), array(axis2, 3)
       error stop
    else
       i=binary_search(array, x, nx, axis1)
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
    end if

  end function linear_interpolation2

  function linear_interpolation(array, x, nx, axis1, axis2) result(r)
    integer, intent(in) :: nx, axis1, axis2
    real(kind(1.d0)), intent(in) :: x
    real(kind(1.d0)), intent(in), dimension(:, :) :: array
    integer :: i
    real(kind(1.d0)) :: r
    r=0.0_8
    i=1

    if(array(axis1, 1)==x) then
       print *, "array(axis1, 1)==x"
       i=1
       r=array(axis2, i)
    else if(array(axis1, nx)==x) then
       print *, "array(axis1, nx)==x"
       i=nx
       r=array(axis2, i)
    else if(array(axis1, 1)<x .and. array(axis1, 2)>x) then
       i=2
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! print *, r
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
       ! print *, r
    else if(array(axis1, 2)<x .and. array(axis1, 3)>x) then
       i=3
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
    else if(x>array(axis1, nx)) then
       ! Needs extrapolation
       print *, "Houston, we have a problem, want extrapolation", x
       print *, array(axis1, 1), array(axis2, 1)
       print *, array(axis1, 2), array(axis2, 2)
       print *, array(axis1, 3), array(axis2, 3)
       error stop
    else
       i=binary_search(array, x, nx, axis1)
       r=interpolation_function(array(axis1, i-1), array(axis1, i), array(axis2, i-1), array(axis2, i), x)
       ! r=array(axis2, i-1)+(x-array(axis1, i-1))*(array(axis2, i)-&
       !      array(axis2, i-1))/(array(axis1, i)-array(axis1, i-1))
    end if

  end function linear_interpolation
end module interpolate
