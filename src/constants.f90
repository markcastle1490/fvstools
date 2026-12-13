module constants
!
!This file contains constants that are used for the FORTRAN 
!implementation of stand-attribute-functions.R in the fvstools package.
!
    use, intrinsic :: iso_c_binding, only: c_int, c_double
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    implicit none
    save

    real(c_double), parameter :: r_slope = 1.605_c_double
    real(c_double), parameter :: f_con = 0.005454154_c_double
    real(c_double), parameter :: pi = 3.141593_c_double

end module