!! Lambert's W: the real w with w e^w = x.
!!
!! For x >= 0 there is one (the principal branch, W0); for -1/e < x < 0
!! there are two, W0 in (-1, 0) and W-1 below -1; at x = -1/e they meet at
!! -1; below it there is none.
!!
!! Each root is found by the solver of autodiff (avd_solve), in a bracket
!! known to hold it, from the equation in the form that is well scaled
!! there, with its derivatives by automatic differentiation. Close to the
!! branch point, where the two roots run together and no iteration
!! converges well, the series in sqrt(2(e x + 1)) is the answer.
module hp_lambert
    use iso_fortran_env, only: real64
    implicit none
    private

    public :: lambert_w

    interface
        !! The real roots of w e^w = x: n of them (0, 1 or 2) in w, W0 first.
        !! ok is false if a root that exists was not found (w is then not
        !! to be used); it does not happen for a finite x.
        module subroutine lambert_w(x, w, n, ok)
            real(real64), intent(in)  :: x
            real(real64), intent(out) :: w(2)
            integer, intent(out)      :: n
            logical, intent(out)      :: ok
        end subroutine lambert_w
    end interface

end module hp_lambert
