!! Implementation of hp_lambert.
submodule (hp_lambert) hp_lambert_sm
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use AVD, only: avd_d2, avd_init => init, avd_initialised, exp, log, &
        operator(+), operator(-), operator(*)
    use avd_solve, only: avd_solver_t
    implicit none

    real(real64), parameter :: e = exp(1.0_real64)

    ! The equation, in the form used:
    integer, parameter :: PRODUCT = 1     ! w e^w - x = 0
    integer, parameter :: LOG_POS = 2     ! w + ln w - ln x = 0        (w > 0)
    integer, parameter :: LOG_NEG = 3     ! w + ln(-w) - ln(-x) = 0    (w < 0)

    ! Below this value of p = sqrt(2(e x + 1)) the series in p is exact to
    ! rounding (its first term left out is of order p**6)
    real(real64), parameter :: p_series = 1.0e-3_real64

contains

    module subroutine lambert_w(x, w, n, ok)
        real(real64), intent(in)  :: x
        real(real64), intent(out) :: w(2)
        integer, intent(out)      :: n
        logical, intent(out)      :: ok
        real(real64) :: p2, p, u, lx, l1, l2, a, b

        w  = 0
        n  = 0
        ok = .true.
        if (.not. ieee_is_finite(x)) then
            ok = .false.
            return
        end if
        if (.not. avd_initialised()) call avd_init

        ! How far x is above the branch point -1/e, as p**2 = 2(e x + 1).
        ! A p**2 that is rounding either side of 0 is the branch point.
        p2 = 2*(e*x + 1)
        if (p2 < -8*epsilon(1.0_real64)) return
        if (p2 <= 8*epsilon(1.0_real64)) then
            n = 1
            w(1) = -1
            return
        end if
        p = sqrt(p2)

        if (x == 0) then
            n = 1
            return
        end if

        ! --- W0 ---
        n = 1
        if (x < 0 .and. p < p_series) then
            w(1) = branch_series(p)
        else if (x < 0) then
            ! e x < W0 < x (from W = x e^-W with 0 < -W < 1): a bracket in
            ! proportion to the root, however small x is
            if (p < 1) then
                l1 = branch_series(p)
            else
                l1 = x - x*x
            end if
            call solve(PRODUCT, x, e*x, x, l1, w(1), ok)
        else if (x < 1) then
            ! x/2 <= x/(1 + x) <= W0 < x
            call solve(PRODUCT, x, 0.5_real64*x, x, x/(1 + x), w(1), ok)
        else if (x < e) then
            ! W0 <= 1
            call solve(PRODUCT, x, 0.0_real64, 1.0_real64, 0.75_real64*log(1 + x), w(1), ok)
        else
            ! 1 <= W0 <= ln x. The logarithmic form: w e^w itself overflows
            ! near the top of the range, and its slope is enormous
            lx = log(x)
            l1 = lx
            l2 = log(l1)
            call solve(LOG_POS, lx, 1.0_real64, lx, l1 - l2 + l2/l1, w(1), ok)
        end if
        if (.not. ok .or. x > 0) return

        ! --- W-1, for -1/e < x < 0 ---
        n = 2
        if (p < p_series) then
            w(2) = branch_series(-p)
        else
            ! With x = -exp(-u - 1), u > 0:
            !   -1 - sqrt(2u) - u < W-1 < -1 - sqrt(2u) - 2u/3
            ! (Chatzigeorgiou 2013). The logarithmic form again: w e^w
            ! underflows for the smallest x.
            lx = log(-x)
            u  = -lx - 1
            a  = -1 - sqrt(2*u) - u
            b  = -1 - sqrt(2*u) - 2*u/3
            call solve(LOG_NEG, lx, a, b, 0.5_real64*(a + b), w(2), ok)
            ! Should rounding have put the root just outside: a wider one
            if (.not. ok) call solve(LOG_NEG, lx, a - 1, -1.0_real64, b, w(2), ok)
        end if
    end subroutine lambert_w

    ! Either branch beside the branch point: p > 0 gives W0, p < 0 W-1
    pure function branch_series(p) result(w)
        real(real64), intent(in) :: p
        real(real64)             :: w
        w = -1 + p*(1 + p*(-1.0_real64/3 + p*(11.0_real64/72 + p*(-43.0_real64/540 + p*769.0_real64/17280))))
    end function branch_series

    ! The root of the equation in the given form between a and b, from the
    ! guess x0 if that lies between them. c is x, or its logarithm in the
    ! logarithmic forms.
    pure subroutine solve(form, c, a, b, x0, w, ok)
        integer, intent(in)       :: form
        real(real64), intent(in)  :: c, a, b, x0
        real(real64), intent(out) :: w
        logical, intent(out)      :: ok
        type(avd_solver_t) :: s
        type(avd_d2)       :: t, f

        call s%start(a, b, x0)
        do while (.not. s%finished())
            t = avd_d2(s%x(), 1.0_real64, 0.0_real64)
            select case (form)
            case (PRODUCT)
                f = t*exp(t) - c
            case (LOG_POS)
                f = t + log(t) - c
            case default
                f = t + log(-t) - c
            end select
            call s%put(f)
        end do
        ok = s%found()
        w  = s%root()
    end subroutine solve

end submodule hp_lambert_sm
