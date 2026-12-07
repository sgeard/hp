!! Unit tests for hp_solve: the root finder and the integrator on their own,
!! with ordinary Fortran functions standing in for the calculator's programs.
program utest_solve
    use iso_fortran_env, only: real64
    use hp_solve
    implicit none

    integer, parameter :: F_QUAD = 1, F_COS = 2, F_CUBE = 3, F_NONE = 4, F_LIN = 5, &
                          F_SIN = 6, F_RECIP = 7, F_PI = 8, F_SQRT = 9, F_ONE = 10, &
                          F_ODD = 11, F_STEP = 12, F_EXP = 13
    real(real64), parameter :: pi = 3.14159265358979323846_real64

    integer :: n_passed = 0, n_failed = 0
    real(real64) :: x, prev, fx, v, err
    integer :: n
    logical :: good

    ! --- solve: a bracket to start with ---
    call solve(F_QUAD, 1.0_real64, 2.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - sqrt(2.0_real64)) < 1d-14, 'x**2 - 2 between 1 and 2')
    call check(abs(fx) < 1d-14 .and. abs(prev - x) < 1d-6, 'with the value there and the estimate before')
    call check(n < 20, 'in few evaluations')
    call solve(F_QUAD, 2.0_real64, 1.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - sqrt(2.0_real64)) < 1d-14, 'the guesses in either order')
    call solve(F_QUAD, -1.0_real64, -2.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x + sqrt(2.0_real64)) < 1d-14, 'the bracket chooses the root')
    call solve(F_COS, 1.0_real64, 2.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - pi/2) < 1d-14, 'cos between 1 and 2')
    call solve(F_STEP, -1.0_real64, 3.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - 1) < 1d-12 .and. n < SOLVE_EVALS, 'a jump through zero is found by halving')

    ! --- solve: a root at a guess ---
    call solve(F_LIN, 3.0_real64, 5.0_real64, good, x, prev, fx, n)
    call check(good .and. x == 3 .and. fx == 0 .and. n == 2, 'a root at the first guess')
    call solve(F_LIN, 5.0_real64, 3.0_real64, good, x, prev, fx, n)
    call check(good .and. x == 3 .and. fx == 0 .and. n == 2, 'a root at the second guess')

    ! --- solve: no change of sign between the guesses ---
    call solve(F_QUAD, 3.0_real64, 4.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - sqrt(2.0_real64)) < 1d-14, 'the search goes outward to a change of sign')
    call solve(F_LIN, 100.0_real64, 101.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - 3) < 1d-13, 'and as far as it has to')
    call solve(F_EXP, 0.0_real64, 0.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x - log(5.0_real64)) < 1d-14, 'two equal guesses are moved apart')
    call solve(F_CUBE, -1.0_real64, 2.0_real64, good, x, prev, fx, n)
    call check(good .and. abs(x) < 1d-15 .and. n < SOLVE_EVALS_MAX, 'a triple root at zero, slowly')

    ! --- solve: giving up ---
    call solve(F_NONE, 1.0_real64, 2.0_real64, good, x, prev, fx, n)
    call check(.not. good .and. n == SOLVE_EVALS, 'x**2 + 1 has no root: given up at the limit')

    ! --- integ ---
    call integ(F_SIN, 0.0_real64, pi, good, v, err, n)
    call check(good .and. abs(v - 2) < 1d-10, 'sin from 0 to pi')
    call check(err < 1d-9 .and. n < 1000, 'with a small error estimate, in few samples')
    call integ(F_SIN, pi, 0.0_real64, good, v, err, n)
    call check(good .and. abs(v + 2) < 1d-10, 'the limits the other way round change the sign')
    call integ(F_RECIP, 1.0_real64, exp(1.0_real64), good, v, err, n)
    call check(good .and. abs(v - 1) < 1d-10, '1/x from 1 to e')
    call integ(F_PI, 0.0_real64, 1.0_real64, good, v, err, n)
    call check(good .and. abs(v - pi) < 1d-10, '4/(1 + x**2) from 0 to 1')
    call integ(F_ONE, 2.0_real64, 7.0_real64, good, v, err, n)
    call check(good .and. abs(v - 5) < 1d-12, 'a constant')
    call integ(F_ODD, -1.0_real64, 1.0_real64, good, v, err, n)
    call check(good .and. abs(v) < 1d-10, 'an odd function over a symmetric range is 0')
    call integ(F_SQRT, 0.0_real64, 1.0_real64, good, v, err, n)
    call check(good .and. abs(v - 2.0_real64/3) < 1d-8, 'sqrt from 0, where its slope is infinite')
    call integ(F_RECIP, 0.0_real64, 1.0_real64, good, v, err, n)
    call check(.not. good .and. n == 2**INTEG_LEVELS - 1, '1/x from 0 does not converge: given up at the limit')
    call integ(F_SIN, 1.5_real64, 1.5_real64, good, v, err, n)
    call check(good .and. v == 0 .and. n == 0, 'equal limits give 0 with no samples')

    write(*,'(/a,i0,a,i0)') 'Passed: ', n_passed, '  Failed: ', n_failed
    if (n_failed > 0) error stop 1

contains

    pure function f(which, x) result(y)
        integer, intent(in)      :: which
        real(real64), intent(in) :: x
        real(real64) :: y
        select case (which)
        case (F_QUAD);  y = x*x - 2
        case (F_COS);   y = cos(x)
        case (F_CUBE);  y = x**3
        case (F_NONE);  y = x*x + 1
        case (F_LIN);   y = x - 3
        case (F_SIN);   y = sin(x)
        case (F_RECIP); y = 1/x
        case (F_PI);    y = 4/(1 + x*x)
        case (F_SQRT);  y = sqrt(x)
        case (F_ONE);   y = 1
        case (F_ODD);   y = x**3 + sin(x)
        case (F_STEP);  y = merge(-1.0_real64, 2.0_real64, x < 1)
        case default;   y = exp(x) - 5
        end select
    end function f

    subroutine solve(which, x1, x2, good, x, prev, fx, n)
        integer, intent(in)       :: which
        real(real64), intent(in)  :: x1, x2
        logical, intent(out)      :: good
        real(real64), intent(out) :: x, prev, fx
        integer, intent(out)      :: n
        type(solver_t) :: s

        n = 0
        call s%start(x1, x2)
        do while (.not. s%finished())
            n = n + 1
            call s%put(f(which, s%x()))
        end do
        good = s%found()
        x    = s%root()
        prev = s%previous()
        fx   = s%value()
    end subroutine solve

    subroutine integ(which, a, b, good, v, err, n)
        integer, intent(in)       :: which
        real(real64), intent(in)  :: a, b
        logical, intent(out)      :: good
        real(real64), intent(out) :: v, err
        integer, intent(out)      :: n
        type(integrator_t) :: s

        n = 0
        call s%start(a, b)
        do while (.not. s%finished())
            n = n + 1
            call s%put(f(which, s%x()))
        end do
        good = s%converged()
        v    = s%value()
        err  = s%error()
    end subroutine integ

    subroutine check(cond, what)
        logical, intent(in)      :: cond
        character(*), intent(in) :: what
        if (cond) then
            n_passed = n_passed + 1
            write(*,'(a)') 'PASS: '//what
        else
            n_failed = n_failed + 1
            write(*,'(a)') 'FAIL: '//what
        end if
    end subroutine check

end program utest_solve
