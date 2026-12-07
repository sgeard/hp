!! Finding a root and an integral of a function that only the caller can
!! evaluate: here, a program of the calculator.
!!
!! Neither procedure calls the function. Each is a stepper: it says at which
!! x it wants the function next (`x`), is told the value there (`put`), and
!! says when it has finished (`finished`). So there are no callbacks, the
!! steppers are pure, and they can be tested on their own (utest_solve.f90).
!!
!!     call s%start(x1, x2)
!!     do while (.not. s%finished())
!!         call s%put(f(s%x()))
!!     end do
!!     if (s%found()) root = s%root()
module hp_solve
    use iso_fortran_env, only: real64
    implicit none
    private

    !! Function evaluations the search for a change of sign may take before
    !! the root is given up
    integer, parameter, public :: SOLVE_EVALS = 100
    !! Evaluations in all. Narrowing a bracket always ends, well inside this
    !! even for a root of high order.
    integer, parameter, public :: SOLVE_EVALS_MAX = 1000
    !! Times the samples of an integral may be doubled: 2**16 - 1 samples
    integer, parameter, public :: INTEG_LEVELS = 16
    !! The accuracy an integral is taken to, relative to the integral of
    !! the function's magnitude
    real(real64), parameter, public :: INTEG_TOL = 1.0e-10_real64

    !! A root of f. The two guesses are taken as a bracket: if f changes
    !! sign between them the bracket is narrowed (Brent's method); if not,
    !! a change of sign is first looked for further and further out, for
    !! at most SOLVE_EVALS evaluations.
    type, public :: solver_t
        private
        integer      :: phase = 0
        integer      :: evals = 0
        logical      :: found_ = .false.
        logical      :: grow_a = .false.     ! the search is moving a, not b
        real(real64) :: a = 0, b = 0, c = 0, fa = 0, fb = 0, fc = 0
        real(real64) :: d = 0, e = 0
        real(real64) :: floor = 0            ! the smallest step worth taking
        real(real64) :: want = 0
    contains
        procedure :: start    => start_solver      !! begin with two guesses
        procedure :: finished => finished_solver   !! true when no more values are wanted
        procedure :: x        => x_solver          !! where the function is wanted next
        procedure :: put      => put_solver        !! the function's value there
        procedure :: found    => found_solver      !! finished with a root
        procedure :: root     => root_solver       !! the root
        procedure :: previous => previous_solver   !! the estimate before it
        procedure :: value    => value_solver      !! the function at the root
    end type solver_t

    !! The integral of f from a to b by Romberg's method. The variable is
    !! changed (x = c + h u (3 - u**2)/2, u from -1 to 1) so that the samples
    !! crowd towards the limits and f is never wanted at a limit itself.
    type, public :: integrator_t
        private
        logical      :: done = .true.
        logical      :: converged_ = .false.
        integer      :: level = 0            ! the samples have been doubled this often
        integer      :: j = 0, nj = 0        ! the sample of this level, and how many
        real(real64) :: mid = 0, half = 0
        real(real64) :: du = 0, u = 0
        real(real64) :: sum = 0, sum_abs = 0
        real(real64) :: trap = 0, trap_abs = 0
        real(real64) :: row(0:INTEG_LEVELS) = 0
        real(real64) :: err = 0, last_err = huge(1.0_real64)
        real(real64) :: best = 0
    contains
        procedure :: start     => start_integrator      !! begin with the two limits
        procedure :: finished  => finished_integrator   !! true when no more values are wanted
        procedure :: x         => x_integrator          !! where the function is wanted next
        procedure :: put       => put_integrator        !! the function's value there
        procedure :: converged => converged_integrator  !! finished, to INTEG_TOL
        procedure :: value     => value_integrator      !! the integral
        procedure :: error     => error_integrator      !! an estimate of its error
    end type integrator_t

    interface
        pure module subroutine start_solver(this, x1, x2)
            class(solver_t), intent(inout) :: this
            real(real64), intent(in)     :: x1, x2
        end subroutine start_solver

        pure module function finished_solver(this) result(r)
            class(solver_t), intent(in) :: this
            logical :: r
        end function finished_solver

        pure module function x_solver(this) result(x)
            class(solver_t), intent(in) :: this
            real(real64) :: x
        end function x_solver

        pure module subroutine put_solver(this, fx)
            class(solver_t), intent(inout) :: this
            real(real64), intent(in)       :: fx
        end subroutine put_solver

        pure module function found_solver(this) result(r)
            class(solver_t), intent(in) :: this
            logical :: r
        end function found_solver

        pure module function root_solver(this) result(x)
            class(solver_t), intent(in) :: this
            real(real64) :: x
        end function root_solver

        pure module function previous_solver(this) result(x)
            class(solver_t), intent(in) :: this
            real(real64) :: x
        end function previous_solver

        pure module function value_solver(this) result(fx)
            class(solver_t), intent(in) :: this
            real(real64) :: fx
        end function value_solver

        pure module subroutine start_integrator(this, a, b)
            class(integrator_t), intent(inout) :: this
            real(real64), intent(in)         :: a, b
        end subroutine start_integrator

        pure module function finished_integrator(this) result(r)
            class(integrator_t), intent(in) :: this
            logical :: r
        end function finished_integrator

        pure module function x_integrator(this) result(x)
            class(integrator_t), intent(in) :: this
            real(real64) :: x
        end function x_integrator

        pure module subroutine put_integrator(this, fx)
            class(integrator_t), intent(inout) :: this
            real(real64), intent(in)           :: fx
        end subroutine put_integrator

        pure module function converged_integrator(this) result(r)
            class(integrator_t), intent(in) :: this
            logical :: r
        end function converged_integrator

        pure module function value_integrator(this) result(v)
            class(integrator_t), intent(in) :: this
            real(real64) :: v
        end function value_integrator

        pure module function error_integrator(this) result(e)
            class(integrator_t), intent(in) :: this
            real(real64) :: e
        end function error_integrator
    end interface

end module hp_solve
