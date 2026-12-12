submodule (hp_solve) hp_solve_sm
    implicit none

    ! What a solver is waiting for
    integer, parameter :: P_DONE = 0, P_FIRST = 1, P_SECOND = 2, P_SEARCH = 3, P_NARROW = 4

    real(real64), parameter :: eps = epsilon(1.0_real64)
    real(real64), parameter :: grow = 1.6_real64       ! how fast the search widens
    real(real64), parameter :: nudge = 1.0e-2_real64   ! apart, for two equal guesses

    integer, parameter :: MIN_LEVEL = 4    ! an integral is not believed on fewer samples

contains

    ! ---- solver --------------------------------------------------------------

    pure module subroutine start_solver(this, x1, x2)
        class(solver_t), intent(inout) :: this
        real(real64), intent(in)       :: x1, x2

        this%evals  = 0
        this%found_ = .false.
        this%a = x1
        this%b = x2
        if (x1 == x2) this%b = x1 + nudge*max(abs(x1), 1.0_real64)
        this%floor = eps*max(abs(this%a), abs(this%b))
        this%phase = P_FIRST
        this%want  = this%a
    end subroutine start_solver

    pure module function finished_solver(this) result(r)
        class(solver_t), intent(in) :: this
        logical :: r
        r = this%phase == P_DONE
    end function finished_solver

    pure module function x_solver(this) result(x)
        class(solver_t), intent(in) :: this
        real(real64) :: x
        x = this%want
    end function x_solver

    pure module subroutine put_solver(this, fx)
        class(solver_t), intent(inout) :: this
        real(real64), intent(in)       :: fx

        this%evals = this%evals + 1
        select case (this%phase)
        case (P_FIRST)
            this%fa = fx
            this%phase = P_SECOND
            this%want  = this%b
            return
        case (P_SECOND)
            this%fb = fx
        case (P_SEARCH)
            call widened(this, fx)
        case (P_NARROW)
            this%fb = fx
        case default
            return
        end select
        if (this%phase /= P_NARROW) call settle(this)
        if (this%phase == P_NARROW) call narrow(this)
        if (this%phase == P_SEARCH .and. this%evals >= SOLVE_EVALS) this%phase = P_DONE
        if (this%phase == P_NARROW .and. this%evals >= SOLVE_EVALS_MAX) this%phase = P_DONE
    end subroutine put_solver

    ! The search has a value at its new point. The change of sign, if there
    ! is one now, lies between the new point and the one it moved from.
    pure subroutine widened(this, fx)
        type(solver_t), intent(inout) :: this
        real(real64), intent(in)      :: fx

        if (this%grow_a) then
            if (differ(fx, this%fa)) then
                this%b  = this%a
                this%fb = this%fa
            end if
            this%a  = this%want
            this%fa = fx
        else
            if (differ(fx, this%fb)) then
                this%a  = this%b
                this%fa = this%fb
            end if
            this%b  = this%want
            this%fb = fx
        end if
    end subroutine widened

    ! With a value at each end: a root at an end, a bracket to narrow, or
    ! one more step outward from the end where the function is smaller
    pure subroutine settle(this)
        type(solver_t), intent(inout) :: this
        real(real64) :: t

        if (this%fa == 0) then
            ! a is the root: make it b, the best estimate
            t = this%a;  this%a = this%b;    this%b = t
            t = this%fa; this%fa = this%fb;  this%fb = t
        end if
        if (this%fb == 0) then
            this%found_ = .true.
            this%phase  = P_DONE
        else if (differ(this%fa, this%fb)) then
            this%c  = this%b
            this%fc = this%fb
            this%d  = this%b - this%a
            this%e  = this%d
            this%phase = P_NARROW
        else
            this%grow_a = abs(this%fa) < abs(this%fb)
            if (this%grow_a) then
                this%want = this%a + grow*(this%a - this%b)
            else
                this%want = this%b + grow*(this%b - this%a)
            end if
            this%phase = P_SEARCH
        end if
    end subroutine settle

    ! One step of Brent's method, as far as the next point at which the
    ! function is wanted. b is the best estimate, a the one before, and the
    ! root lies between b and c.
    pure subroutine narrow(this)
        type(solver_t), intent(inout) :: this
        real(real64) :: p, q, r, s, tol, xm

        associate (a => this%a, b => this%b, c => this%c, fa => this%fa, fb => this%fb, &
                   fc => this%fc, d => this%d, e => this%e)
            if (.not. differ(fb, fc)) then
                c  = a
                fc = fa
                d  = b - a
                e  = d
            end if
            if (abs(fc) < abs(fb)) then
                a  = b;  b  = c;  c  = a
                fa = fb; fb = fc; fc = fa
            end if
            tol = 2*eps*abs(b) + 0.5_real64*this%floor
            xm  = 0.5_real64*(c - b)
            if (abs(xm) <= tol .or. fb == 0) then
                this%found_ = .true.
                this%phase  = P_DONE
                return
            end if
            if (abs(e) >= tol .and. abs(fa) > abs(fb)) then
                s = fb/fa
                if (a == c) then
                    p = 2*xm*s
                    q = 1 - s
                else
                    q = fa/fc
                    r = fb/fc
                    p = s*(2*xm*q*(q - r) - (b - a)*(r - 1))
                    q = (q - 1)*(r - 1)*(s - 1)
                end if
                if (p > 0) q = -q
                p = abs(p)
                if (2*p < min(3*xm*q - abs(tol*q), abs(e*q))) then
                    e = d
                    d = p/q
                else
                    d = xm
                    e = d
                end if
            else
                d = xm
                e = d
            end if
            a  = b
            fa = fb
            if (abs(d) > tol) then
                b = b + d
            else
                b = b + sign(tol, xm)
            end if
            this%want = b
        end associate
    end subroutine narrow

    ! True when two values are on opposite sides of zero
    pure function differ(f1, f2) result(r)
        real(real64), intent(in) :: f1, f2
        logical :: r
        r = (f1 > 0 .and. f2 < 0) .or. (f1 < 0 .and. f2 > 0)
    end function differ

    pure module function found_solver(this) result(r)
        class(solver_t), intent(in) :: this
        logical :: r
        r = this%found_
    end function found_solver

    pure module function root_solver(this) result(x)
        class(solver_t), intent(in) :: this
        real(real64) :: x
        x = this%b
    end function root_solver

    pure module function previous_solver(this) result(x)
        class(solver_t), intent(in) :: this
        real(real64) :: x
        x = this%a
    end function previous_solver

    pure module function value_solver(this) result(fx)
        class(solver_t), intent(in) :: this
        real(real64) :: fx
        fx = this%fb
    end function value_solver

    ! ---- integrator ----------------------------------------------------------

    pure module subroutine start_integrator(this, a, b)
        class(integrator_t), intent(inout) :: this
        real(real64), intent(in)           :: a, b

        this%done       = .true.
        this%converged_ = .false.
        this%level      = 0
        this%trap       = 0
        this%trap_abs   = 0
        this%row        = 0
        this%err        = 0
        this%last_err   = huge(1.0_real64)
        this%best       = 0
        this%mid  = 0.5_real64*(a + b)
        this%half = 0.5_real64*(b - a)
        if (a == b) then
            this%converged_ = .true.
        else
            this%done = .false.
            call begin_level(this)
        end if
    end subroutine start_integrator

    ! The next level halves the spacing in u: its new samples lie midway
    ! between the ones already taken
    pure subroutine begin_level(this)
        type(integrator_t), intent(inout) :: this
        this%level   = this%level + 1
        this%nj      = 2**(this%level - 1)
        this%du      = 2.0_real64/(2*this%nj)
        this%j       = 1
        this%sum     = 0
        this%sum_abs = 0
        this%u       = -1 + this%du
    end subroutine begin_level

    pure module function finished_integrator(this) result(r)
        class(integrator_t), intent(in) :: this
        logical :: r
        r = this%done
    end function finished_integrator

    pure module function x_integrator(this) result(x)
        class(integrator_t), intent(in) :: this
        real(real64) :: x
        associate (u => this%u)
            x = this%mid + this%half*0.5_real64*u*(3 - u*u)
        end associate
    end function x_integrator

    pure module subroutine put_integrator(this, fx)
        class(integrator_t), intent(inout) :: this
        real(real64), intent(in)           :: fx
        real(real64) :: g, old, new, f4, threshold
        integer :: m

        if (this%done) return
        ! f dx/du at this sample
        g = fx*this%half*1.5_real64*(1 - this%u*this%u)
        this%sum     = this%sum + g
        this%sum_abs = this%sum_abs + abs(g)
        if (this%j < this%nj) then
            this%j = this%j + 1
            this%u = -1 + (2*this%j - 1)*this%du
            return
        end if

        ! The level is complete: the trapezium rule on all the samples so
        ! far, then Romberg's row from it
        this%trap     = 0.5_real64*this%trap     + this%du*this%sum
        this%trap_abs = 0.5_real64*this%trap_abs + this%du*this%sum_abs
        old = this%row(0)
        this%row(0) = this%trap
        f4 = 1
        do m = 1, this%level - 1
            f4  = 4*f4
            new = this%row(m-1) + (this%row(m-1) - old)/(f4 - 1)
            old = this%row(m)
            this%row(m) = new
        end do
        new = this%row(this%level - 1)
        this%last_err = this%err
        this%err  = abs(new - this%best)
        this%best = new

        threshold = INTEG_TOL*this%trap_abs
        if (.not. threshold <= huge(threshold)) then
            ! The sums have overflowed: Infinity <= Infinity is no agreement
            this%done = .true.
        else if (this%level >= MIN_LEVEL .and. this%err <= threshold .and. this%last_err <= threshold) then
            this%converged_ = .true.
            this%done = .true.
        else if (this%level >= INTEG_LEVELS) then
            this%done = .true.
        else
            call begin_level(this)
        end if
    end subroutine put_integrator

    pure module function converged_integrator(this) result(r)
        class(integrator_t), intent(in) :: this
        logical :: r
        r = this%converged_
    end function converged_integrator

    pure module function value_integrator(this) result(v)
        class(integrator_t), intent(in) :: this
        real(real64) :: v
        v = this%best
    end function value_integrator

    pure module function error_integrator(this) result(e)
        class(integrator_t), intent(in) :: this
        real(real64) :: e
        e = this%err
    end function error_integrator

end submodule hp_solve_sm
