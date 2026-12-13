! Implementation of the linalg module - see linalg.f90 for what it is for.
!
submodule (linalg) linalg_sm

    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none

    real(real64), parameter :: zero = 0.0_real64
    real(real64), parameter :: one  = 1.0_real64

contains

    ! ------------------------------------------------------------------
    ! The one-shot face
    ! ------------------------------------------------------------------
    pure module subroutine linalg_lsq(a, b, x, rank, stat, errmsg, rcond, rnorm)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),                  intent(in)            :: b(:)
        real(real64),                  intent(out)           :: x(:)
        integer,                       intent(out), optional :: rank
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(in),  optional :: rcond
        real(real64),                  intent(out), optional :: rnorm

        type(linalg_cod_t) :: f
        integer            :: st

        x = zero
        if (present(rank)) rank = -1

        call linalg_cod(a, f, st, errmsg, rcond)
        if (st /= linalg_ok) then
            if (present(stat)) stat = st
            return
        end if

        call linalg_solve(f, b, x, st, errmsg, rnorm)
        if (present(stat)) stat = st
        if (st == linalg_ok .and. present(rank)) rank = f%k
    end subroutine linalg_lsq

    ! ------------------------------------------------------------------
    ! Column-pivoted Householder QR
    ! ------------------------------------------------------------------
    pure module subroutine linalg_qrp(a, f, tau, jpvt, stat, errmsg)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: f(:,:)
        real(real64),     allocatable, intent(out)           :: tau(:)
        integer,          allocatable, intent(out)           :: jpvt(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: cnorm(:), onorm(:)
        real(real64)              :: t, t2, tol3z, rsmall, r
        integer                   :: m, n, mn, j, l, p

        call succeed(stat, errmsg)

        m  = size(a, 1)
        n  = size(a, 2)
        mn = min(m, n)

        allocate(f, source = a)
        allocate(tau(max(mn, 1)), source = zero)
        allocate(jpvt(n))
        jpvt = [(j, j = 1, n)]
        if (mn == 0) return

        allocate(cnorm(n))
        columns: do j = 1, n
            cnorm(j) = norm2(f(:,j))
        end do columns
        allocate(onorm, source = cnorm)
        tol3z = sqrt(epsilon(one))
        ! A ratio under rsmall squares to under eps/4, which 1 - r**2 cannot
        ! resolve; testing it first never forms the (possibly subnormal) square.
        ! cnorm/onorm needs no such test: a kept downdate leaves its square
        ! over tol3z, so the ratio stays above sqrt(tol3z).
        rsmall = 0.5_real64 * tol3z

        reduce: do j = 1, mn
            ! Pivot on the largest remaining column norm.  Ordering the
            ! diagonal of R by magnitude is what lets the rank be read off it.
            p = j - 1 + maxloc(cnorm(j:n), 1)
            if (p /= j) then
                call swap_cols(f, j, p)
                call swap_int(jpvt, j, p)
                call swap_real(cnorm, j, p)
                call swap_real(onorm, j, p)
            end if

            call house(f(j:m, j), tau(j))
            if (j < n) call apply_left(f(j+1:m, j), tau(j), f(j:m, j+1:n))

            ! Downdate the trailing column norms, recomputing when the
            ! downdate has lost too much of its accuracy (LAPACK's criterion).
            downdate: do l = j + 1, n
                if (cnorm(l) <= zero) cycle downdate
                r = abs(f(j,l)) / cnorm(l)
                if (r < rsmall) then
                    t = one
                else
                    t = max(one - r**2, zero)
                end if
                t2 = t * (cnorm(l) / onorm(l))**2
                if (t2 <= tol3z) then
                    if (j < m) then
                        cnorm(l) = norm2(f(j+1:m, l))
                    else
                        cnorm(l) = zero
                    end if
                    onorm(l) = cnorm(l)
                else
                    cnorm(l) = cnorm(l) * sqrt(t)
                end if
            end do downdate
        end do reduce
    end subroutine linalg_qrp

    ! ------------------------------------------------------------------
    ! QR completed to a complete orthogonal decomposition
    ! ------------------------------------------------------------------
    pure module subroutine linalg_cod(a, f, stat, errmsg, rcond)
        real(real64),                  intent(in)            :: a(:,:)
        type(linalg_cod_t),            intent(out)           :: f
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(in),  optional :: rcond

        real(real64) :: rc, big
        integer      :: m, n, mn, i, j, k, st

        call succeed(stat, errmsg)

        m  = size(a, 1)
        n  = size(a, 2)
        mn = min(m, n)

        rc = real(max(m, n, 1), real64) * epsilon(one)
        if (present(rcond)) rc = max(rcond, zero)

        call linalg_qrp(a, f%f, f%tau, f%jpvt, st, errmsg)
        if (st /= linalg_ok) then
            if (present(stat)) stat = st
            return
        end if

        f%m  = m
        f%n  = n
        f%rc = rc

        ! Keep R, transposed, before the Z step overwrites it: the damped
        ! solve folds its damping rows into the whole of R, down its columns.
        allocate(f%rt(n, mn), source = zero)
        keep_r: do i = 1, mn
            f%rt(i:n, i) = f%f(i, i:n)
        end do keep_r

        ! Numerical rank: the leading run of diagonal entries that stand clear
        ! of the largest one.  Pivoting has already put them in order, so the
        ! run is a prefix and the first failure ends it.
        k = 0
        if (mn > 0) then
            big = abs(f%f(1,1))
            diagonal: do i = 1, mn
                if (abs(f%f(i,i)) <= rc * big) exit diagonal
                k = i
            end do diagonal
        end if
        f%k = k

        allocate(f%ztau(max(k, 1)), source = zero)
        allocate(f%tz, source = f%rt(:, 1:k))
        if (k == 0 .or. k == n) return

        ! Annihilate R12 from the right, row by row from the bottom up, so
        ! that [R11 R12] Z = [T 0].  The reflector for row i works on column i
        ! and the trailing columns only, and rows below i are already zero
        ! there, so it disturbs nothing that is finished.  It runs on the
        ! transpose, tz: row i of [R11 R12] is column i of tz, so each
        ! reflector's tail and each row it acts on are contiguous columns.
        rows: do i = k, 1, -1
            call house_row(f%tz(i,i), f%tz(k+1:n, i), f%ztau(i))
            above: do j = 1, i - 1
                call apply_right_row(f%tz(k+1:n, i), f%ztau(i), f%tz(i,j), f%tz(k+1:n, j))
            end do above
        end do rows
    end subroutine linalg_cod

    ! ------------------------------------------------------------------
    ! Solve for one right-hand side
    ! ------------------------------------------------------------------
    ! The type-bound %solve, which does nothing but hand the work to the
    ! non-polymorphic linalg_solve below.  That indirection is not taste:
    ! gfortran 16.1.0 miscompiles an array-section actual argument taken from
    ! an allocatable component of a CLASS dummy - it passes a descriptor whose
    ! trailing extent is zero, and the callee walks off the array.  gfortran
    ! 15.2, ifx and flang are all correct; a non-polymorphic dummy is correct
    ! everywhere, so the work is done there.
    pure module subroutine cod_solve(this, b, x, stat, errmsg, rnorm)
        class(linalg_cod_t),           intent(in)            :: this
        real(real64),                  intent(in)            :: b(:)
        real(real64),                  intent(out)           :: x(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(out), optional :: rnorm

        call linalg_solve(this, b, x, stat, errmsg, rnorm)
    end subroutine cod_solve

    pure module subroutine linalg_solve(f, b, x, stat, errmsg, rnorm)
        type(linalg_cod_t),            intent(in)            :: f
        real(real64),                  intent(in)            :: b(:)
        real(real64),                  intent(out)           :: x(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(out), optional :: rnorm

        real(real64), allocatable :: c(:), y(:)
        integer                   :: m, n, k, mn, i, j

        call succeed(stat, errmsg)
        x = zero
        if (present(rnorm)) rnorm = zero

        if (f%k < 0) then
            call fail(stat, errmsg, linalg_err_state, 'linalg: factorisation not built')
            return
        end if

        m = f%m
        n = f%n
        k = f%k
        if (size(b) /= m .or. size(x) /= n) then
            call fail(stat, errmsg, linalg_err_shape, 'linalg: right-hand side or solution has the wrong extent')
            return
        end if

        mn = min(m, n)
        allocate(c, source = b)
        allocate(y(n), source = zero)

        ! c := Q^T b
        qt: do j = 1, mn
            call apply_left_vec(f%f(j+1:m, j), f%tau(j), c(j:m))
        end do qt

        if (present(rnorm)) then
            if (m > k) rnorm = norm2(c(k+1:m))
        end if
        if (k == 0) return

        ! y(1:k) := T^-1 c(1:k) by back substitution; y(k+1:n) stays zero,
        ! which is what makes the answer the minimum-norm one.
        ! Row i of T is column i of tz, contiguous.
        back: do i = k, 1, -1
            y(i) = (c(i) - dot_simd(f%tz(i+1:k, i), y(i+1:k))) / f%tz(i,i)
        end do back

        ! y := Z y, in the order the reflectors were generated
        if (k < n) then
            z: do i = 1, k
                call apply_right_row(f%tz(k+1:n, i), f%ztau(i), y(i), y(k+1:n))
            end do z
        end if

        ! Undo the column permutation
        unpivot: do j = 1, n
            x(f%jpvt(j)) = y(j)
        end do unpivot
    end subroutine linalg_solve

    ! ------------------------------------------------------------------
    ! The damped solve (MINPACK's qrsolv)
    ! ------------------------------------------------------------------
    ! In pivoted coordinates y = P^T x the damped system is
    !     [ R      ] y = [ Q^T b ]       R padded with zero rows to n x n
    !     [ D P    ]     [ 0     ]       when A is wide (m < n)
    ! and D P is diagonal again, entry j being d(jpvt(j)).  Each of its rows
    ! is rotated into S, a copy of R, one Givens rotation per nonzero entry,
    ! carrying Q^T b along; S ends upper triangular and y comes out by back
    ! substitution.  The rotated-out parts of the right-hand side are the
    ! residual and are not needed.
    pure module subroutine cod_damped(this, b, d, x, stat, errmsg)
        class(linalg_cod_t),           intent(in)            :: this
        real(real64),                  intent(in)            :: b(:)
        real(real64),                  intent(in)            :: d(:)
        real(real64),                  intent(out)           :: x(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        call linalg_damped(this, b, d, x, stat, errmsg)
    end subroutine cod_damped

    pure module subroutine linalg_damped(f, b, d, x, stat, errmsg)
        type(linalg_cod_t),            intent(in)            :: f
        real(real64),                  intent(in)            :: b(:)
        real(real64),                  intent(in)            :: d(:)
        real(real64),                  intent(out)           :: x(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: st(:,:), c(:), y(:)
        integer                   :: m, n, mn, k, i, j

        call succeed(stat, errmsg)
        x = zero

        if (f%k < 0) then
            call fail(stat, errmsg, linalg_err_state, 'linalg: factorisation not built')
            return
        end if

        m = f%m
        n = f%n
        k = f%k
        if (size(b) /= m .or. size(x) /= n .or. size(d) /= n) then
            call fail(stat, errmsg, linalg_err_shape, &
                      'linalg: right-hand side, damping or solution has the wrong extent')
            return
        end if
        if (any(d < zero)) then
            call fail(stat, errmsg, linalg_err_shape, 'linalg: a damping entry is negative')
            return
        end if
        if (n == 0) return

        mn = min(m, n)

        ! c := (Q^T b)(1:n), zero-padded when A is wide
        allocate(c(max(m, n)), source = zero)
        c(1:m) = b
        qt: do j = 1, mn
            call apply_left_vec(f%f(j+1:m, j), f%tau(j), c(j:m))
        end do qt

        allocate(y(n), source = zero)

        route: if (k == mn .and. all(abs(d - d(1)) <= zero)) then
            ! Uniform damping on a factorisation of full rank.  In
            ! pivoted coordinates R = [T 0] Z^T, and Z is orthogonal, so with
            ! u = Z^T y the problem splits: u(k+1:n) is zero and u(1:k) is the
            ! damped solve against T, k x k.  A wide A folds into T, not into
            ! R padded to n x n - (k/n)**3 of the work.  T is the whole of R
            ! when k = n (no Z step), so a tall or square A loses nothing.
            st = f%tz(1:k, :)
            call fold_damping(st, spread(d(1), 1, k), c(1:k))
            call back_upper(st, c(1:k), y(1:k))
            if (k < n) then
                z: do i = 1, k
                    call apply_right_row(f%tz(k+1:n, i), f%ztau(i), y(i), y(k+1:n))
                end do z
            end if
        else route
            ! Per-column damping, or a rank-deficient A: the whole of R,
            ! padded to n x n when A is wide, so that R22 is kept.
            allocate(st(n, n), source = zero)
            st(:, 1:mn) = f%rt
            call fold_damping(st, d(f%jpvt), c(1:n))
            call back_upper(st, c(1:n), y)
        end if route

        x(f%jpvt) = y
    end subroutine linalg_damped

    ! ------------------------------------------------------------------
    ! The null space
    ! ------------------------------------------------------------------
    ! In pivoted coordinates A P Z = Q [T 0], so A P z = 0 for every z in
    ! the span of Z's columns k+1..n, and those columns are orthonormal.
    ! Z = H(k) ... H(1), H(i) acting on component i and the trailing
    ! k+1..n; column j of Z is Z e_j, built by applying the reflectors in
    ! the order %solve does.  Un-pivoting is a row permutation, which keeps
    ! the columns orthonormal.
    pure module subroutine cod_null(this, nb, stat, errmsg)
        class(linalg_cod_t),           intent(in)            :: this
        real(real64),     allocatable, intent(out)           :: nb(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        call linalg_null(this, nb, stat, errmsg)
    end subroutine cod_null

    pure module subroutine linalg_null(f, nb, stat, errmsg)
        type(linalg_cod_t),            intent(in)            :: f
        real(real64),     allocatable, intent(out)           :: nb(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: y(:)
        integer                   :: n, k, i, j

        call succeed(stat, errmsg)

        if (f%k < 0) then
            allocate(nb(0, 0))
            call fail(stat, errmsg, linalg_err_state, 'linalg: factorisation not built')
            return
        end if

        n = f%n
        k = f%k
        allocate(nb(n, n - k), source = zero)
        allocate(y(n))

        basis: do j = k + 1, n
            y    = zero
            y(j) = one
            z: do i = 1, k
                call apply_right_row(f%tz(k+1:n, i), f%ztau(i), y(i), y(k+1:n))
            end do z
            nb(f%jpvt, j - k) = y
        end do basis
    end subroutine linalg_null

    pure module function cod_rank(this) result(k)
        class(linalg_cod_t), intent(in) :: this
        integer                         :: k
        k = this%k
    end function cod_rank

    pure module function cod_nrows(this) result(m)
        class(linalg_cod_t), intent(in) :: this
        integer                         :: m
        m = this%m
    end function cod_nrows

    pure module function cod_ncols(this) result(n)
        class(linalg_cod_t), intent(in) :: this
        integer                         :: n
        n = this%n
    end function cod_ncols

    ! ------------------------------------------------------------------
    ! The damped solve's kernels.  Both work on s transposed: column l of
    ! st is row l of the upper triangular s, so a rotation, which combines
    ! a row of s with the damping row, runs down a contiguous column
    ! (MINPACK's qrsolv holds R transposed for the same reason).
    ! ------------------------------------------------------------------

    ! Rotate the damping rows dd(j) e_j^T, one per column of s, into s by
    ! Givens rotations, carrying the right-hand side c along (the damping
    ! rows' own right-hand side is zero).  st stays lower triangular; what
    ! is rotated out of c is residual and is dropped.
    pure subroutine fold_damping(st, dd, c)
        real(real64), contiguous, intent(inout) :: st(:,:)
        real(real64),             intent(in)    :: dd(:)
        real(real64),             intent(inout) :: c(:)

        real(real64), allocatable :: w(:)
        real(real64)              :: cw, rho, cs, sn, tc, sv, wv
        integer                   :: n, i, j, l

        n = size(st, 1)
        allocate(w(n))

        fold: do j = 1, n
            if (dd(j) <= zero) cycle fold
            w(j:n) = zero
            w(j)   = dd(j)
            cw     = zero
            rotate: do l = j, n
                if (abs(w(l)) <= zero) cycle rotate
                rho = hypot(st(l,l), w(l))
                cs  = st(l,l) / rho
                sn  = w(l)    / rho
                !$omp simd private(sv, wv)
                column: do i = l, n
                    sv      = st(i,l)
                    wv      = w(i)
                    st(i,l) = cs * sv + sn * wv
                    w(i)    = cs * wv - sn * sv
                end do column
                tc   = cs * c(l) + sn * cw
                cw   = cs * cw   - sn * c(l)
                c(l) = tc
            end do rotate
        end do fold
    end subroutine fold_damping

    ! y := s^-1 c for s upper triangular, held as its transpose st.  A zero
    ! on the diagonal (only possible with a zero damping entry) ends the
    ! solvable part and what lies beyond it is zero (MINPACK's nsing).
    pure subroutine back_upper(st, c, y)
        real(real64), contiguous, intent(in)  :: st(:,:)
        real(real64),             intent(in)  :: c(:)
        real(real64), contiguous, intent(out) :: y(:)

        integer :: n, nsing, i

        n = size(st, 1)
        y = zero

        nsing = n
        singular: do i = 1, n
            if (abs(st(i,i)) <= zero) then
                nsing = i - 1
                exit singular
            end if
        end do singular

        back: do i = nsing, 1, -1
            y(i) = (c(i) - dot_simd(st(i+1:nsing, i), y(i+1:nsing))) / st(i,i)
        end do back
    end subroutine back_upper

    ! ------------------------------------------------------------------
    ! Householder primitives.  A reflector is H = I - tau*u*u^T with u(1) = 1
    ! held implicitly, so only u(2:) is stored - in the space the zeros it
    ! creates have just vacated.  The sign convention below makes tau either
    ! exactly zero (H = I, nothing to do) or strictly positive, which is what
    ! the tau <= zero tests are reading.
    ! ------------------------------------------------------------------

    ! Generate the reflector that maps x to (beta, 0, ..., 0), overwriting x
    ! with beta followed by u(2:).
    pure subroutine house(x, tau)
        real(real64), intent(inout) :: x(:)
        real(real64), intent(out)   :: tau

        real(real64) :: alpha, xnorm, beta

        tau = zero
        if (size(x) < 2) return

        alpha = x(1)
        xnorm = norm2(x(2:))
        if (xnorm <= zero) return

        ! The sign choice is the one that avoids cancellation in alpha - beta.
        beta  = -sign(hypot(alpha, xnorm), alpha)
        tau   = (beta - alpha) / beta
        x(2:) = x(2:) / (alpha - beta)
        x(1)  = beta
    end subroutine house

    ! As house, but for a row whose pivot entry and tail are held apart: the
    ! reflector maps (alpha, z) to (beta, 0, ..., 0) and z is overwritten with
    ! u(2:).  This is the shape the R12 annihilation needs.
    pure subroutine house_row(alpha, z, tau)
        real(real64), intent(inout) :: alpha
        real(real64), intent(inout) :: z(:)
        real(real64), intent(out)   :: tau

        real(real64) :: znorm, beta

        tau = zero
        if (size(z) < 1) return

        znorm = norm2(z)
        if (znorm <= zero) return

        beta  = -sign(hypot(alpha, znorm), alpha)
        tau   = (beta - alpha) / beta
        z     = z / (alpha - beta)
        alpha = beta
    end subroutine house_row

    ! c := H c for a block of columns, H acting on the first 1+size(v) rows.
    pure subroutine apply_left(v, tau, c)
        real(real64), intent(in)    :: v(:)
        real(real64), intent(in)    :: tau
        real(real64), intent(inout) :: c(:,:)

        real(real64) :: w
        integer      :: l

        if (tau <= zero) return
        cols: do l = 1, size(c, 2)
            w        = c(1,l) + dot_simd(v, c(2:,l))
            c(1,l)   = c(1,l)  - tau * w
            c(2:,l)  = c(2:,l) - (tau * w) * v
        end do cols
    end subroutine apply_left

    ! c := H c for a single column.
    pure subroutine apply_left_vec(v, tau, c)
        real(real64), intent(in)    :: v(:)
        real(real64), intent(in)    :: tau
        real(real64), intent(inout) :: c(:)

        real(real64) :: w

        if (tau <= zero) return
        w      = c(1) + dot_simd(v, c(2:))
        c(1)   = c(1)  - tau * w
        c(2:)  = c(2:) - (tau * w) * v
    end subroutine apply_left_vec

    ! (head, tail) := (head, tail) H for a reflector held as u = [1; z],
    ! acting on one pivot component and the trailing components.  z and
    ! tail are contiguous at run time (columns of tz, or a local vector).
    pure subroutine apply_right_row(z, tau, head, tail)
        real(real64), intent(in)    :: z(:)
        real(real64), intent(in)    :: tau
        real(real64), intent(inout) :: head
        real(real64), intent(inout) :: tail(:)

        real(real64) :: w

        if (tau <= zero) return
        w    = head + dot_simd(z, tail)
        head = head - tau * w
        tail = tail - (tau * w) * z
    end subroutine apply_right_row

    ! ------------------------------------------------------------------
    ! Small helpers
    ! ------------------------------------------------------------------
    pure subroutine swap_cols(f, j, p)
        real(real64), intent(inout) :: f(:,:)
        integer,      intent(in)    :: j, p
        real(real64), allocatable   :: t(:)
        allocate(t, source = f(:,j))
        f(:,j) = f(:,p)
        f(:,p) = t
    end subroutine swap_cols

    pure subroutine swap_real(v, j, p)
        real(real64), intent(inout) :: v(:)
        integer,      intent(in)    :: j, p
        real(real64) :: t
        t    = v(j)
        v(j) = v(p)
        v(p) = t
    end subroutine swap_real

    pure subroutine swap_int(v, j, p)
        integer, intent(inout) :: v(:)
        integer, intent(in)    :: j, p
        integer :: t
        t    = v(j)
        v(j) = v(p)
        v(p) = t
    end subroutine swap_int

    ! x . y for two columns, vectorised.  Not dot_product: -fp-model precise
    ! keeps an intrinsic sum scalar, and the simd reduction that may reorder
    ! it needs a DO.  contiguous, so the loop loads straight: an assumed-shape
    ! section otherwise vectorises to gathers, slower than the scalar sum.
    ! Callers pass column sections, contiguous at run time - no copy.
    pure function dot_simd(x, y) result(w)
        real(real64), contiguous, intent(in) :: x(:), y(:)
        real(real64)                         :: w
        integer :: i
        w = zero
        !$omp simd reduction(+:w)
        dot: do i = 1, size(x)
            w = w + x(i) * y(i)
        end do dot
    end function dot_simd

    pure subroutine succeed(stat, errmsg)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        if (present(stat))   stat = linalg_ok
        if (present(errmsg)) errmsg = ''
    end subroutine succeed

    pure subroutine fail(stat, errmsg, code, text)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        integer,                       intent(in)            :: code
        character(len=*),              intent(in)            :: text
        if (present(stat))   stat = code
        if (present(errmsg)) errmsg = text
    end subroutine fail

    ! ------------------------------------------------------------------
    ! Finite-entry inquiry, shared by the sibling submodules
    ! ------------------------------------------------------------------
    pure module function all_finite_r(a) result(ok)
        real(real64), intent(in) :: a(:,:)
        logical                  :: ok

        ok = all(ieee_is_finite(a))
    end function all_finite_r

    pure module function all_finite_c(a) result(ok)
        complex(real64), intent(in) :: a(:,:)
        logical                     :: ok

        ok = all(ieee_is_finite(real(a, real64))) .and. all(ieee_is_finite(aimag(a)))
    end function all_finite_c

    ! ------------------------------------------------------------------
    ! Scaling by powers of 2, shared by linalg_eig and linalg_expm
    ! ------------------------------------------------------------------
    ! c 2**k, exact short of overflow and underflow.
    elemental module function times2_r(c, k) result(s)
        real(real64), intent(in) :: c
        integer,      intent(in) :: k
        real(real64)             :: s

        s = scale(c, k)
    end function times2_r

    elemental module function times2_c(c, k) result(s)
        complex(real64), intent(in) :: c
        integer,         intent(in) :: k
        complex(real64)             :: s

        s = cmplx(scale(real(c, real64), k), scale(aimag(c), k), real64)
    end function times2_c

    ! Where a is not zero, the diagonal left out.
    pure module function off_diagonal(a) result(off)
        complex(real64), intent(in) :: a(:,:)
        logical, allocatable        :: off(:,:)
        integer                     :: i

        off = a /= zero
        do i = 1, size(a, 1)
            off(i,i) = .false.
        end do
    end function off_diagonal

    ! Balancing: the exponents e for which D^-1 A D, D = diag(2**e), has
    ! the largest of the entries that count in each row within a factor
    ! of 4 of that of its column (its entry i,j is a(i,j) 2**(e(j) -
    ! e(i))).  among marks the entries that count: all that are not zero
    ! and off the diagonal for linalg_eig, fewer for linalg_expm; never
    ! one on the diagonal, which is the same whatever D is.
    !
    ! Only the binary exponents of the entries are looked at and all the
    ! arithmetic is in integers, so nothing can overflow.  Row and column
    ! i are brought level in turn, each time undoing a little of what was
    ! done for the others, until a whole pass moves nothing.
    !
    ! A row or a column with nothing that counts is left as it is, since
    ! no scaling brings nothing level with something.
    pure module function balance(a, among) result(e)
        complex(real64), intent(in) :: a(:,:)
        logical,         intent(in) :: among(:,:)
        integer, allocatable        :: e(:)

        integer, parameter   :: max_passes = 100
        integer, allocatable :: p(:,:)
        integer              :: n, i, pass, step
        logical              :: moved

        n = size(a, 1)
        allocate(e(n), source = 0)
        p = exponent(max(abs(real(a, real64)), abs(aimag(a))))
        passes: do pass = 1, max_passes
            moved = .false.
            level: do i = 1, n
                if (.not. any(among(i,:))) cycle level
                if (.not. any(among(:,i))) cycle level
                step = (maxval(p(i,:) + e, mask = among(i,:)) - maxval(p(:,i) - e, mask = among(:,i)) - 2 * e(i)) / 2
                if (step == 0) cycle level
                e(i) = e(i) + step
                moved = .true.
            end do level
            if (.not. moved) exit passes
        end do passes
    end function balance

end submodule linalg_sm
