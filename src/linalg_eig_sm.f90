! The eigenvalue procedures of the linalg module - see linalg.f90.
!
! linalg_eigh, symmetric and Hermitian: cyclic two-sided Jacobi.  Each
! plane rotation brings one off-diagonal pair to zero; the sweeps go on
! until none is left to notice.  The eigenvectors are the accumulated
! rotations, so they are orthonormal to rounding however close the
! eigenvalues lie.  The real and the complex procedure share their
! statements, linalg_eigh_body.inc, in the manner of the SVD.
!
! linalg_eig, any square matrix: Householder reflections to upper
! Hessenberg form, then the QR iteration with an explicit single shift
! (Wilkinson's, the eigenvalue of the trailing 2 x 2 nearer its corner) to
! upper triangular Schur form T, A = Z T Z^H.  The eigenvalues are T's
! diagonal; the eigenvectors of T come by back-substitution and are
! carried back by Z.  All of it in complex arithmetic, a real matrix
! included: one code, no 2 x 2 blocks, at twice the arithmetic.  The
! conjugate symmetry a real matrix is owed is put back afterwards.
!
! Before any of that the matrix is prepared as LAPACK prepares it, since
! the QR iteration is accurate only to rounding in the largest entry:
!   - reordered, so that the rows and then the columns with nothing off
!     the diagonal stand last and first.  Their eigenvalues are then
!     diagonal entries, and a triangular matrix, in whatever order its
!     rows and columns were given, comes back with its diagonal exactly;
!   - balanced, D^-1 A D with D a diagonal of powers of 2, until the
!     largest entry off the diagonal of each row is level with that of
!     its column.  The scaling is exact and the eigenvalues are those of
!     the matrix as given.
! An eigenvector carried back through D can lose what the balanced matrix
! gave it, a component at rounding level there being scaled up; such a
! vector is found afresh from the matrix as given (mend).
!
submodule (linalg) linalg_eig_sm

    implicit none

    real(real64), parameter :: zero = 0.0_real64
    real(real64), parameter :: one  = 1.0_real64

    integer, parameter :: max_sweeps = 60    ! Jacobi sweeps
    integer, parameter :: max_steps  = 60    ! QR steps for one eigenvalue

    interface cj
        procedure cj_real, cj_complex
    end interface cj

contains

    pure module subroutine eigh_real(a, w, v, stat, errmsg)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: w(:)
        real(real64),     allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: h(:,:), vv(:,:), col(:)
        real(real64)              :: gamma, ph

        include 'linalg_eigh_body.inc'
    end subroutine eigh_real

    pure module subroutine eigh_complex(a, w, v, stat, errmsg)
        complex(real64),               intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: w(:)
        complex(real64),  allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        complex(real64), allocatable :: h(:,:), vv(:,:), col(:)
        complex(real64)              :: gamma, ph

        include 'linalg_eigh_body.inc'
    end subroutine eigh_complex

    pure module subroutine eig_real(a, w, v, stat, errmsg)
        real(real64),                  intent(in)            :: a(:,:)
        complex(real64),  allocatable, intent(out)           :: w(:)
        complex(real64),  allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: wr(:), vr(:,:)
        integer                   :: code

        logical                   :: ok

        call acceptable(cmplx(a, zero, real64), w, stat, errmsg, ok)
        if (.not. ok) return
        if (all(a == transpose(a))) then
            if (present(v)) then
                call eigh_real(a, wr, vr, code)
                v = cmplx(vr, zero, real64)
            else
                call eigh_real(a, wr, stat = code)
            end if
            w = cmplx(wr, zero, real64)
        else
            call general(cmplx(a, zero, real64), .true., w, v, code)
        end if
        call outcome(stat, errmsg, code)
    end subroutine eig_real

    pure module subroutine eig_complex(a, w, v, stat, errmsg)
        complex(real64),               intent(in)            :: a(:,:)
        complex(real64),  allocatable, intent(out)           :: w(:)
        complex(real64),  allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: wr(:)
        integer                   :: code
        logical                   :: ok

        call acceptable(a, w, stat, errmsg, ok)
        if (.not. ok) return
        if (all(a == transpose(conjg(a)))) then
            call eigh_complex(a, wr, v, code)
            w = cmplx(wr, zero, real64)
        else
            call general(a, .false., w, v, code)
        end if
        call outcome(stat, errmsg, code)
    end subroutine eig_complex

    ! ------------------------------------------------------------------
    ! Private helpers
    ! ------------------------------------------------------------------

    ! Square and finite, or the error reported and w set for it.
    pure subroutine acceptable(a, w, stat, errmsg, ok)
        complex(real64),               intent(in)            :: a(:,:)
        complex(real64),  allocatable, intent(out)           :: w(:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        logical,                       intent(out)           :: ok

        ok = .false.
        if (size(a, 1) /= size(a, 2)) then
            allocate(w(0))
            call report(stat, errmsg, linalg_err_shape, 'linalg_eig: the matrix is not square')
            return
        end if
        allocate(w(size(a, 1)))
        w = zero
        if (size(a) == 0) then
            ok = .true.
        else if (.not. all_finite(a)) then
            call report(stat, errmsg, linalg_err_value, 'linalg_eig: an entry is not finite')
        else
            ok = .true.
        end if
    end subroutine acceptable

    pure subroutine outcome(stat, errmsg, code)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        integer,                       intent(in)            :: code
        if (code == linalg_ok) then
            call report(stat, errmsg, linalg_ok, '')
        else
            call report(stat, errmsg, code, 'linalg_eig: no convergence')
        end if
    end subroutine outcome

    ! The eigenvalues, in order, and the eigenvectors of a square matrix
    ! with finite entries. from_real: a is a real matrix, and its
    ! eigenvalues are made real or conjugate pairs exactly.
    pure subroutine general(a, from_real, w, v, code)
        complex(real64),              intent(in)            :: a(:,:)
        logical,                      intent(in)            :: from_real
        complex(real64), allocatable, intent(out)           :: w(:)
        complex(real64), allocatable, intent(out), optional :: v(:,:)
        integer,                      intent(out)           :: code

        complex(real64), allocatable :: g(:,:), h(:,:), z(:,:), x(:,:), ev(:)
        integer,         allocatable :: ord(:), perm(:), e(:), p(:,:), up(:,:)
        real(real64)                 :: hnorm
        integer                      :: n, j, k, pick, was, top, shift

        n = size(a, 1)
        allocate(ev(n))
        ev = zero
        if (any(a /= zero)) then
            ! g: a reordered; h: g balanced, its largest entry in [1/2, 1).
            ! was and top are the binary exponents of the largest entry
            ! before and after, so every change of scale is exact.
            perm = reordering(a)
            g    = a(perm,perm)
            e    = balance(g, off_diagonal(g))
            p    = exponent(max(abs(real(g, real64)), abs(aimag(g))))
            up   = spread(e, 1, n) - spread(e, 2, n)
            was  = maxval(p, mask = g /= zero)
            top  = maxval(p + up, mask = g /= zero)
            h    = times2(g, up - top)
            hnorm = sqrt(sum(real(h * conjg(h), real64)))
            call schur_vectors(h, hnorm, present(v), ev, z, x, code)
            if (from_real) call conjugate_pairs(ev, x, h, z, hnorm)
            vectors: if (present(v)) then
                ! Back through D, the largest exponent brought to zero
                ! first so that nothing overflows, and through the order
                if (any(e /= 0)) then
                    do k = 1, n
                        shift = maxval(e + exponent(max(abs(real(x(:,k), real64)), abs(aimag(x(:,k))))), &
                                       mask = x(:,k) /= zero)
                        x(:,k) = turned(times2(x(:,k), e - shift))
                    end do
                    call mend(times2(g, -was), from_real, times2(ev, top - was), x)
                end if
                if (any(perm /= [(j, j = 1, n)])) then
                    x(perm,:) = x
                    do k = 1, n
                        x(:,k) = turned(x(:,k))
                    end do
                end if
            end if vectors
            ev = times2(ev, top)
        else
            code = linalg_ok
            allocate(x(merge(n, 0, present(v)), n))
            x = zero
            do j = 1, size(x, 1)
                x(j,j) = one
            end do
        end if

        ! Descending real part, then descending imaginary part
        allocate(ord(n))
        do j = 1, n
            pick = j
            place: do k = j, 2, -1
                if (.not. before(ev(j), ev(ord(k-1)))) exit place
                ord(k) = ord(k-1)
                pick = k - 1
            end do place
            ord(pick) = j
        end do
        w = ev(ord)
        if (present(v)) v = x(:,ord)
    end subroutine general

    ! The order that brings out what is already triangular in a: a(perm,
    ! perm) is [T1 X Y; 0 B Z; 0 0 T2], T1 and T2 upper triangular.  A row
    ! with nothing off the diagonal among those still in play goes last
    ! (T2, built upwards); then a column with nothing off the diagonal
    ! goes first (T1).  The search for a row is from the bottom and for a
    ! column from the top, so a matrix that is upper triangular as given
    ! keeps its order.
    pure function reordering(a) result(perm)
        complex(real64), intent(in) :: a(:,:)
        integer, allocatable        :: perm(:)

        logical, allocatable :: off(:,:)
        integer              :: n, i, lo, hi, found, keep

        n = size(a, 1)
        perm = [(i, i = 1, n)]
        off = off_diagonal(a)
        lo = 1
        hi = n
        rows: do while (hi >= lo)
            found = findloc([(any(off(perm(i),perm(lo:hi))), i = lo, hi)], .false., dim = 1, back = .true.)
            if (found == 0) exit rows
            i = lo + found - 1
            keep = perm(i)
            perm(i) = perm(hi)
            perm(hi) = keep
            hi = hi - 1
        end do rows
        cols: do while (hi >= lo)
            found = findloc([(any(off(perm(lo:hi),perm(i))), i = lo, hi)], .false., dim = 1)
            if (found == 0) exit cols
            i = lo + found - 1
            keep = perm(i)
            perm(i) = perm(lo)
            perm(lo) = keep
            lo = lo + 1
        end do cols
    end function reordering

    ! The vectors that balancing spoilt, found afresh.  a is the matrix
    ! before balancing, w its eigenvalues and x the vectors carried back.
    ! Each is held to what the QR iteration gives without balancing,
    ! A x - w x at the rounding level of A; one that fails comes instead
    ! from the Schur form of a itself (made once, and only if wanted), by
    ! the inverse iteration of again.  The eigenvalue is not touched: it
    ! is the better one.  from_real: the vector of a real eigenvalue is
    ! made real, and that of a complex one given to its conjugate too.
    !
    ! Should the iteration on a not converge, the vectors stay as they
    ! are.
    pure subroutine mend(a, from_real, w, x)
        complex(real64), intent(in)    :: a(:,:)
        logical,         intent(in)    :: from_real
        complex(real64), intent(in)    :: w(:)
        complex(real64), intent(inout) :: x(:,:)

        complex(real64), allocatable :: t(:,:), z(:,:), unused(:,:), wt(:)
        real(real64)                 :: re(size(w)), anorm, tol
        integer                      :: n, j, k, code

        n = size(w)
        anorm = sqrt(sum(real(a * conjg(a), real64)))
        tol = real(100 * n, real64) * epsilon(one) * anorm
        each: do k = 1, n
            if (maxval(abs(matmul(a, x(:,k)) - w(k) * x(:,k))) <= tol) cycle each
            if (.not. allocated(t)) then
                t = a
                allocate(wt(n))
                call schur_vectors(t, anorm, .true., wt, z, unused, code)
                if (code /= linalg_ok) exit each
            end if
            call again(k, w, x, t, z, anorm)
            if (.not. from_real) cycle each
            if (aimag(w(k)) == zero) then
                re = real(x(:,k), real64)
                x(:,k) = re / norm2(re)
            else
                do j = 1, n
                    if (w(j) == conjg(w(k))) x(:,j) = conjg(x(:,k))
                end do
            end if
        end do each
    end subroutine mend

    pure function before(a, b) result(first)
        complex(real64), intent(in) :: a, b
        logical                     :: first
        if (real(a) /= real(b)) then
            first = real(a) > real(b)
        else
            first = aimag(a) > aimag(b)
        end if
    end function before

    ! h to Hessenberg and then to Schur form, Z^H (h as given) Z = (h as
    ! left), upper triangular; w its eigenvalues as they come, x (when
    ! wanted, and z with it) the eigenvectors, unit length, the largest
    ! component real and positive. hnorm is the Frobenius norm of h.
    pure subroutine schur_vectors(h, hnorm, need_v, w, z, x, code)
        complex(real64),              intent(inout) :: h(:,:)
        real(real64),                 intent(in)    :: hnorm
        logical,                      intent(in)    :: need_v
        complex(real64),              intent(out)   :: w(:)
        complex(real64), allocatable, intent(out)   :: z(:,:)
        complex(real64), allocatable, intent(out)   :: x(:,:)
        integer,                      intent(out)   :: code

        complex(real64), allocatable :: u(:), y(:), sn(:)
        real(real64),    allocatable :: cs(:)
        complex(real64)              :: alpha, mu, f, g, d, t1, bc, delta, root
        real(real64)                 :: xn, tst, smin, r, floor
        integer                      :: n, i, j, k, l, ihi, steps

        n = size(h, 1)
        code = linalg_ok
        allocate(z(merge(n, 0, need_v), n))
        z = zero
        do j = 1, size(z, 1)
            z(j,j) = one
        end do

        ! Hessenberg form: a reflection for each column clears it below
        ! the subdiagonal, applied from both sides
        do k = 1, n - 2
            u = h(k+1:n,k)
            if (all(u(2:) == zero)) cycle
            xn = length(u)
            alpha = -xn
            if (u(1) /= zero) alpha = -xn * (u(1) / abs(u(1)))
            u(1) = u(1) - alpha
            u = u / length(u)
            h(k+1:n,k:n) = h(k+1:n,k:n) - 2 * spread(u, 2, n - k + 1) &
                                            * spread(matmul(conjg(u), h(k+1:n,k:n)), 1, n - k)
            h(:,k+1:n) = h(:,k+1:n) - 2 * spread(matmul(h(:,k+1:n), u), 2, n - k) * spread(conjg(u), 1, n)
            if (need_v) z(:,k+1:n) = z(:,k+1:n) - 2 * spread(matmul(z(:,k+1:n), u), 2, n - k) * spread(conjg(u), 1, n)
            h(k+1,k)   = alpha
            h(k+2:n,k) = zero
        end do

        ! The QR iteration on the active block l..ihi, which shrinks from
        ! the bottom as each subdiagonal entry falls to nothing: small
        ! beside its diagonal neighbours, or below floor, where products
        ! of two entries underflow and a block could not settle
        floor = hnorm * sqrt(tiny(one)) / epsilon(one)
        allocate(cs(n), sn(n))
        ihi = n
        steps = 0
        qr: do while (ihi > 1)
            l = ihi
            split: do while (l > 1)
                tst = abs(h(l-1,l-1)) + abs(h(l,l))
                if (tst == zero) tst = hnorm
                if (abs(h(l,l-1)) <= max(epsilon(one) * tst, floor)) then
                    h(l,l-1) = zero
                    exit split
                end if
                l = l - 1
            end do split
            if (l == ihi) then
                ihi = ihi - 1
                steps = 0
                cycle qr
            end if
            steps = steps + 1
            if (steps > max_steps) then
                code = linalg_err_converge
                exit qr
            end if

            ! The shift: of the eigenvalues of the trailing 2 x 2, the one
            ! nearer the corner entry; every tenth step one off the usual
            ! track, for the matrix the usual one leaves unmoved
            if (mod(steps, 10) == 0) then
                mu = h(ihi,ihi) + 0.75_real64 * abs(h(ihi,ihi-1))
            else
                mu    = h(ihi,ihi)
                bc    = h(ihi-1,ihi) * h(ihi,ihi-1)
                delta = (h(ihi-1,ihi-1) - mu) / 2
                root  = sqrt(delta * delta + bc)
                if (real(conjg(delta) * root) < zero) root = -root
                if (delta + root /= zero) mu = mu - bc / (delta + root)
            end if

            ! H - mu = Q R by plane rotations from the left, then R Q + mu
            do k = l, ihi
                h(k,k) = h(k,k) - mu
            end do
            do k = l, ihi - 1
                f = h(k,k)
                g = h(k+1,k)
                r = hypot(abs(f), abs(g))
                if (g == zero .or. r == zero) then
                    cs(k) = one
                    sn(k) = zero
                else if (f == zero) then
                    cs(k) = zero
                    sn(k) = conjg(g) / abs(g)
                else
                    cs(k) = abs(f) / r
                    sn(k) = (f / abs(f)) * conjg(g) / r
                end if
                do j = k, n
                    t1       = cs(k) * h(k,j) + sn(k) * h(k+1,j)
                    h(k+1,j) = cs(k) * h(k+1,j) - conjg(sn(k)) * h(k,j)
                    h(k,j)   = t1
                end do
                h(k+1,k) = zero
            end do
            do k = l, ihi - 1
                do i = 1, k + 1
                    t1       = cs(k) * h(i,k) + conjg(sn(k)) * h(i,k+1)
                    h(i,k+1) = cs(k) * h(i,k+1) - sn(k) * h(i,k)
                    h(i,k)   = t1
                end do
                do i = 1, size(z, 1)
                    t1       = cs(k) * z(i,k) + conjg(sn(k)) * z(i,k+1)
                    z(i,k+1) = cs(k) * z(i,k+1) - sn(k) * z(i,k)
                    z(i,k)   = t1
                end do
            end do
            do k = l, ihi
                h(k,k) = h(k,k) + mu
            end do
        end do qr

        do k = 1, n
            w(k) = h(k,k)
        end do

        ! The eigenvector of the triangle for its k-th diagonal entry, by
        ! back-substitution up from a 1 in place k; then Z carries it back.
        ! A divisor that vanishes (a repeated eigenvalue) is held at the
        ! rounding level of the matrix, and the vector is scaled down as
        ! it grows, so a defective matrix gives parallel vectors and no
        ! overflow.
        allocate(x(merge(n, 0, need_v), n))
        if (.not. need_v) return
        smin = max(epsilon(one) * hnorm, tiny(one))
        allocate(y(n))
        do k = 1, n
            y = zero
            y(k) = one
            do i = k - 1, 1, -1
                d = h(i,i) - h(k,k)
                if (abs(d) < smin) d = smin
                y(i) = -sum(h(i,i+1:k) * y(i+1:k)) / d
                if (abs(y(i)) > 1.0e100_real64) y(i:k) = y(i:k) / abs(y(i))
            end do
            x(:,k) = turned(matmul(z(:,1:k), y(1:k)))
        end do
    end subroutine schur_vectors

    ! y at unit length, its largest component real and positive.
    pure function turned(y) result(x)
        complex(real64), intent(in)  :: y(:)
        complex(real64), allocatable :: x(:)
        integer                      :: pick

        x = y / length(y)
        pick = leading(abs(x))
        x = x * (conjg(x(pick)) / abs(x(pick)))
    end function turned

    ! The eigenvalues of a real matrix are real or come in conjugate
    ! pairs; rounding in complex arithmetic honours neither exactly. An
    ! imaginary part at the rounding level of the matrix is dropped, and
    ! the vector made real. Each other eigenvalue is paired with the one
    ! nearest its conjugate: the two are moved to their mean and its
    ! conjugate, and the second vector is made the conjugate of the first.
    ! One with no partner nearer than the real axis is made real.
    !
    ! A well-determined eigenvalue is moved by rounding alone. Those of a
    ! defective matrix are determined only to a root of rounding and can
    ! be moved by as much; the vector is then found afresh for the moved
    ! value, by one step of inverse iteration on the triangle t (z its
    ! Schur vectors), which leaves A v - w v at rounding level again.
    pure subroutine conjugate_pairs(w, x, t, z, tnorm)
        complex(real64), intent(inout) :: w(:)
        complex(real64), intent(inout) :: x(:,:)
        complex(real64), intent(in)    :: t(:,:), z(:,:)
        real(real64),    intent(in)    :: tnorm

        logical, allocatable :: paired(:)
        complex(real64)      :: was
        real(real64)         :: dist, tol
        integer              :: j, k, best

        tol = real(100 * size(w), real64) * epsilon(one) * tnorm
        do k = 1, size(w)
            if (abs(aimag(w(k))) <= tol) call make_real(k, w, x, t, z, tnorm, tol)
        end do
        allocate(paired(size(w)), source = .false.)
        do k = 1, size(w)
            if (paired(k) .or. aimag(w(k)) == zero) cycle
            best = 0
            dist = abs(aimag(w(k)))
            do j = 1, size(w)
                if (j == k) cycle
                if (paired(j)) cycle
                if (aimag(w(j)) * aimag(w(k)) >= zero) cycle
                if (abs(w(j) - conjg(w(k))) < dist) then
                    best = j
                    dist = abs(w(j) - conjg(w(k)))
                end if
            end do
            if (best == 0) then
                call make_real(k, w, x, t, z, tnorm, tol)
            else
                was     = w(k)
                w(k)    = (w(k) + conjg(w(best))) / 2
                w(best) = conjg(w(k))
                if (size(x, 1) > 0) then
                    if (abs(w(k) - was) > tol) call again(k, w, x, t, z, tnorm)
                    x(:,best) = conjg(x(:,k))
                end if
                paired(k)    = .true.
                paired(best) = .true.
            end if
        end do
    end subroutine conjugate_pairs

    ! Eigenvalue k made real, and its vector; the vector found afresh if
    ! that moved the value by more than tol.
    pure subroutine make_real(k, w, x, t, z, tnorm, tol)
        integer,         intent(in)    :: k
        complex(real64), intent(inout) :: w(:)
        complex(real64), intent(inout) :: x(:,:)
        complex(real64), intent(in)    :: t(:,:), z(:,:)
        real(real64),    intent(in)    :: tnorm, tol

        real(real64), allocatable :: re(:)
        logical                   :: moved

        moved = abs(aimag(w(k))) > tol
        w(k) = real(w(k), real64)
        if (size(x, 1) == 0) return
        if (moved) call again(k, w, x, t, z, tnorm)
        re = real(x(:,k), real64)
        x(:,k) = re / norm2(re)
    end subroutine make_real

    ! The vector for the value w(k) as it now stands: (T - w) y = b up the
    ! triangle, a vanishing divisor held at the rounding level and the
    ! whole scaled down as it grows. b is all ones and not the old vector:
    ! at a defective eigenvalue the eigenvector is orthogonal to the
    ! direction that the solve amplifies.
    pure subroutine again(k, w, x, t, z, tnorm)
        integer,         intent(in)    :: k
        complex(real64), intent(in)    :: w(:)
        complex(real64), intent(inout) :: x(:,:)
        complex(real64), intent(in)    :: t(:,:), z(:,:)
        real(real64),    intent(in)    :: tnorm

        complex(real64), allocatable :: b(:), y(:)
        complex(real64)              :: d
        real(real64)                 :: smin, scale
        integer                      :: i, n

        n = size(w)
        smin = max(epsilon(one) * tnorm, tiny(one))
        allocate(b(n), y(n))
        b = one
        y = zero
        do i = n, 1, -1
            d = t(i,i) - w(k)
            if (abs(d) < smin) d = smin
            y(i) = (b(i) - sum(t(i,i+1:n) * y(i+1:n))) / d
            scale = abs(y(i))
            if (scale > 1.0e100_real64) then
                y(i:n)   = y(i:n) / scale
                b(1:i-1) = b(1:i-1) / scale
            end if
        end do
        x(:,k) = turned(matmul(z, y))
    end subroutine again

    ! The length of a vector that is not all zero, with no overflow or
    ! underflow in the squares.
    pure function length(y) result(r)
        complex(real64), intent(in) :: y(:)
        real(real64)                :: r
        real(real64)                :: top

        top = maxval(abs(y))
        r = top * sqrt(sum(real((y / top) * conjg(y / top), real64)))
    end function length
    ! The first of the largest: the first place whose size is the largest
    ! to within rounding, so that equal components do not make the choice
    ! (and with it the sign of an eigenvector) depend on the last bit.
    ! When every size is a NaN no place qualifies; the first is given, so
    ! that the caller has an element to read.
    pure function leading(size_of) result(pick)
        real(real64), intent(in) :: size_of(:)
        integer                  :: pick
        pick = max(1, findloc(size_of >= maxval(size_of) * (one - sqrt(epsilon(one))), .true., dim = 1))
    end function leading

    elemental function cj_real(x) result(y)
        real(real64), intent(in) :: x
        real(real64)             :: y
        y = x
    end function cj_real

    elemental function cj_complex(x) result(y)
        complex(real64), intent(in) :: x
        complex(real64)             :: y
        y = conjg(x)
    end function cj_complex

    pure subroutine report(stat, errmsg, code, text)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        integer,                       intent(in)            :: code
        character(len=*),              intent(in)            :: text
        if (present(stat))   stat   = code
        if (present(errmsg)) errmsg = text
    end subroutine report

end submodule linalg_eig_sm
