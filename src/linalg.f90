! linalg - dense minimum-norm least squares.
!
! Solves  min ||x||  over  { x : ||A x - b|| is minimal }  for a real matrix A
! of any shape and any rank, by a column-pivoted Householder QR completed to a
! complete orthogonal decomposition (COD):
!
!     A P = Q [ R11 R12 ]        R11 k x k upper triangular, nonsingular
!             [  0   0  ]
!
!     [ R11 R12 ] Z = [ T 0 ]    Z orthogonal, T k x k upper triangular
!
! so that   x = P Z [ T^-1 (Q^T b)_1 ; 0 ]   is the minimum-norm least-squares
! solution and k is the numerical rank, revealed by the factorisation rather
! than assumed.  The rank is where this earns its keep: at a dead centre (a
! mechanism straight, a chain fully extended) the Jacobian drops rank, and a
! method that has to be told the rank in advance has nothing to say there.
!
! Provenance: this is the algorithm of LAPACK's xGELSY, written here in modern
! Fortran from the standard formulation - the dlarfg sign convention, the
! dlaqp2 norm-downdating criterion, the dtzrzf row-wise annihilation.  No
! LAPACK or BLAS is linked, vendored or translated; there is none in the tree.
! Two deliberate departures from the reference, both worth knowing:
!   - the rank test is a plain ratio on R's diagonal, not dgelsy's incremental
!     condition estimator (dlaic1).  Simpler, and slightly weaker: with column
!     pivoting the diagonal rarely understates the conditioning, but it can.
!     A caller that knows its own noise floor should pass rcond rather than
!     lean on the default.
!   - house() has no overflow rescaling loop, where dlarfg does.  Fine for
!     model-sized numbers, not a general-purpose claim.
! Unblocked throughout: the blocking in LAPACK earns its keep at n in the
! thousands, and costs only clarity at the sizes a sketch produces.
!
! Faces:
!     linalg_lsq   one-shot solve, for a matrix used once
!     linalg_cod   factorise once into a linalg_cod_t, then %solve for each
!                  right-hand side - what a damped iteration wants
!     linalg_qrp   the pivoted QR alone, exposed as the primitive
!     linalg_solve the solve step against an existing factorisation, which
!                  linalg_cod_t's %solve calls
!     linalg_damped the damped (Levenberg) solve against the same
!                  factorisation, for any number of damping diagonals -
!                  linalg_cod_t's %damped.  The damping rows are folded into
!                  R by Givens rotations (MINPACK's qrsolv), so a new damping
!                  costs about n**3/3, not a fresh factorisation.
!     linalg_null  an orthonormal basis of A's (numerical) null space, read
!                  off the same factorisation - linalg_cod_t's %null_space.
!                  Z's last n-k columns, un-permuted: N = P Z(:, k+1:n).
!
!     linalg_svd   the thin singular value decomposition A = U diag(s) V^H
!                  of a real or a complex matrix of any shape, by one-sided
!                  Jacobi rotations (Hestenes).  Not from the factorisation
!                  above: it stands alone, in linalg_svd_sm.f90.  Slower
!                  than the COD by a constant, and the surer judge of
!                  rank and conditioning.
!     linalg_svd_rank, linalg_svd_cond   the numerical rank and the 2-norm
!                  condition number, read off the singular values
!     linalg_pinv  the pseudo-inverse V diag(1/s) U^H at the numerical rank
!
!     linalg_eigh  eigenvalues and orthonormal eigenvectors of a real
!                  symmetric or a complex Hermitian matrix, by two-sided
!                  Jacobi rotations (linalg_eig_sm.f90)
!     linalg_eig   eigenvalues and eigenvectors of any square matrix, real
!                  or complex: reordered and balanced, then Hessenberg
!                  form and shifted QR in complex arithmetic.  A matrix
!                  that is exactly symmetric or Hermitian is passed to
!                  linalg_eigh.
!     linalg_expm  the matrix exponential, by scaling and squaring with a
!                  Pade approximant, the matrix balanced first when it
!                  has to be halved (linalg_expm_sm.f90)
!
! Errors are reported through the optional stat/errmsg pair; nothing in here
! stops the program.
!
module linalg

    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private

    public :: linalg_lsq, linalg_qrp, linalg_cod, linalg_solve, linalg_damped, linalg_null
    public :: linalg_svd, linalg_svd_rank, linalg_svd_cond, linalg_pinv
    public :: linalg_eigh, linalg_eig, linalg_expm
    public :: linalg_cod_t
    public :: linalg_ok, linalg_err_shape, linalg_err_state
    public :: linalg_err_converge, linalg_err_value, linalg_err_range

    integer, parameter :: linalg_ok           = 0   ! no error
    integer, parameter :: linalg_err_shape    = 1   ! argument extents disagree
    integer, parameter :: linalg_err_state    = 2   ! factorisation not built
    integer, parameter :: linalg_err_converge = 3   ! iteration limit reached
    integer, parameter :: linalg_err_value    = 4   ! an entry is not finite
    integer, parameter :: linalg_err_range    = 5   ! the result overflows

    ! A complete orthogonal decomposition of one matrix, reusable for any
    ! number of right-hand sides.  Q's Householder vectors are held packed
    ! in f, in the LAPACK manner, below the diagonal of the leading min(m,n)
    ! columns.  R - the whole of it, the negligible R22 included - is kept
    ! transposed in rt for the damped solve.  The Z step, [R11 R12] Z =
    ! [T 0], works on a transposed copy, tz: T^T in its leading k x k lower
    ! triangle, the tail of Z's reflector i in column i below it.  Holding
    ! both transposed puts every row operation down a contiguous column.
    type :: linalg_cod_t
        private
        integer                   :: m  = 0      ! rows of A
        integer                   :: n  = 0      ! columns of A
        integer                   :: k  = -1     ! numerical rank, -1 = unbuilt
        real(real64)              :: rc = 0      ! rcond used to decide k
        real(real64), allocatable :: f(:,:)      ! packed factors, m x n
        real(real64), allocatable :: tau(:)      ! Q reflector scalars
        real(real64), allocatable :: ztau(:)     ! Z reflector scalars
        real(real64), allocatable :: rt(:,:)     ! R^T of A P = Q R, n x min(m,n)
        real(real64), allocatable :: tz(:,:)     ! T^T over Z's tails, n x k
        integer,      allocatable :: jpvt(:)     ! column permutation P
    contains
        procedure, public :: solve  => cod_solve
        procedure, public :: damped => cod_damped
        procedure, public :: null_space => cod_null
        procedure, public :: rank   => cod_rank
        procedure, public :: nrows  => cod_nrows
        procedure, public :: ncols  => cod_ncols
    end type linalg_cod_t

    interface

        ! Minimum-norm least-squares solution of A x ~ b in one call.
        ! rcond defaults to max(m,n)*epsilon; a caller whose matrix is itself
        ! approximate (a finite-difference Jacobian, say) should pass its own,
        ! since no rank decision can be sharper than the entries it is made on.
        pure module subroutine linalg_lsq(a, b, x, rank, stat, errmsg, rcond, rnorm)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),                  intent(in)            :: b(:)
            real(real64),                  intent(out)           :: x(:)
            integer,                       intent(out), optional :: rank
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(in),  optional :: rcond
            real(real64),                  intent(out), optional :: rnorm
        end subroutine linalg_lsq

        ! Column-pivoted Householder QR:  A P = Q R.  On return f holds R in
        ! its upper triangle and the Householder vectors of Q below it, tau
        ! the reflector scalars, and jpvt the permutation (column j of the
        ! factored matrix is column jpvt(j) of A).
        pure module subroutine linalg_qrp(a, f, tau, jpvt, stat, errmsg)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: f(:,:)
            real(real64),     allocatable, intent(out)           :: tau(:)
            integer,          allocatable, intent(out)           :: jpvt(:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine linalg_qrp

        ! Factorise A into a reusable complete orthogonal decomposition.
        pure module subroutine linalg_cod(a, f, stat, errmsg, rcond)
            real(real64),                  intent(in)            :: a(:,:)
            type(linalg_cod_t),            intent(out)           :: f
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(in),  optional :: rcond
        end subroutine linalg_cod

        ! Minimum-norm least-squares solution for one right-hand side.
        ! The type-bound %solve is sugar over this; the work is done here
        ! against a non-polymorphic factorisation, which gfortran 16.1.0
        ! requires (see the note in linalg_sm.f90).
        pure module subroutine linalg_solve(f, b, x, stat, errmsg, rnorm)
            type(linalg_cod_t),            intent(in)            :: f
            real(real64),                  intent(in)            :: b(:)
            real(real64),                  intent(out)           :: x(:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(out), optional :: rnorm
        end subroutine linalg_solve

        pure module subroutine cod_solve(this, b, x, stat, errmsg, rnorm)
            class(linalg_cod_t),           intent(in)            :: this
            real(real64),                  intent(in)            :: b(:)
            real(real64),                  intent(out)           :: x(:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(out), optional :: rnorm
        end subroutine cod_solve

        ! The damped least-squares solution
        !     min || [ A       ] x - [ b ] ||
        !         || [ diag(d) ]     [ 0 ] ||
        ! against the factorisation of A; d(n) >= 0 in A's own column order.
        ! Levenberg's step is d = sqrt(lambda).  The whole of R is used, so the
        ! answer is that of the stacked system, not of A truncated to its
        ! numerical rank.  With every d(j) > 0 the damped system has full
        ! rank; a zero d(j) can leave it singular, and then the trailing
        ! components are set to zero (MINPACK's rule), which is a basic
        ! solution, not the minimum-norm one.  The exception is uniform
        ! damping (every d(j) equal) on a factorisation of full rank, which
        ! is solved through the COD's T and Z at (k/n)**3 of the cost: there
        ! a zero damping gives the minimum-norm answer, that of %solve.
        pure module subroutine linalg_damped(f, b, d, x, stat, errmsg)
            type(linalg_cod_t),            intent(in)            :: f
            real(real64),                  intent(in)            :: b(:)
            real(real64),                  intent(in)            :: d(:)
            real(real64),                  intent(out)           :: x(:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine linalg_damped

        pure module subroutine cod_damped(this, b, d, x, stat, errmsg)
            class(linalg_cod_t),           intent(in)            :: this
            real(real64),                  intent(in)            :: b(:)
            real(real64),                  intent(in)            :: d(:)
            real(real64),                  intent(out)           :: x(:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine cod_damped

        ! An orthonormal basis of the null space of A at the factorisation's
        ! numerical rank k: nb is n x (n-k), its columns in A's ORIGINAL
        ! column order, A nb ~ 0 to the rank decision's accuracy.  Full rank
        ! gives an n x 0 nb; k = 0 (the zero matrix, or no rows) gives the
        ! identity.  A P = Q [T 0] Z^T in pivoted coordinates, so the basis
        ! is P times Z's last n-k columns.  The same gfortran 16.1.0 note as
        ! linalg_solve: the work is here, %null_space is the wrapper.
        pure module subroutine linalg_null(f, nb, stat, errmsg)
            type(linalg_cod_t),            intent(in)            :: f
            real(real64),     allocatable, intent(out)           :: nb(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine linalg_null

        pure module subroutine cod_null(this, nb, stat, errmsg)
            class(linalg_cod_t),           intent(in)            :: this
            real(real64),     allocatable, intent(out)           :: nb(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine cod_null

        ! The numerical rank, or -1 if the factorisation has not been built.
        pure module function cod_rank(this) result(k)
            class(linalg_cod_t), intent(in) :: this
            integer                         :: k
        end function cod_rank

        pure module function cod_nrows(this) result(m)
            class(linalg_cod_t), intent(in) :: this
            integer                         :: m
        end function cod_nrows

        pure module function cod_ncols(this) result(n)
            class(linalg_cod_t), intent(in) :: this
            integer                         :: n
        end function cod_ncols

    end interface

    ! True when no entry is a NaN or an infinity.  The ieee inquiry is used
    ! because it raises no flag: an ordered comparison with a NaN (maxval
    ! makes them) signals invalid, which stops a client built to trap on it.
    interface all_finite
        pure module function all_finite_r(a) result(ok)
            real(real64), intent(in) :: a(:,:)
            logical                  :: ok
        end function all_finite_r

        pure module function all_finite_c(a) result(ok)
            complex(real64), intent(in) :: a(:,:)
            logical                     :: ok
        end function all_finite_c
    end interface all_finite

    ! Scaling by powers of 2, shared by linalg_eig and linalg_expm.
    !
    ! times2: c 2**k, exact short of overflow and underflow.
    interface times2
        elemental module function times2_r(c, k) result(s)
            real(real64), intent(in) :: c
            integer,      intent(in) :: k
            real(real64)             :: s
        end function times2_r

        elemental module function times2_c(c, k) result(s)
            complex(real64), intent(in) :: c
            integer,         intent(in) :: k
            complex(real64)             :: s
        end function times2_c
    end interface times2

    interface
        ! Where a is not zero, the diagonal left out.
        pure module function off_diagonal(a) result(off)
            complex(real64), intent(in) :: a(:,:)
            logical, allocatable        :: off(:,:)
        end function off_diagonal

        ! The exponents e for which D^-1 A D, D = diag(2**e), is balanced:
        ! the largest of the entries marked in among is level between
        ! each row and its column.  among is false on the diagonal and
        ! wherever a is zero.
        pure module function balance(a, among) result(e)
            complex(real64), intent(in) :: a(:,:)
            logical,         intent(in) :: among(:,:)
            integer, allocatable        :: e(:)
        end function balance
    end interface

    ! The thin singular value decomposition  A = U diag(s) V^H  of an m x n
    ! matrix, k = min(m,n):  s(k) real, >= 0 and descending;  u m x k and
    ! v n x k with orthonormal columns (V^H is V^T for a real matrix).
    ! u and v are optional, and the one not asked for is not accumulated,
    ! so the singular values alone are the cheap call.  Where a singular
    ! value is zero, or at the rounding level of the matrix, the column of
    ! u (or of v, for a wide matrix) is an arbitrary completion of the
    ! orthonormal set.
    !
    ! On linalg_err_value (a NaN or an infinity in a) s is all zero and u, v
    ! are not allocated.  linalg_err_converge is the sweep limit, never seen
    ! on finite data; the results are then the last iterate.
    interface linalg_svd
        pure module subroutine svd_real(a, s, u, v, stat, errmsg)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: s(:)
            real(real64),     allocatable, intent(out), optional :: u(:,:)
            real(real64),     allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine svd_real

        pure module subroutine svd_complex(a, s, u, v, stat, errmsg)
            complex(real64),               intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: s(:)
            complex(real64),  allocatable, intent(out), optional :: u(:,:)
            complex(real64),  allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine svd_complex
    end interface linalg_svd

    ! The pseudo-inverse, n x m:  x = V diag(1/s) U^H  over the singular
    ! values above rcond * s(1); rcond defaults to max(m,n)*epsilon.  rank
    ! is how many those are, or -1 on an error (x is then all zero).
    interface linalg_pinv
        pure module subroutine pinv_real(a, x, rank, stat, errmsg, rcond)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: x(:,:)
            integer,                       intent(out), optional :: rank
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(in),  optional :: rcond
        end subroutine pinv_real

        pure module subroutine pinv_complex(a, x, rank, stat, errmsg, rcond)
            complex(real64),               intent(in)            :: a(:,:)
            complex(real64),  allocatable, intent(out)           :: x(:,:)
            integer,                       intent(out), optional :: rank
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
            real(real64),                  intent(in),  optional :: rcond
        end subroutine pinv_complex
    end interface linalg_pinv

    interface

        ! The numerical rank from the singular values s (descending) of an
        ! m x n matrix: how many exceed rcond * s(1), rcond defaulting to
        ! max(m,n)*epsilon.
        pure module function linalg_svd_rank(s, m, n, rcond) result(k)
            real(real64), intent(in)           :: s(:)
            integer,      intent(in)           :: m, n
            real(real64), intent(in), optional :: rcond
            integer                            :: k
        end function linalg_svd_rank

        ! The 2-norm condition number s(1)/s(k) from the singular values
        ! (descending): huge() when the smallest is zero, 1 for none at all.
        pure module function linalg_svd_cond(s) result(c)
            real(real64), intent(in) :: s(:)
            real(real64)             :: c
        end function linalg_svd_cond

    end interface

    ! Eigenvalues w(n), real and descending, and eigenvectors of the n x n
    ! real symmetric or complex Hermitian matrix a:  A V = V diag(w),  the
    ! columns of v orthonormal.  It is the Hermitian part (A + A^H)/2 that
    ! is decomposed, so a matrix symmetric only to rounding is welcome.
    ! Each eigenvector is turned so that its largest component is real and
    ! positive.  v is optional and is not accumulated when absent.
    !
    ! linalg_err_shape: a is not square (w has no elements).
    ! linalg_err_value: a NaN or an infinity in a (w is all zero).
    ! linalg_err_converge is the sweep limit, never seen on finite data.
    ! v is not allocated after the first two.
    interface linalg_eigh
        pure module subroutine eigh_real(a, w, v, stat, errmsg)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: w(:)
            real(real64),     allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine eigh_real

        pure module subroutine eigh_complex(a, w, v, stat, errmsg)
            complex(real64),               intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: w(:)
            complex(real64),  allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine eigh_complex
    end interface linalg_eigh

    ! Eigenvalues w(n) and eigenvectors of any n x n matrix a:
    ! A V = V diag(w).  Both are complex whatever a is.  The order is
    ! descending real part and, where those are equal, descending
    ! imaginary part.  Each eigenvector has unit length and its largest
    ! component real and positive; v is optional.
    !
    ! For a real matrix the complex eigenvalues are returned as exact
    ! conjugate pairs, their vectors conjugate too, and an eigenvalue
    ! whose imaginary part is rounding alone is returned real, with a
    ! real vector.
    !
    ! A defective matrix (too few independent eigenvectors) is not
    ! refused: the vectors of a repeated eigenvalue are then parallel, or
    ! nearly, and v is singular to working precision.
    !
    ! The matrix is balanced first, so entries that differ by many orders
    ! of magnitude do not cost the small eigenvalues their accuracy, and
    ! the eigenvalues of a triangular matrix, its rows and columns in any
    ! order, are its diagonal exactly.  A vector that the balancing would
    ! spoil is found afresh from a as given, so that A v = w v holds to
    ! rounding in the largest entry of a.
    !
    ! Errors as linalg_eigh; linalg_err_converge is the iteration limit
    ! of the QR step, and w, v are then the last iterate.
    interface linalg_eig
        pure module subroutine eig_real(a, w, v, stat, errmsg)
            real(real64),                  intent(in)            :: a(:,:)
            complex(real64),  allocatable, intent(out)           :: w(:)
            complex(real64),  allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine eig_real

        pure module subroutine eig_complex(a, w, v, stat, errmsg)
            complex(real64),               intent(in)            :: a(:,:)
            complex(real64),  allocatable, intent(out)           :: w(:)
            complex(real64),  allocatable, intent(out), optional :: v(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine eig_complex
    end interface linalg_eig

    ! The matrix exponential  e = I + A + A**2/2! + ...  of a square
    ! matrix, real or complex; e has the kind of a. Every square matrix
    ! has one, a defective matrix included.
    !
    ! Bad scaling is taken out first.  A matrix that has to be halved (a
    ! 1-norm over about 5.4) is worked on as D^-1 A D, D a diagonal of
    ! powers of 2 that brings its entries level, and D is undone
    ! exactly: [1 1e16; 1e-16 1] is as good as [1 1; 1 1], and a
    ! triangle with 1e16 below its diagonal as good as one with 1.  The
    ! error is then about rounding times the size of the scaled matrix.
    ! A smaller matrix is taken as it is and is good to rounding in the
    ! largest entry of the result; an entry far below that may have no
    ! digits.
    !
    ! An entry i,j that no chain of non-zero entries a(i,k1), a(k1,k2),
    ! ... a(km,j) leads to is exactly zero: a triangular matrix has a
    ! triangular exponential, its rows and columns in any order.
    !
    ! linalg_err_shape: a is not square (e is 0 x 0).
    ! linalg_err_value: a NaN or an infinity in a (e is all zero).
    ! linalg_err_range: the exponential overflows; e is all zero when that
    ! is seen before the computation, otherwise it holds what was computed,
    ! infinities and NaNs among it.
    interface linalg_expm
        pure module subroutine expm_real(a, e, stat, errmsg)
            real(real64),                  intent(in)            :: a(:,:)
            real(real64),     allocatable, intent(out)           :: e(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine expm_real

        pure module subroutine expm_complex(a, e, stat, errmsg)
            complex(real64),               intent(in)            :: a(:,:)
            complex(real64),  allocatable, intent(out)           :: e(:,:)
            integer,                       intent(out), optional :: stat
            character(len=:), allocatable, intent(out), optional :: errmsg
        end subroutine expm_complex
    end interface linalg_expm

end module linalg
