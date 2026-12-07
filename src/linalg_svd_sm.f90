! The singular value decomposition of the linalg module - see linalg.f90.
!
! One-sided Jacobi (Hestenes): plane rotations applied from the right make
! the columns of a tall matrix W mutually orthogonal, W = A V.  The column
! lengths are then the singular values and the normalised columns are U.
! A wide matrix is done through its conjugate transpose, with U and V
! exchanged.  No bidiagonalisation and no shifts: short, and the same for
! real and complex.  A column that falls to the rounding level of the whole
! matrix (epsilon times its Frobenius norm) is left alone as noise: its
! singular value is reported at that level, below the default rank
! tolerance, and its place in U is filled by an orthonormal completion.
! The cost, about 2 m n**2 a sweep and a handful of sweeps, is no burden at
! the sizes a sketch or a calculator produces.
!
! The real and the complex procedures have the same statements, so the
! statements are written once, in linalg_svd_body.inc and
! linalg_pinv_body.inc; each procedure here declares what depends on the
! kind and includes them.  cj is the conjugate, the identity on a real.
!
submodule (linalg) linalg_svd_sm

    implicit none

    real(real64), parameter :: zero = 0.0_real64
    real(real64), parameter :: one  = 1.0_real64

    integer, parameter :: max_sweeps = 60

    interface cj
        procedure cj_real, cj_complex
    end interface cj

contains

    pure module subroutine svd_real(a, s, u, v, stat, errmsg)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: s(:)
        real(real64),     allocatable, intent(out), optional :: u(:,:)
        real(real64),     allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: w(:,:), vv(:,:), uu(:,:), col(:)
        real(real64)              :: gamma, ph

        include 'linalg_svd_body.inc'
    end subroutine svd_real

    pure module subroutine svd_complex(a, s, u, v, stat, errmsg)
        complex(real64),               intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: s(:)
        complex(real64),  allocatable, intent(out), optional :: u(:,:)
        complex(real64),  allocatable, intent(out), optional :: v(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        complex(real64), allocatable :: w(:,:), vv(:,:), uu(:,:), col(:)
        complex(real64)              :: gamma, ph

        include 'linalg_svd_body.inc'
    end subroutine svd_complex

    pure module subroutine pinv_real(a, x, rank, stat, errmsg, rcond)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: x(:,:)
        integer,                       intent(out), optional :: rank
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(in),  optional :: rcond

        real(real64), allocatable :: u(:,:), v(:,:)

        include 'linalg_pinv_body.inc'
    end subroutine pinv_real

    pure module subroutine pinv_complex(a, x, rank, stat, errmsg, rcond)
        complex(real64),               intent(in)            :: a(:,:)
        complex(real64),  allocatable, intent(out)           :: x(:,:)
        integer,                       intent(out), optional :: rank
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        real(real64),                  intent(in),  optional :: rcond

        complex(real64), allocatable :: u(:,:), v(:,:)

        include 'linalg_pinv_body.inc'
    end subroutine pinv_complex

    pure module function linalg_svd_rank(s, m, n, rcond) result(k)
        real(real64), intent(in)           :: s(:)
        integer,      intent(in)           :: m, n
        real(real64), intent(in), optional :: rcond
        integer                            :: k
        real(real64) :: rc

        k = 0
        if (size(s) == 0) return
        rc = real(max(m, n), real64) * epsilon(one)
        if (present(rcond)) rc = rcond
        k = count(s > rc * s(1))
    end function linalg_svd_rank

    pure module function linalg_svd_cond(s) result(c)
        real(real64), intent(in) :: s(:)
        real(real64)             :: c

        if (size(s) == 0) then
            c = one
        else if (s(size(s)) > zero) then
            c = s(1) / s(size(s))
        else
            c = huge(one)
        end if
    end function linalg_svd_cond

    ! ------------------------------------------------------------------
    ! Private helpers
    ! ------------------------------------------------------------------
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

end submodule linalg_svd_sm
