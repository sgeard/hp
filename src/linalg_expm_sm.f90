! The matrix exponential of the linalg module - see linalg.f90.
!
! Scaling and squaring with the [13/13] diagonal Pade approximant (Higham,
! "The scaling and squaring method for the matrix exponential revisited",
! SIAM J. Matrix Anal. Appl. 26, 2005): the matrix is halved until its
! 1-norm is below theta13, where the approximant is exact to rounding;
! exp is then p(X) / p(-X), the even and the odd powers of X formed once
! and shared between numerator and denominator; and the answer is squared
! back up, exp(A) = exp(A / 2**s) ** (2**s).  Always order 13: the lower
! orders Higham uses for small norms save a few products and nothing else.
! It needs no eigenvectors, so a defective matrix is as good as any other.
!
! A symmetric or Hermitian matrix goes by its eigenvalues instead,
! V exp(w) V^H through linalg_eigh, which is exactly symmetric and keeps
! full relative accuracy where the squaring would lose it.
!
! Real and complex share their statements, linalg_expm_body.inc.
!
submodule (linalg) linalg_expm_sm

    implicit none

    real(real64), parameter :: zero = 0.0_real64
    real(real64), parameter :: two  = 2.0_real64

    ! The 1-norm up to which the [13/13] approximant is good to rounding
    real(real64), parameter :: theta13 = 5.371920351148152_real64

    ! Its coefficients, of x**0 to x**13
    real(real64), parameter :: pade(14) = [ &
        64764752532480000.0_real64, 32382376266240000.0_real64, 7771770303897600.0_real64, &
        1187353796428800.0_real64,  129060195264000.0_real64,   10559470521600.0_real64,   &
        670442572800.0_real64,      33522128640.0_real64,       1323241920.0_real64,       &
        40840800.0_real64,          960960.0_real64,            16380.0_real64,            &
        182.0_real64,               1.0_real64]

    interface cj
        procedure cj_real, cj_complex
    end interface cj

contains

    pure module subroutine expm_real(a, e, stat, errmsg)
        real(real64),                  intent(in)            :: a(:,:)
        real(real64),     allocatable, intent(out)           :: e(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        real(real64), allocatable :: x(:,:), x2(:,:), x4(:,:), x6(:,:), u(:,:), v(:,:), vh(:,:), row(:)
        real(real64)              :: piv

        include 'linalg_expm_body.inc'
    end subroutine expm_real

    pure module subroutine expm_complex(a, e, stat, errmsg)
        complex(real64),               intent(in)            :: a(:,:)
        complex(real64),  allocatable, intent(out)           :: e(:,:)
        integer,                       intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg

        complex(real64), allocatable :: x(:,:), x2(:,:), x4(:,:), x6(:,:), u(:,:), v(:,:), vh(:,:), row(:)
        complex(real64)              :: piv

        include 'linalg_expm_body.inc'
    end subroutine expm_complex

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

end submodule linalg_expm_sm
