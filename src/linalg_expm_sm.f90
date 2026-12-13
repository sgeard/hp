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
! The squaring multiplies the rounding of exp(A / 2**s) by about 2**s, so
! s must answer to what the matrix does and not to how it happens to be
! scaled: [1 1e16; 1e-16 1] has the 1-norm 1e16 and is [1 1; 1 1] in
! other units.  When halving is needed at all the matrix is therefore
! looked at as D^-1 A D, D a diagonal of powers of 2 (exp_scaling), the
! exponential of that is taken and D is undone, exp(A) = D exp(D^-1 A D)
! D^-1, all of the scaling exact.  D is used only if it saves squarings.
!
! An entry i,j with no chain of non-zero entries a(i,k1), a(k1,k2), ...
! a(km,j) is zero in every power of A and so in exp(A) (reaches).  It is
! set to zero before the squaring, which keeps it there: the elimination
! with its row exchanges leaves rounding in such places, and the squaring
! and the undoing of D would magnify it.  A triangular matrix so has a
! triangular exponential, exactly.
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

    ! reach(i,j): i = j, or a chain of non-zero entries leads from row i
    ! to column j.  Warshall's closure of the pattern of non-zeros.
    pure function reaches(nonzero) result(reach)
        logical, intent(in)  :: nonzero(:,:)
        logical, allocatable :: reach(:,:)
        integer              :: n, k

        n = size(nonzero, 1)
        reach = nonzero
        do k = 1, n
            reach(k,k) = .true.
        end do
        do k = 1, n
            reach = reach .or. (spread(reach(:,k), 2, n) .and. spread(reach(k,:), 1, n))
        end do
    end function reaches

    ! The exponents e of the scaling under which exp is taken: D^-1 A D,
    ! D = diag(2**e), whose entry i,j is a(i,j) 2**(e(j) - e(i)).  reach
    ! is reaches() of a.
    !
    ! The rows and columns fall into components, i and j in the same one
    ! when each is reached from the other; a triangular matrix has n
    ! components of one.
    !   - Inside each component the entries are balanced as for
    !     linalg_eig.  What links a component to another takes no part:
    !     it leads one way only and has no opposite number to be
    !     balanced against.
    !   - An entry that links two components can be made as small as is
    !     wanted, by scaling the whole of one component against the
    !     other.  It is brought down to level: the largest entry inside
    !     the components (diagonal included) after balancing, or 1 when
    !     they are all smaller.  It is never brought up: a small link
    !     does no harm, and raising one would raise the norm for nothing.
    ! t is the second step, the same throughout a component.  Lowering
    ! the component of j against that of i raises what leads on from j,
    ! so the links are gone over until a pass moves nothing; there is no
    ! way round in a circle between components, so that is at most one
    ! pass for each.  As in balance, only binary exponents are looked at
    ! and the arithmetic is in integers.
    pure function exp_scaling(a, reach) result(e)
        complex(real64), intent(in) :: a(:,:)
        logical,         intent(in) :: reach(:,:)
        integer, allocatable        :: e(:)

        logical, allocatable :: same(:,:), off(:,:), inside(:,:)
        integer, allocatable :: p(:,:), t(:)
        integer              :: n, i, j, pass, level, bound
        logical              :: moved

        n = size(a, 1)
        same = reach .and. transpose(reach)
        off  = off_diagonal(a)
        e    = balance(a, off .and. same)

        p = exponent(max(abs(real(a, real64)), abs(aimag(a))))
        inside = same .and. a /= zero
        level = 0
        if (any(inside)) level = max(0, maxval(p + spread(e, 1, n) - spread(e, 2, n), mask = inside))
        allocate(t(n), source = 0)
        passes: do pass = 1, n
            moved = .false.
            do j = 1, n
                links: do i = 1, n
                    if (same(i,j)) cycle links
                    if (.not. off(i,j)) cycle links
                    bound = t(i) + min(0, level - (p(i,j) + e(j) - e(i)))
                    if (t(j) <= bound) cycle links
                    where (same(:,j)) t = bound
                    moved = .true.
                end do links
            end do
            if (.not. moved) exit passes
        end do passes
        e = e + t
    end function exp_scaling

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
