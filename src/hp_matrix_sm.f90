submodule (hp_matrix) hp_matrix_sm
    implicit none

contains

    pure module function matrix_power(a, n) result(p)
        complex(real64), intent(in)  :: a(:,:)
        integer, intent(in)          :: n
        complex(real64), allocatable :: p(:,:)
        complex(real64), allocatable :: b(:,:)
        integer :: i, k

        allocate(p(size(a,1), size(a,1)), source=(0.0_real64, 0.0_real64))
        do concurrent (i = 1:size(a,1))
            p(i,i) = 1
        end do
        b = a
        k = n
        squaring: do while (k > 0)
            if (mod(k, 2) == 1) p = matmul(p, b)
            k = k/2
            if (k > 0) b = matmul(b, b)
        end do squaring
    end function matrix_power

    pure module function matrix_det(a) result(d)
        complex(real64), intent(in) :: a(:,:)
        complex(real64) :: d
        complex(real64), allocatable :: lu(:,:)
        complex(real64) :: s(0:5), c(0:5)
        integer, allocatable :: perm(:)
        real(real64) :: pmin
        integer :: sgn, i

        select case (size(a, 1))
        case (0)
            d = 1
        case (1)
            d = a(1,1)
        case (2)
            d = a(1,1)*a(2,2) - a(1,2)*a(2,1)
        case (3)
            d = a(1,1)*(a(2,2)*a(3,3) - a(2,3)*a(3,2)) &
              - a(1,2)*(a(2,1)*a(3,3) - a(2,3)*a(3,1)) &
              + a(1,3)*(a(2,1)*a(3,2) - a(2,2)*a(3,1))
        case (4)
            ! by the 2 by 2 minors of the top two rows and of the bottom two
            s = [minor2(a, 1, 1, 2), minor2(a, 1, 1, 3), minor2(a, 1, 1, 4), &
                 minor2(a, 1, 2, 3), minor2(a, 1, 2, 4), minor2(a, 1, 3, 4)]
            c = [minor2(a, 3, 1, 2), minor2(a, 3, 1, 3), minor2(a, 3, 1, 4), &
                 minor2(a, 3, 2, 3), minor2(a, 3, 2, 4), minor2(a, 3, 3, 4)]
            d = s(0)*c(5) - s(1)*c(4) + s(2)*c(3) + s(3)*c(2) - s(4)*c(1) + s(5)*c(0)
        case default
            call lu_factor(a, lu, perm, sgn, pmin)
            if (pmin == 0) then
                d = 0
            else
                d = sgn*product([(lu(i,i), i = 1, size(a, 1))])
            end if
        end select
    end function matrix_det

    ! The minor of rows r and r+1, columns i and j
    pure function minor2(a, r, i, j) result(m)
        complex(real64), intent(in) :: a(:,:)
        integer, intent(in)         :: r, i, j
        complex(real64) :: m
        m = a(r,i)*a(r+1,j) - a(r,j)*a(r+1,i)
    end function minor2

    ! P A = L U by Gaussian elimination with partial pivoting. L (unit
    ! diagonal) and U share `lu`; row i of P A is row perm(i) of A; sgn is
    ! the sign of the permutation; pmin is the smallest pivot's magnitude.
    ! A pivot of exactly zero ends the work, with pmin 0.
    pure subroutine lu_factor(a, lu, perm, sgn, pmin)
        complex(real64), intent(in)               :: a(:,:)
        complex(real64), allocatable, intent(out) :: lu(:,:)
        integer, allocatable, intent(out)         :: perm(:)
        integer, intent(out)                      :: sgn
        real(real64), intent(out)                 :: pmin
        complex(real64), allocatable :: row(:)
        integer :: n, i, j, k, p

        n    = size(a, 1)
        lu   = a
        perm = [(i, i = 1, n)]
        sgn  = 1
        pmin = huge(pmin)
        columns: do k = 1, n
            p = k - 1 + maxloc(abs(lu(k:n,k)), dim=1)
            pmin = min(pmin, abs(lu(p,k)))
            if (pmin == 0) exit columns
            if (p /= k) then
                row     = lu(k,:)
                lu(k,:) = lu(p,:)
                lu(p,:) = row
                perm([k, p]) = perm([p, k])
                sgn = -sgn
            end if
            lu(k+1:n,k) = lu(k+1:n,k)/lu(k,k)
            do j = k + 1, n
                lu(k+1:n,j) = lu(k+1:n,j) - lu(k+1:n,k)*lu(k,j)
            end do
        end do columns
    end subroutine lu_factor

    pure module subroutine matrix_solve(a, b, x, singular)
        complex(real64), intent(in)               :: a(:,:), b(:,:)
        complex(real64), allocatable, intent(out) :: x(:,:)
        logical, intent(out)                      :: singular
        complex(real64), allocatable :: lu(:,:)
        integer, allocatable :: perm(:)
        real(real64) :: pmin
        integer :: n, sgn, j, k

        n = size(a, 1)
        call lu_factor(a, lu, perm, sgn, pmin)
        singular = pmin <= n*epsilon(pmin)*maxval(abs(a))
        if (singular) return

        x = b(perm,:)
        do j = 1, size(x, 2)
            do k = 1, n                       ! L y = P b
                x(k+1:n,j) = x(k+1:n,j) - x(k,j)*lu(k+1:n,k)
            end do
            do k = n, 1, -1                   ! U x = y
                x(k,j) = x(k,j)/lu(k,k)
                x(1:k-1,j) = x(1:k-1,j) - x(k,j)*lu(1:k-1,k)
            end do
        end do
    end subroutine matrix_solve

    pure module subroutine matrix_inverse(a, x, singular)
        complex(real64), intent(in)               :: a(:,:)
        complex(real64), allocatable, intent(out) :: x(:,:)
        logical, intent(out)                      :: singular
        complex(real64), allocatable :: id(:,:)
        integer :: i

        allocate(id(size(a,1), size(a,1)), source=(0.0_real64, 0.0_real64))
        do concurrent (i = 1:size(a,1))
            id(i,i) = 1
        end do
        call matrix_solve(a, id, x, singular)
    end subroutine matrix_inverse

    pure module function matrix_trace(a) result(t)
        complex(real64), intent(in) :: a(:,:)
        complex(real64) :: t
        integer :: i
        t = sum([(a(i,i), i = 1, min(size(a, 1), size(a, 2)))])
    end function matrix_trace

    pure module function matrix_norm(a) result(r)
        complex(real64), intent(in) :: a(:,:)
        real(real64) :: r
        real(real64) :: big

        ! scaled by the largest element, so that the squares cannot overflow
        big = maxval(abs(a))
        if (big > 0) then
            r = big*sqrt(sum((abs(a)/big)**2))
        else
            r = 0
        end if
    end function matrix_norm

end submodule hp_matrix_sm
