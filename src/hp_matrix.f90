!! Matrix arithmetic that is more than one intrinsic: pure procedures on
!! complex matrices, with nothing of the calculator in them, so they can be
!! tested on their own (utest_matrix.f90).
module hp_matrix
    use iso_fortran_env, only: real64
    implicit none
    private

    public :: matrix_power     !! a square matrix to a whole power, 0 or more
    public :: matrix_det       !! the determinant of a square matrix
    public :: matrix_solve     !! X with A X = B
    public :: matrix_inverse   !! the inverse of a square matrix
    public :: matrix_trace     !! the sum of the diagonal
    public :: matrix_norm      !! the Frobenius norm
    public :: matrix_identity  !! the n by n identity

    interface
        pure module function matrix_identity(n) result(a)
            integer, intent(in) :: n
            complex(real64)     :: a(n,n)
        end function matrix_identity

        !! a**n by repeated squaring; a**0 is the identity. `a` must be
        !! square and n must not be negative: the caller checks both.
        pure module function matrix_power(a, n) result(p)
            complex(real64), intent(in)  :: a(:,:)
            integer, intent(in)          :: n
            complex(real64), allocatable :: p(:,:)
        end function matrix_power

        !! The determinant of a square matrix: by the direct formula up to
        !! 4 by 4, so that small whole-number matrices come out exact, and
        !! as the product of the LU pivots above that. A singular matrix
        !! gives 0, or something tiny.
        pure module function matrix_det(a) result(d)
            complex(real64), intent(in) :: a(:,:)
            complex(real64) :: d
        end function matrix_det

        !! The solution X of A X = B, by Gaussian elimination with partial
        !! pivoting. `a` must be square and `b` have as many rows: the
        !! caller checks both. `singular` when a pivot is negligible
        !! against the matrix (n eps times its largest element); x is
        !! then not allocated.
        pure module subroutine matrix_solve(a, b, x, singular)
            complex(real64), intent(in)               :: a(:,:), b(:,:)
            complex(real64), allocatable, intent(out) :: x(:,:)
            logical, intent(out)                      :: singular
        end subroutine matrix_solve

        !! The inverse of a square matrix: matrix_solve with the identity
        pure module subroutine matrix_inverse(a, x, singular)
            complex(real64), intent(in)               :: a(:,:)
            complex(real64), allocatable, intent(out) :: x(:,:)
            logical, intent(out)                      :: singular
        end subroutine matrix_inverse

        !! The sum of the diagonal of a square matrix
        pure module function matrix_trace(a) result(t)
            complex(real64), intent(in) :: a(:,:)
            complex(real64) :: t
        end function matrix_trace

        !! The Frobenius norm: the root of the sum of the squared
        !! magnitudes of the elements
        pure module function matrix_norm(a) result(r)
            complex(real64), intent(in) :: a(:,:)
            real(real64) :: r
        end function matrix_norm
    end interface

end module hp_matrix
