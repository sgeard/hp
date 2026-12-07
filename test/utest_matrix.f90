!! Unit tests for hp_matrix: the matrix arithmetic on its own.
program utest_matrix
    use iso_fortran_env, only: real64
    use hp_matrix
    implicit none

    integer :: n_passed = 0, n_failed = 0
    complex(real64) :: a(2,2), f(2,2), z(2,2), id(2,2), one(1,1)
    complex(real64), allocatable :: p(:,:), x(:,:)
    complex(real64) :: a3(3,3), a4(4,4), a5(5,5), b3(3,1), b2(3,2), row(1,2)
    logical :: singular
    integer :: k, i

    a  = reshape([complex(real64) :: 1, 3, 2, 4], [2, 2])          ! rows 1 2, 3 4
    f  = reshape([complex(real64) :: 1, 1, 1, 0], [2, 2])          ! Fibonacci
    z  = reshape([complex(real64) :: 0, 0, 1, 0], [2, 2])          ! nilpotent
    id = reshape([complex(real64) :: 1, 0, 0, 1], [2, 2])

    ! --- matrix_power ---
    p = matrix_power(a, 0)
    call check(all(shape(p) == [2, 2]) .and. all(p == id), 'the power 0 is the identity')
    p = matrix_power(a, 1)
    call check(all(p == a), 'the power 1 is the matrix')
    p = matrix_power(a, 2)
    call check(all(p == matmul(a, a)), 'the power 2 is the square')
    p = matrix_power(a, 3)
    call check(all(p == reshape([complex(real64) :: 37, 81, 54, 118], [2, 2])), 'the power 3')
    p = matrix_power(a, 5)
    call check(all(p == matmul(matmul(matmul(matmul(a, a), a), a), a)), 'an odd power, by repeated squaring')
    p = matrix_power(f, 30)
    call check(p(1,2) == 832040 .and. p(1,1) == 1346269 .and. p(2,2) == 514229, 'the power 30 gives Fibonacci numbers exactly')
    p = matrix_power(z, 2)
    call check(all(p == 0), 'a nilpotent matrix squares to zero')
    p = matrix_power(z, 0)
    call check(all(p == id), 'but its power 0 is still the identity')
    one(1,1) = (0.0_real64, 1.0_real64)
    p = matrix_power(one, 3)
    call check(all(shape(p) == [1, 1]) .and. p(1,1) == (0.0_real64, -1.0_real64), 'a 1 by 1 complex matrix: i cubed is -i')
    a = reshape([complex(real64) :: (0, 1), 0, 0, (0, 1)], [2, 2])
    p = matrix_power(a, 2)
    call check(all(p == -id), 'i times the identity squares to minus the identity')
    k = 0
    p = matrix_power(id, huge(k))
    call check(all(p == id), 'the largest power of the identity')

    ! --- matrix_det: the direct formulas ---
    a  = reshape([complex(real64) :: 1, 3, 2, 4], [2, 2])
    a3 = reshape([complex(real64) :: 2, 1, 1,  1, 3, 0,  1, 2, 0], [3, 3])   ! rows 2 1 1, 1 3 2, 1 0 0
    a4 = reshape([complex(real64) :: 1, 5, 2, 3,  2, 6, 6, 1,  3, 7, 4, 1,  4, 8, 8, 2], [4, 4])
    one(1,1) = 7
    call check(matrix_det(one) == 7, 'the determinant of a 1 by 1 matrix is its element')
    call check(matrix_det(a) == -2, 'a 2 by 2 determinant is exact')
    call check(matrix_det(a3) == -1, 'a 3 by 3 determinant is exact')
    call check(matrix_det(a4) == 72, 'a 4 by 4 determinant is exact')
    call check(matrix_det(transpose(a4)) == 72, 'and the same for the transpose')
    a4(2,:) = a4(1,:)
    call check(matrix_det(a4) == 0, 'two equal rows give exactly 0')
    call check(matrix_det(id) == 1 .and. matrix_det(z) == 0, 'the identity gives 1, a singular matrix 0')
    call check(matrix_det((0.0_real64, 1.0_real64)*id) == -1, 'a complex determinant')

    ! --- matrix_det: by LU above 4 by 4 ---
    a5 = 0
    do i = 1, 5
        a5(i,i) = i + 1
        if (i < 5) a5(i,i+1) = 1
        if (i < 5) a5(i+1,i) = 1
    end do
    a5(1,5) = 1
    a5(5,1) = 1
    call check(abs(matrix_det(a5) - 442) < 1d-10, 'a 5 by 5 determinant by LU')
    a5(4,:) = 2*a5(2,:)
    call check(abs(matrix_det(a5)) < 1d-10, 'a singular 5 by 5 matrix gives 0, or nearly')
    a5 = 0
    a5(1,2) = 1
    a5(2,1) = 1
    a5(3,3) = 1
    a5(4,4) = 1
    a5(5,5) = 1
    call check(matrix_det(a5) == -1, 'a row swap changes the sign')
    a5(3,3) = 0
    call check(matrix_det(a5) == 0, 'a column of zeros gives exactly 0')

    ! --- matrix_solve ---
    b3 = reshape([complex(real64) :: 4, 5, 6], [3, 1])
    call matrix_solve(a3, b3, x, singular)
    call check(.not. singular .and. all(shape(x) == [3, 1]), 'a 3 by 3 system is solved')
    call check(maxval(abs(x(:,1) - [6, 15, -23])) < 1d-12, 'with the right answer')
    b2(:,1) = b3(:,1)
    b2(:,2) = [1, 0, 0]
    call matrix_solve(a3, b2, x, singular)
    call check(all(shape(x) == [3, 2]) .and. maxval(abs(matmul(a3, x) - b2)) < 1d-12, 'several right-hand sides at once')
    call matrix_solve(reshape([complex(real64) :: 0, 1, 1, 0], [2, 2]), id, x, singular)
    call check(.not. singular .and. all(x == reshape([complex(real64) :: 0, 1, 1, 0], [2, 2])), &
               'a zero on the diagonal is pivoted past')
    call matrix_solve(reshape([complex(real64) :: 1, 2, 2, 4], [2, 2]), id, x, singular)
    call check(singular .and. .not. allocated(x), 'a singular matrix is reported, with no answer')
    call matrix_solve(reshape([complex(real64) :: 0, 0, 0, 0], [2, 2]), id, x, singular)
    call check(singular, 'and so is a matrix of zeros')
    a3(3,:) = a3(1,:) + a3(2,:)
    call matrix_solve(a3, b3, x, singular)
    call check(singular, 'and a 3 by 3 matrix whose rows are dependent')

    ! --- matrix_inverse ---
    call matrix_inverse(a, x, singular)
    call check(.not. singular .and. maxval(abs(x - reshape([complex(real64) :: -2, 1.5d0, 1, -0.5d0], [2, 2]))) < 1d-14, &
               'the inverse of a 2 by 2 matrix')
    call check(maxval(abs(matmul(a, x) - id)) < 1d-14, 'times the matrix is the identity')
    call matrix_inverse(1d-20*id, x, singular)
    call check(.not. singular .and. abs(x(1,1) - 1d20) < 1d6, 'a small matrix is not a singular one')
    one(1,1) = (0.0_real64, 2.0_real64)
    call matrix_inverse(one, x, singular)
    call check(.not. singular .and. abs(x(1,1) - (0.0_real64, -0.5_real64)) < 1d-15, 'a complex inverse')
    call matrix_inverse(z, x, singular)
    call check(singular, 'a singular matrix has none')

    ! --- matrix_trace and matrix_norm ---
    call check(matrix_trace(a) == 5 .and. matrix_trace(a4) == matrix_trace(transpose(a4)), 'the trace is the sum of the diagonal')
    row(1,:) = [complex(real64) :: 3, 4]
    call check(abs(matrix_norm(row) - 5) < 1d-14, 'the norm of 3 4 is 5')
    row(1,:) = [complex(real64) :: (0, 3), (4, 0)]
    call check(abs(matrix_norm(row) - 5) < 1d-14, 'by magnitudes, for complex elements')
    call check(abs(matrix_norm(a) - sqrt(30.0_real64)) < 1d-14 .and. matrix_norm(0*a) == 0, 'over every element')
    row(1,:) = [complex(real64) :: 3d200, 4d200]
    call check(abs(matrix_norm(row)/5d200 - 1) < 1d-14, 'without overflow')

    write(*,'(/a,i0,a,i0)') 'Passed: ', n_passed, '  Failed: ', n_failed
    if (n_failed > 0) error stop 1

contains

    subroutine check(cond, what)
        logical, intent(in)      :: cond
        character(*), intent(in) :: what
        if (cond) then
            n_passed = n_passed + 1
            write(*,'(a)') 'PASS: '//what
        else
            n_failed = n_failed + 1
            write(*,'(a)') 'FAIL: '//what
        end if
    end subroutine check

end program utest_matrix
