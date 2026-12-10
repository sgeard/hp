! Part of the calculator (calc_state): matrices: entry, arithmetic, the
! commands of linear algebra and the functions of a matrix.
submodule (calc_state) calc_matrix_sm
    use hp_matrix, only: matrix_power, matrix_solve, matrix_inverse
    use linalg, only: linalg_svd, linalg_svd_rank, linalg_svd_cond, linalg_pinv, &
                      linalg_eig, linalg_eigh, linalg_expm, linalg_ok, linalg_err_value
    implicit none

contains

    ! The number of rows or columns that a value asks for: a whole number
    ! from 1 to MAT_MAX_DIM
    module function matrix_size(z, command, n) result(r)
        type(rpn_t), intent(in)  :: z
        character(*), intent(in) :: command
        integer, intent(out)     :: n
        logical :: r
        character(len=12) :: num
        complex(8) :: w
        n = 0
        w = cartesian_value(z)
        r = w%im == 0 .and. w%re >= 1 .and. w%re <= MAT_MAX_DIM
        if (r) r = w%re == aint(w%re)
        if (r) then
            n = int(w%re)
        else
            write(num,'(i0)') MAT_MAX_DIM
            call report_error(command//' ??? needs a whole size from 1 to '//trim(num))
        end if
    end function matrix_size

    ! The row or column that a value names: a whole number from 1 to limit
    module function element_index(z, limit, command, n) result(r)
        type(rpn_t), intent(in)  :: z
        integer, intent(in)      :: limit
        character(*), intent(in) :: command
        integer, intent(out)     :: n
        logical :: r
        complex(8) :: w
        n = 0
        r = .not. z%is_matrix()
        if (r) then
            w = cartesian_value(z)
            r = w%im == 0 .and. w%re >= 1 .and. w%re <= limit
            if (r) r = w%re == aint(w%re)
        end if
        if (r) then
            n = int(w%re)
        else
            call report_error(command//' ??? no such element')
        end if
    end function element_index

    ! Arithmetic with a matrix among its two operands: `done` is false when
    ! there is none (or too few operands), and the command goes on as it
    ! does for numbers. y is the matrix typed first, so `A B *` is A B.
    ! `op` is the operation whatever the command was spelt as ('r' the
    ! root, ^/x).
    module function matrix_binary(op, command) result(done)
        character(1), intent(in) :: op
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs, ys, rs
        complex(8), allocatable :: a(:,:), b(:,:), c(:,:)
        complex(8) :: s
        character(len=:), allocatable :: reason
        logical :: x_mat, y_mat

        done = .false.
        if (stack%get_size() < 2) return
        xs = stack%peek(1)
        ys = stack%peek(2)
        x_mat = xs%is_matrix()
        y_mat = ys%is_matrix()
        if (.not. (x_mat .or. y_mat)) return
        done = .true.

        a = ys%get_matrix()
        b = xs%get_matrix()
        work: block
            if (x_mat .and. y_mat) then
                select case (op)
                case ('+', '-')
                    if (any(shape(a) /= shape(b))) then
                        reason = 'matrices differ in shape'
                    else if (op == '+') then
                        c = a + b
                    else
                        c = a - b
                    end if
                case ('*')
                    if (size(a, 2) /= size(b, 1)) then
                        reason = 'columns of y differ from rows of x'
                    else
                        c = matmul(a, b)
                    end if
                case ('/')
                    ! B A / is the X with A X = B, or the nearest to it
                    if (size(a, 1) /= size(b, 1)) then
                        reason = 'rows of y differ from rows of x'
                    else
                        call solve_or_fit(b, a, c, reason)
                    end if
                case default
                    reason = 'not for a matrix'
                end select
                exit work
            end if

            ! a number and a matrix
            if (y_mat) then
                s = cartesian_value(xs)
            else
                s = cartesian_value(ys)
            end if
            select case (op)
            case ('*')
                if (y_mat) then
                    c = a*s
                else
                    c = s*b
                end if
            case ('/')
                if (x_mat) then
                    ! a number over a matrix: the number times the inverse
                    call inverse_or_pinv(b, c, reason)
                    if (.not. allocated(reason)) c = s*c
                else if (s == (0.0d0, 0.0d0)) then
                    reason = 'division by zero'
                else
                    c = a/s
                end if
            case ('^')
                if (x_mat) then
                    call number_to_matrix(s, b, c, reason)
                else if (size(a, 1) /= size(a, 2)) then
                    reason = 'needs a square matrix'
                else if (.not. is_whole_power(s)) then
                    call matrix_to_power(a, s, c, reason)
                else if (s%re >= 0) then
                    c = matrix_power(a, int(s%re))
                else
                    ! a negative power is that power of the inverse
                    call inverse_or_pinv(a, c, reason)
                    if (.not. allocated(reason)) c = matrix_power(c, int(-s%re))
                end if
            case ('r')
                ! the root of a matrix is its power 1/x
                if (x_mat) then
                    reason = 'not for a matrix'
                else if (size(a, 1) /= size(a, 2)) then
                    reason = 'needs a square matrix'
                else if (s == (0.0d0, 0.0d0)) then
                    reason = 'division by zero'
                else
                    call matrix_to_power(a, 1/s, c, reason)
                end if
            case default
                reason = 'needs two matrices'
            end select
        end block work

        if (allocated(reason)) then
            call report_error(command//' ??? '//reason)
            return
        end if
        xs = stack%pop()
        call rs%set_matrix(c)
        call stack%set(rs)
    end function matrix_binary

    ! The power a matrix can be raised to: a whole number
    pure function is_whole_power(s) result(r)
        complex(8), intent(in) :: s
        logical :: r
        r = s%im == 0 .and. abs(s%re) <= huge(1)
        if (r) r = s%re == aint(s%re)
    end function is_whole_power

    ! The commands that go by the singular values of the matrix in x, which
    ! they take: sv leaves the values as a column, largest first; svd leaves
    ! U, S and V (z, y, x) with A = U S V^H and S diagonal; rank, nullity
    ! and cond leave a number; pinv leaves the pseudo-inverse. null leaves
    ! the vectors that the matrix takes to zero, as columns: those of V past
    ! the rank. A matrix with fewer rows than columns is given rows of zeros
    ! to make it square first, so that V has every column.
    module subroutine singular_values(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8), allocatable :: a(:,:), u(:,:), v(:,:), d(:,:)
        real(8), allocatable    :: s(:)
        integer :: st, i, rank, m, n

        if (.not. require_matrix(command)) return
        zs = stack%peek(1)
        a = zs%get_matrix()
        m = size(a, 1)
        n = size(a, 2)
        select case(command)
        case('svd')
            call linalg_svd(a, s, u, v, stat=st)
        case('null')
            allocate(d(max(m, n), n))
            d = 0
            d(:m,:) = a
            call linalg_svd(d, s, v=v, stat=st)
        case('pinv')
            call linalg_pinv(a, d, stat=st)
        case default
            call linalg_svd(a, s, stat=st)
        end select
        if (st == linalg_err_value) then
            call report_error(command//' ??? needs finite elements')
            return
        else if (st /= linalg_ok) then
            call report_error(command//' ??? did not converge')
            return
        end if
        rank = 0
        select case(command)
        case('rank', 'nullity', 'null')
            rank = linalg_svd_rank(s, m, n)
            if (command == 'null' .and. rank == n) then
                call report_error(command//' ??? no null space')
                return
            end if
        end select

        zs = stack%pop()
        select case(command)
        case('sv')
            call zs%set_matrix(reshape(cmplx(s, 0, 8), [size(s), 1]))
            call stack%push(zs)
        case('svd')
            allocate(d(size(s), size(s)))
            d = 0
            do i = 1, size(s)
                d(i,i) = s(i)
            end do
            call zs%set_matrix(u)
            call stack%push(zs)
            call zs%set_matrix(d)
            call stack%push(zs)
            call zs%set_matrix(v)
            call stack%push(zs)
        case('rank')
            call stack%push(cmplx(rank, 0, 8))
        case('nullity')
            call stack%push(cmplx(n - rank, 0, 8))
        case('null')
            call zs%set_matrix(settled_columns(v(:, rank+1:)))
            call stack%push(zs)
        case('cond')
            call stack%push(cmplx(linalg_svd_cond(s), 0, 8))
        case('pinv')
            call zs%set_matrix(d)
            call stack%push(zs)
        end select
    end subroutine singular_values

    ! Columns of length 1 are settled only up to a factor of size 1: each
    ! is turned so that its largest element, the first of them if several
    ! are as large, is real and positive, and the same matrix always gives
    ! the same columns.
    pure function settled_columns(v) result(r)
        complex(8), intent(in) :: v(:,:)
        complex(8) :: r(size(v, 1), size(v, 2))
        real(8), parameter :: NEAR = 1 - 1.0d-8
        integer :: j, k

        r = v
        do j = 1, size(v, 2)
            k = findloc(abs(v(:,j)) >= NEAR*maxval(abs(v(:,j))), .true., dim=1)
            if (k == 0) cycle
            if (v(k,j) == (0.0d0, 0.0d0)) cycle
            r(:,j) = v(:,j)*conjg(v(k,j))/abs(v(k,j))
            r(k,j) = cmplx(abs(v(k,j)), 0, 8)
        end do
    end function settled_columns

    ! The commands that go by the eigenvalues of the square matrix in x,
    ! which they take: ev leaves the values as a column; eig leaves V and D
    ! (y, x) with A V = V D, the columns of V the eigenvectors and D
    ! diagonal. The order is descending real part, then descending
    ! imaginary part. Under rres in real mode a matrix of real numbers
    ! whose eigenvalues are complex is refused.
    module subroutine eigen_values(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8), allocatable :: a(:,:), w(:), v(:,:), d(:,:)
        real(8), allocatable    :: ar(:,:)
        integer :: st, i

        if (.not. require_matrix(command)) return
        zs = stack%peek(1)
        a = zs%get_matrix()
        if (size(a, 1) /= size(a, 2)) then
            call report_error(command//' ??? needs a square matrix')
            return
        end if
        ! A matrix of real numbers by the real face, which returns complex
        ! eigenvalues as exact conjugate pairs and real ones as real
        if (all(a%im == 0)) then
            ar = a%re
            if (command == 'eig') then
                call linalg_eig(ar, w, v, stat=st)
            else
                call linalg_eig(ar, w, stat=st)
            end if
        else if (command == 'eig') then
            call linalg_eig(a, w, v, stat=st)
        else
            call linalg_eig(a, w, stat=st)
        end if
        if (st == linalg_err_value) then
            call report_error(command//' ??? needs finite elements')
            return
        else if (st /= linalg_ok) then
            call report_error(command//' ??? did not converge')
            return
        end if
        if (real_only() .and. all(a%im == 0)) then
            if (any(w%im /= 0)) then
                call report_error(command//' ??? complex result')
                return
            end if
        end if

        zs = stack%pop()
        if (command == 'eig') then
            allocate(d(size(w), size(w)))
            d = 0
            do i = 1, size(w)
                d(i,i) = w(i)
            end do
            call zs%set_matrix(v)
            call stack%push(zs)
            call zs%set_matrix(d)
            call stack%push(zs)
        else
            call zs%set_matrix(reshape(w, [size(w), 1]))
            call stack%push(zs)
        end if
    end subroutine eigen_values

    ! A function of a number, of the square matrix in x: `done` is false
    ! when x is not a matrix or the function is not one that a matrix has.
    ! The whole powers are products and the exponentials are the series
    ! (linalg_expm), so every square matrix has them. The roots, the
    ! logarithms and the trigonometric and hyperbolic functions are
    ! V f(D) V^-1, `action` applied to each eigenvalue, which a defective
    ! matrix has not the eigenvectors for. `action` is the function of a
    ! number, so the angle mode is honoured as it is for a number.
    module function matrix_function(action, command) result(done)
        procedure(unary_f), pointer, intent(in) :: action
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs, fs
        complex(8), allocatable :: a(:,:), c(:,:), w(:), v(:,:), vi(:,:), f(:)
        character(len=:), allocatable :: reason
        real(8) :: scale
        integer :: power, i
        logical :: is_log

        done = .false.
        if (stack%get_size() < 1) return
        xs = stack%peek(1)
        if (.not. xs%is_matrix()) return
        power  = 0
        scale  = 0
        is_log = .false.
        select case (command)
        case ('^2', 'sq')
            power = 2
        case ('^3', 'cb')
            power = 3
        case ('exp')
            scale = 1
        case ('^*2', 'alog2')
            scale = log(2.0d0)
        case ('^*10', 'alog10', 'alog')
            scale = log(10.0d0)
        case ('ln', 'log', 'log2', 'log10')
            is_log = .true.
        case ('^/2', 'sqrt', '√', '^/3', 'cbrt')
        case ('sin', 'cos', 'tan', 'sec', 'csc', 'cosec', 'cot')
        case ('asin', 'acos', 'atan', 'asec', 'acsc', 'acosec', 'acot')
        case ('sinh', 'cosh', 'tanh', 'sech', 'csch', 'cosech', 'coth')
        case ('asinh', 'acosh', 'atanh', 'asech', 'acsch', 'acosech', 'acoth')
        case default
            return
        end select
        done = .true.

        a = xs%get_matrix()
        work: block
            if (size(a, 1) /= size(a, 2)) then
                reason = 'needs a square matrix'
                exit work
            end if
            if (power > 0) then
                c = matrix_power(a, power)
                exit work
            end if
            if (scale > 0) then
                call matrix_exp(cmplx(scale, 0, 8)*a, c, reason)
                exit work
            end if
            call matrix_spectrum(a, w, v, vi, reason)
            if (allocated(reason)) exit work
            if (is_log) then
                if (any(negligible(w))) then
                    reason = 'singular matrix'
                    exit work
                end if
            end if
            allocate(f(size(w)))
            do i = 1, size(w)
                call fs%set_value(w(i))
                fs   = action(fs)
                f(i) = fs%get_value()
            end do
            ! A pole (tan 90, cot 0) gives an infinity or a NaN
            if (.not. all(abs(f%re) <= huge(1.0d0) .and. abs(f%im) <= huge(1.0d0))) then
                reason = 'not finite at an eigenvalue'
                exit work
            end if
            call matrix_from_spectrum(all(a%im == 0), w, f, v, vi, c, reason)
        end block work

        if (allocated(reason)) then
            call report_error(command//' ??? '//reason)
            return
        end if
        call xs%set_matrix(c)
        call stack%set(xs)
    end function matrix_function

    ! A square matrix to a power that is not a whole number, as
    ! V D^s V^-1.
    subroutine matrix_to_power(a, s, c, reason)
        complex(8), intent(in) :: a(:,:), s
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        complex(8), allocatable :: w(:), v(:,:), vi(:,:), f(:)
        logical, allocatable :: zero(:)
        integer :: i

        call matrix_spectrum(a, w, v, vi, reason)
        if (allocated(reason)) return
        zero = negligible(w)
        if (any(zero)) then
            if (s%re <= 0) then
                reason = 'singular matrix'
                return
            end if
        end if
        allocate(f(size(w)))
        do i = 1, size(w)
            if (zero(i)) then
                f(i) = 0
            else if (w(i)%im == 0 .and. w(i)%re > 0 .and. s%im == 0) then
                f(i) = cmplx(w(i)%re**s%re, 0, 8)
            else
                f(i) = w(i)**s
            end if
        end do
        call matrix_from_spectrum(all(a%im == 0) .and. s%im == 0, w, f, v, vi, c, reason)
    end subroutine matrix_to_power

    ! A number to the power of a square matrix: s^A = exp(A ln s)
    subroutine number_to_matrix(s, a, c, reason)
        complex(8), intent(in) :: s, a(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason

        if (size(a, 1) /= size(a, 2)) then
            reason = 'needs a square matrix'
        else if (s == (0.0d0, 0.0d0)) then
            reason = 'needs a number that is not zero'
        else if (s%im == 0 .and. s%re > 0) then
            call matrix_exp(cmplx(log(s%re), 0, 8)*a, c, reason)
        else if (s%im == 0 .and. all(a%im == 0) .and. real_only()) then
            reason = 'complex result'
        else
            call matrix_exp(log(s)*a, c, reason)
        end if
    end subroutine number_to_matrix

    ! The exponential of a square matrix; a matrix of real numbers by the
    ! real face, so that its exponential is real exactly.
    subroutine matrix_exp(a, c, reason)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        real(8), allocatable :: ar(:,:), cr(:,:)
        integer :: st

        if (all(a%im == 0)) then
            ar = a%re
            call linalg_expm(ar, cr, stat=st)
            if (st == linalg_ok) c = cmplx(cr, 0, 8)
        else
            call linalg_expm(a, c, stat=st)
        end if
        select case (st)
        case (linalg_ok)
        case (linalg_err_value)
            reason = 'needs finite elements'
        case default
            reason = 'overflow'
        end select
    end subroutine matrix_exp

    ! The eigenvalues w and eigenvectors V of a square matrix, with the
    ! inverse of V, for a function of the matrix. A Hermitian matrix has
    ! orthonormal vectors and V^-1 = V^H. Any other may be defective, or
    ! so near it that V f(D) V^-1 would lose the answer: it is refused when
    ! the condition of V is over DEFECT_COND.
    subroutine matrix_spectrum(a, w, v, vi, reason)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: w(:), v(:,:), vi(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        real(8), parameter   :: DEFECT_COND = 1.0d6
        real(8), allocatable :: ar(:,:), wr(:), vr(:,:), s(:)
        logical :: is_real, hermitian, singular
        integer :: st

        is_real   = all(a%im == 0)
        hermitian = all(a == conjg(transpose(a)))
        if (is_real) ar = a%re
        if (hermitian) then
            if (is_real) then
                call linalg_eigh(ar, wr, vr, stat=st)
                if (st == linalg_ok) v = cmplx(vr, 0, 8)
            else
                call linalg_eigh(a, wr, v, stat=st)
            end if
            if (st == linalg_ok) then
                w  = cmplx(wr, 0, 8)
                vi = conjg(transpose(v))
            end if
        else if (is_real) then
            call linalg_eig(ar, w, v, stat=st)
        else
            call linalg_eig(a, w, v, stat=st)
        end if
        if (st == linalg_err_value) then
            reason = 'needs finite elements'
        else if (st /= linalg_ok) then
            reason = 'did not converge'
        end if
        if (allocated(reason) .or. hermitian) return

        call linalg_svd(v, s, stat=st)
        singular = st /= linalg_ok
        if (.not. singular) singular = .not. linalg_svd_cond(s) <= DEFECT_COND
        if (.not. singular) call matrix_inverse(v, vi, singular)
        if (singular) reason = 'defective matrix'
    end subroutine matrix_spectrum

    ! V f(D) V^-1. A matrix of real numbers has a real function of itself
    ! when f is real at each real eigenvalue, the complex ones being
    ! conjugate pairs: the imaginary parts are then rounding and go.
    ! Otherwise the result is complex, which rres refuses in real mode.
    ! A part no larger than the rounding of the sum that made it is made
    ! zero. The measure is taken element by element: each term of the sum
    ! may be wrong by rounding in V and V^-1, except where they are zero
    ! exactly, so a small element of a diagonal matrix is kept beside a
    ! large one.
    subroutine matrix_from_spectrum(was_real, w, f, v, vi, c, reason)
        logical, intent(in)    :: was_real
        complex(8), intent(in) :: w(:), f(:), v(:,:), vi(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason

        real(8), allocatable :: p(:,:), q(:,:), small(:,:)

        c = matmul(v*spread(f, 1, size(f)), vi)
        p = merge(maxval(abs(v)),  0.0d0, v  /= (0.0d0, 0.0d0))
        q = merge(maxval(abs(vi)), 0.0d0, vi /= (0.0d0, 0.0d0))
        small = 16*epsilon(1.0d0)*matmul(p*spread(abs(f), 1, size(f)), q)
        where (abs(c%re) <= small) c%re = 0
        where (abs(c%im) <= small) c%im = 0
        if (.not. was_real) return
        if (all(f%im == 0 .or. w%im /= 0)) then
            c = cmplx(c%re, 0, 8)
        else if (real_only()) then
            reason = 'complex result'
        end if
    end subroutine matrix_from_spectrum

    ! The eigenvalues that are zero beside the largest
    pure function negligible(w) result(r)
        complex(8), intent(in) :: w(:)
        logical :: r(size(w))
        r = abs(w) <= size(w)*epsilon(1.0d0)*maxval(abs(w))
    end function negligible

    ! A command of one operand that is a matrix: `done` is false when x is
    ! not one. '-' negates it, '_' conjugates it, 'H' is its Hermitian
    ! conjugate and '/' inverts it.
    module function matrix_unary(op, command) result(done)
        character(1), intent(in) :: op
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs
        complex(8), allocatable :: c(:,:)
        character(len=:), allocatable :: reason

        done = .false.
        if (stack%get_size() < 1) return
        xs = stack%peek(1)
        if (.not. xs%is_matrix()) return
        done = .true.
        select case (op)
        case ('-')
            call xs%set_matrix(-xs%get_matrix())
        case ('_')
            call xs%set_matrix(conjg(xs%get_matrix()))
        case ('H')
            call xs%set_matrix(conjg(transpose(xs%get_matrix())))
        case ('/')
            call inverse_or_pinv(xs%get_matrix(), c, reason)
            if (allocated(reason)) then
                call report_error(command//' ??? '//reason)
                return
            end if
            call xs%set_matrix(c)
        case default
            call report_error(command//' ??? not for a matrix')
            return
        end select
        call stack%set(xs)
    end function matrix_unary

    ! The X with A X = B. A square matrix that has an inverse by
    ! elimination; one that has none, or is not square, by its
    ! pseudo-inverse: the X for which A X is nearest B, and of those the
    ! smallest. `reason` is set when there is no answer to give.
    subroutine solve_or_fit(a, b, x, reason)
        complex(8), intent(in) :: a(:,:), b(:,:)
        complex(8), allocatable, intent(out) :: x(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        complex(8), allocatable :: p(:,:)
        logical :: singular

        singular = size(a, 1) /= size(a, 2)
        if (.not. singular) call matrix_solve(a, b, x, singular)
        if (.not. singular) return
        call inverse_or_pinv(a, p, reason, pinv_only=.true.)
        if (.not. allocated(reason)) x = matmul(p, b)
    end subroutine solve_or_fit

    ! The inverse of a square matrix that has one, and the pseudo-inverse
    ! of any other.
    subroutine inverse_or_pinv(a, x, reason, pinv_only)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: x(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        logical, intent(in), optional :: pinv_only
        logical :: singular
        integer :: st

        singular = size(a, 1) /= size(a, 2)
        if (present(pinv_only)) singular = singular .or. pinv_only
        if (.not. singular) call matrix_inverse(a, x, singular)
        if (.not. singular) return
        call linalg_pinv(a, x, stat=st)
        if (st == linalg_err_value) then
            reason = 'needs finite elements'
        else if (st /= linalg_ok) then
            reason = 'did not converge'
        end if
    end subroutine inverse_or_pinv

    pure module function identity(n) result(a)
        integer, intent(in) :: n
        complex(8) :: a(n,n)
        integer :: i
        a = 0
        do concurrent (i = 1:n)
            a(i,i) = 1
        end do
    end function identity

    ! '[' opens a matrix: [ [1 2] [3 4] ] row by row, or [ 1 2 3 ] for a
    ! single row
    module subroutine matrix_begin()
        in_sequence = 1
        mat_entry   = .true.
        mat_in_row  = .false.
        mat_flat    = .false.
        mat_nrows   = 0
        mat_ncols   = 0
        mat_count   = 0
        mat_n       = 0
        mat_skip    = 0
        if (.not. allocated(mat_buf)) allocate(mat_buf(16))
    end subroutine matrix_begin

    ! One token of a matrix being entered. After a mistake the matrix is
    ! given up, and what is left of it is passed over as far as the bracket
    ! that would have closed it. `taken` is false for a token that ends the
    ! entry and must still be obeyed ('=' and 'q').
    module subroutine matrix_token(command, taken)
        character(*), intent(in) :: command
        logical, intent(out)     :: taken
        complex(8)  :: z

        taken = .true.
        select case (command)
        case ('=', 'q', 'quit')
            if (mat_skip == 0) call report_error(command//' ??? matrix not closed')
            call matrix_entry_over()
            taken = .false.
            return
        end select

        if (mat_skip > 0) then
            mat_skip = mat_skip + bracket_step(command)
            if (mat_skip == 0) call matrix_entry_over()
            return
        end if

        if (mat_in_row) then
            select case (command)
            case (']')
                if (mat_count == 0) then
                    call matrix_abandoned('] ??? empty row')
                else if (mat_nrows > 0 .and. mat_count /= mat_ncols) then
                    call matrix_abandoned('] ??? ragged matrix')
                else
                    mat_ncols  = mat_count
                    mat_nrows  = mat_nrows + 1
                    mat_in_row = .false.
                end if
                ! The bracket that closes a single row closes the matrix
                if (mat_entry .and. mat_flat .and. .not. mat_in_row) call matrix_finish()
            case ('[')
                call matrix_abandoned('[ ??? inside a row')
            case default
                if (mat_count == MAT_MAX_DIM) then
                    call matrix_abandoned(command//' ??? more than '//max_dim_text()//' columns')
                else if (read_element(command, z)) then
                    call keep_element(z)
                else
                    call matrix_abandoned(command//' ??? not a number')
                end if
            end select
        else
            select case (command)
            case ('[')
                if (mat_nrows == MAT_MAX_DIM) then
                    call matrix_abandoned('[ ??? more than '//max_dim_text()//' rows')
                else
                    mat_in_row = .true.
                    mat_count  = 0
                end if
            case (']')
                if (mat_nrows == 0) then
                    call matrix_abandoned('] ??? empty matrix')
                else
                    call matrix_finish()
                end if
            case default
                if (mat_nrows > 0) then
                    call matrix_abandoned(command//' ??? outside a row')
                else if (read_element(command, z)) then
                    ! An element straight after the opening bracket: one row
                    mat_flat   = .true.
                    mat_in_row = .true.
                    call keep_element(z)
                else
                    call matrix_abandoned(command//' ??? not a number')
                end if
            end select
        end if
    end subroutine matrix_token

    ! The closing bracket: the matrix goes on the stack
    subroutine matrix_finish()
        type(rpn_t) :: m
        ! Kept row after row: the transpose of how reshape fills
        call m%set_matrix(transpose(reshape(mat_buf(1:mat_n), [mat_ncols, mat_nrows])))
        call stack%push(m)
        call matrix_entry_over()
    end subroutine matrix_finish

    ! MAT_MAX_DIM as text, for a message
    function max_dim_text() result(s)
        character(len=:), allocatable :: s
        character(len=12) :: num
        write(num,'(i0)') MAT_MAX_DIM
        s = trim(num)
    end function max_dim_text

    subroutine keep_element(z)
        complex(8), intent(in)  :: z
        complex(8), allocatable :: bigger(:)
        if (mat_n == size(mat_buf)) then
            allocate(bigger(2*mat_n))
            bigger(1:mat_n) = mat_buf
            call move_alloc(bigger, mat_buf)
        end if
        mat_n = mat_n + 1
        mat_buf(mat_n) = z
        mat_count = mat_count + 1
    end subroutine keep_element

    ! +1 for a token that opens a bracket or a brace, -1 for one that closes
    pure integer function bracket_step(token) result(step)
        character(*), intent(in) :: token
        step = 0
        if (len(token) == 0) return
        if (scan(token(1:1), '[{') > 0) step = 1
        if (scan(token(1:1), ']}') > 0) step = -1
    end function bracket_step

    ! A mistake: report it and pass over the rest. The brackets open are
    ! the matrix's own and, between a row's own brackets, the row's; a
    ! bracket that was the mistake counts as well.
    subroutine matrix_abandoned(reason)
        character(*), intent(in) :: reason
        mat_skip = merge(2, 1, mat_in_row .and. .not. mat_flat) + bracket_step(reason)
        call report_error(reason)
        if (mat_skip == 0) call matrix_entry_over()
    end subroutine matrix_abandoned

    module subroutine matrix_entry_over()
        mat_entry   = .false.
        mat_flat    = .false.
        mat_skip    = 0
        in_sequence = 0
    end subroutine matrix_entry_over

    ! An element of a matrix as typed: a number, a constant or any
    ! cartesian form of a complex number
    function read_element(text, z) result(ok)
        character(*), intent(in) :: text
        complex(8), intent(out)  :: z
        logical :: ok
        logical :: is_cart

        ok = read_value(text, z, is_cart)
        if (ok) ok = is_cart
    end function read_element

end submodule calc_matrix_sm
