! Implementations of the pure elementary-maths kernels.
!
! Every right-hand side here is lifted verbatim from the corresponding _fr
! function in rpn_stack_sm so that the extraction is behaviour-preserving;
! the _fr functions now delegate here, giving a single source of truth for
! each formula. real64 is host-associated from the parent module.
submodule (hp_maths) hp_maths_sm
    implicit none

    ! Largest whole exponent c_pow raises by multiplication
    real(real64), parameter :: max_int_power = 1024

contains

    ! --- powers / roots ---

    pure module function c_sqrt(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = sqrt(z)
    end function c_sqrt

    pure module function c_cbrt(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = z ** (1.0d0/3)
    end function c_cbrt

    pure module function c_pow(z, x) result(w)
        complex(real64), intent(in) :: z
        real(real64), intent(in)    :: x
        complex(real64)             :: w
        if (is_whole(x) .and. abs(x) <= max_int_power) then
            w = z ** nint(x)
        else
            w = z ** x
        end if
    end function c_pow

    ! --- sign / parts ---

    pure module function c_conj(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = conjg(z)
    end function c_conj

    pure module function c_negate(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = -z
    end function c_negate

    pure module function c_swap_reim(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = cmplx(aimag(z), real(z, real64), real64)
    end function c_swap_reim

    ! --- trigonometric (radians) ---

    pure module function c_sin(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = sin(z)
    end function c_sin

    pure module function c_cos(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = cos(z)
    end function c_cos

    pure module function c_tan(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = tan(z)
    end function c_tan

    pure module function c_asin(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = asin(z)
    end function c_asin

    pure module function c_acos(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = acos(z)
    end function c_acos

    pure module function c_atan(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = atan(z)
    end function c_atan

    pure module function c_sec(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/cos(z)
    end function c_sec

    pure module function c_csc(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/sin(z)
    end function c_csc

    pure module function c_cot(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/tan(z)
    end function c_cot

    pure module function c_asec(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = acos(1/z)
    end function c_asec

    pure module function c_acsc(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = asin(1/z)
    end function c_acsc

    pure module function c_acot(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = atan(1/z)
    end function c_acot

    ! --- hyperbolic ---

    pure module function c_sinh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = sinh(z)
    end function c_sinh

    pure module function c_cosh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = cosh(z)
    end function c_cosh

    pure module function c_tanh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = tanh(z)
    end function c_tanh

    pure module function c_asinh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = asinh(z)
    end function c_asinh

    pure module function c_acosh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = acosh(z)
    end function c_acosh

    pure module function c_atanh(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = atanh(z)
    end function c_atanh

    pure module function c_sech(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/cosh(z)
    end function c_sech

    pure module function c_csch(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/sinh(z)
    end function c_csch

    pure module function c_coth(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 1/tanh(z)
    end function c_coth

    pure module function c_asech(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = acosh(1/z)
    end function c_asech

    pure module function c_acsch(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = asinh(1/z)
    end function c_acsch

    pure module function c_acoth(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = atanh(1/z)
    end function c_acoth

    ! --- exponential / logarithmic ---

    pure module function c_exp(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = exp(z)
    end function c_exp

    pure module function c_exp2(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 2 ** z
    end function c_exp2

    pure module function c_exp10(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = 10 ** z
    end function c_exp10

    pure module function c_ln(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = log(z)
    end function c_ln

    pure module function c_log2(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = log(z) / log(2.0d0)
    end function c_log2

    pure module function c_log10(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = log(z) / log(10.0d0)
    end function c_log10

    ! --- real-only kernels ---

    ! Real (sign-preserving) cube root; the principal complex branch is c_cbrt
    pure module function r_cbrt(x) result(y)
        real(real64), intent(in) :: x
        real(real64)             :: y
        y = sign(abs(x)**(1.0d0/3), x)
    end function r_cbrt

    pure module function r_root(x, n) result(y)
        real(real64), intent(in) :: x, n
        real(real64)             :: y
        if (x < 0 .and. is_whole(n) .and. abs(mod(n, 2.0d0)) == 1) then
            y = -(abs(x) ** (1.0d0/n))
        else
            y = x ** (1.0d0/n)
        end if
    end function r_root

    pure module function r_hypot(x, y) result(h)
        real(real64), intent(in) :: x, y
        real(real64)             :: h
        h = hypot(x, y)
    end function r_hypot

    pure module function r_gamma(x) result(g)
        real(real64), intent(in) :: x
        real(real64)             :: g
        g = gamma(x)
    end function r_gamma

    pure module function r_factorial(x) result(f)
        real(real64), intent(in) :: x
        real(real64)             :: f
        if (x == 0) then
            f = 1
        else
            f = gamma(x + 1)
        end if
    end function r_factorial

    ! Combinations. Whole-number arguments are computed as a running ratio:
    ! after step i the value is C(n-k+i, i), itself a binomial coefficient,
    ! so intermediates never exceed result*n -- no factorial overflow. The
    ! symmetric partner min(r, n-r) shortens the loop.
    pure module function r_ncr(n, r) result(c)
        real(real64), intent(in) :: n, r
        real(real64)             :: c
        integer :: i, k
        whole: if (is_whole(n) .and. is_whole(r)) then
            if (r > n) then
                c = 0
                exit whole
            end if
            k = nint(min(r, n - r))
            c = 1
            do i = 1, k
                c = (c * (n - k + i)) / i
            end do
        else whole
            c = r_factorial(n) / (r_factorial(r) * r_factorial(n - r))
        end if whole
    end function r_ncr

    ! Permutations. Whole-number arguments use the falling factorial
    ! n(n-1)...(n-r+1); intermediates grow monotonically to the result, so
    ! nothing overflows unless the result itself does.
    pure module function r_npr(n, r) result(p)
        real(real64), intent(in) :: n, r
        real(real64)             :: p
        integer :: i
        if (is_whole(n) .and. is_whole(r)) then
            p = 1
            do i = 0, nint(r) - 1
                p = p * (n - i)
            end do
        else
            p = r_factorial(n) / r_factorial(n - r)
        end if
    end function r_npr

    pure module function r_atan2(y, x) result(a)
        real(real64), intent(in) :: y, x
        real(real64)             :: a
        a = atan2(y, x)
    end function r_atan2

    pure module function r_cov(x, y) result(c)
        real(real64), intent(in) :: x(:), y(:)
        real(real64)             :: c
        associate (n => size(x))
            c = sum((x - sum(x)/n) * (y - sum(y)/n)) / n
        end associate
    end function r_cov

    pure function is_whole(x) result(r)
        real(real64), intent(in) :: x
        logical :: r
        r = (x == aint(x))
    end function is_whole

end submodule hp_maths_sm
