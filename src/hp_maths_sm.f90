! Implementations of the pure elementary-maths kernels.
!
! Every right-hand side here is lifted verbatim from the corresponding _fr
! function in rpn_stack_sm so that the extraction is behaviour-preserving;
! the _fr functions now delegate here, giving a single source of truth for
! each formula. real64 is host-associated from the parent module.
submodule (hp_maths) hp_maths_sm
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_positive_inf
    implicit none

    ! Largest whole exponent c_pow raises by multiplication
    real(real64), parameter :: max_int_power = 1024

    ! Powers of ten are exact doubles up to this exponent
    integer, parameter :: exact_ten = 22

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

    pure module function c_pow_c(z, w) result(r)
        complex(real64), intent(in) :: z, w
        complex(real64)             :: r
        if (z /= 0) then
            r = exp(w * log(z))
        else if (w%re > 0) then
            r = 0
        else
            r = cmplx(ieee_value(1.0_real64, ieee_positive_inf), 0, real64)
        end if
    end function c_pow_c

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

    ! 1/w where w may have overflowed: cosh(1000) in complex arithmetic is
    ! an infinity with, from Inf*0, a NaN beside it, and its reciprocal is 0
    pure function reciprocal(w) result(r)
        complex(real64), intent(in) :: w
        complex(real64)             :: r
        if (abs(w%re) > huge(w%re) .or. abs(w%im) > huge(w%im)) then
            r = 0
        else
            r = 1/w
        end if
    end function reciprocal

    pure module function c_sec(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = reciprocal(cos(z))
    end function c_sec

    pure module function c_csc(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = reciprocal(sin(z))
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
        if (z == 0) then
            w = 2*atan(1.0_real64)
        else
            w = atan(1/z)
        end if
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
        w = reciprocal(cosh(z))
    end function c_sech

    pure module function c_csch(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = reciprocal(sinh(z))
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
        if (z%im /= 0) then
            w = 10 ** z
        else if (is_whole(z%re) .and. abs(z%re) <= exact_ten) then
            ! exact, where the complex power need not be
            w = cmplx(scaled(1.0_real64, nint(z%re)), 0, real64)
        else
            w = cmplx(10.0_real64 ** z%re, 0, real64)
        end if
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

    ! A real, positive operand goes to the real log10, and a power of ten
    ! gives its whole exponent exactly: log(z)/log(10) left 1000 log one
    ! unit below 3, and then int, floor and x=y were wrong
    pure module function c_log10(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        real(real64) :: l
        if (z%im == 0 .and. z%re > 0) then
            l = log10(z%re)
            if (abs(l) <= exact_ten) then
                if (scaled(1.0_real64, nint(l)) == z%re) l = anint(l)
            end if
            w = cmplx(l, 0, real64)
        else
            w = log(z) / log(10.0d0)
        end if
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

    ! The gamma function of a complex number, by the Lanczos approximation
    ! (g = 7, nine terms: about 15 figures) for a real part of 1/2 or more,
    ! and by the reflection gamma(z) gamma(1-z) = pi / sin(pi z) below it.
    pure module function c_gamma(z) result(g)
        complex(real64), intent(in) :: z
        complex(real64)             :: g
        real(real64), parameter :: pi = 3.14159265358979323846_real64
        real(real64), parameter :: lg = 7.0_real64
        real(real64), parameter :: p(0:8) = [ &
            0.99999999999980993_real64,   676.5203681218851_real64, &
            -1259.1392167224028_real64,   771.32342877765313_real64, &
            -176.61502916214059_real64,   12.507343278686905_real64, &
            -0.13857109526572012_real64,  9.9843695780195716e-6_real64, &
            1.5056327351493116e-7_real64 ]
        complex(real64) :: w, x, t
        logical :: reflect
        integer :: i

        reflect = real(z, real64) < 0.5_real64
        w = merge(1 - z, z, reflect) - 1
        x = p(0)
        do i = 1, 8
            x = x + p(i)/(w + i)
        end do
        t = w + lg + 0.5_real64
        g = sqrt(2*pi) * t**(w + 0.5_real64) * exp(-t) * x
        if (reflect) g = pi/(sin(pi*z)*g)
    end function c_gamma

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
    ! symmetric partner min(r, n-r) shortens the loop. The count is kept as
    ! a real (an argument may be beyond the integers) and the loop stops as
    ! soon as the value has overflowed: it at least doubles at every step.
    pure module function r_ncr(n, r) result(c)
        real(real64), intent(in) :: n, r
        real(real64)             :: c
        real(real64) :: i, k
        whole: if (is_whole(n) .and. is_whole(r)) then
            if (r > n) then
                c = 0
                exit whole
            end if
            k = min(r, n - r)
            c = 1
            i = 0
            do while (i < k .and. ieee_is_finite(c))
                i = i + 1
                c = (c * (n - k + i)) / i
            end do
        else whole
            c = r_factorial(n) / (r_factorial(r) * r_factorial(n - r))
        end if whole
    end function r_ncr

    ! Permutations. Whole-number arguments use the falling factorial
    ! n(n-1)...(n-r+1); intermediates grow monotonically to the result, so
    ! nothing overflows unless the result itself does. More taken than there
    ! are gives 0, as for ncr.
    pure module function r_npr(n, r) result(p)
        real(real64), intent(in) :: n, r
        real(real64)             :: p
        real(real64) :: i
        whole: if (is_whole(n) .and. is_whole(r)) then
            if (r > n) then
                p = 0
                exit whole
            end if
            p = 1
            i = 0
            do while (i < r .and. ieee_is_finite(p))
                p = p * (n - i)
                i = i + 1
            end do
        else whole
            p = r_factorial(n) / r_factorial(n - r)
        end if whole
    end function r_npr

    pure module function r_atan2(y, x) result(a)
        real(real64), intent(in) :: y, x
        real(real64)             :: a
        a = atan2(y, x)
    end function r_atan2

    pure module function r_cov(x, y) result(c)
        real(real64), intent(in) :: x(:), y(:)
        real(real64)             :: c
        ! A constant has no covariance with anything. Its mean is not always
        ! the constant (three 0.1s), so the sum would leave a residue and a
        ! vertical line would be given a gradient.
        if (size(x) == 0) then
            c = 0
        else if (minval(x) == maxval(x) .or. minval(y) == maxval(y)) then
            c = 0
        else
            associate (n => size(x))
                c = sum((x - sum(x)/n) * (y - sum(y)/n)) / n
            end associate
        end if
    end function r_cov

    elemental module function r_decimal_clean(x) result(r)
        real(real64), intent(in) :: x
        real(real64)             :: r
        integer :: e
        call decimal_parts(x, r, e)
    end function r_decimal_clean

    elemental module function r_decimal_round(x, places) result(r)
        real(real64), intent(in) :: x
        integer,      intent(in) :: places
        real(real64)             :: r
        integer :: e
        call decimal_parts(x, r, e)
        ! Nothing to do when the 15 digits end at or before the last place
        if (r == 0 .or. .not. ieee_is_finite(r) .or. e + places >= 14) return
        r = to_units(r, places)
    end function r_decimal_round

    elemental module function r_decimal_sig(x, nsig) result(r)
        real(real64), intent(in) :: x
        integer,      intent(in) :: nsig
        real(real64)             :: r
        integer :: e
        call decimal_parts(x, r, e)
        if (r == 0 .or. .not. ieee_is_finite(r) .or. nsig >= 15) return
        r = to_units(r, nsig - 1 - e)
    end function r_decimal_sig

    elemental module function r_decimal_exponent(x) result(e)
        real(real64), intent(in) :: x
        integer                  :: e
        real(real64) :: clean
        call decimal_parts(x, clean, e)
    end function r_decimal_exponent

    ! x as 15 significant digits: their value and the decimal exponent of
    ! the first. Zero, an infinity and NaN come back as they are.
    elemental subroutine decimal_parts(x, clean, e)
        real(real64), intent(in)  :: x
        real(real64), intent(out) :: clean
        integer,      intent(out) :: e
        character(len=24) :: s
        real(real64) :: v
        integer :: ios
        clean = x
        e = 0
        if (x == 0 .or. .not. ieee_is_finite(x)) return
        write(s,'(rc,es24.14e3)') x
        read(s,'(f24.0)',iostat=ios) v
        if (ios == 0 .and. ieee_is_finite(v)) clean = v
        read(s(index(s,'E')+1:),'(i4)') e
    end subroutine decimal_parts

    ! x rounded to a whole number of units of 10**(-k), ties away from zero.
    ! The scaled value is cleaned again so that the multiplication cannot
    ! take a tie off its half. The count of units is exact; it is put back
    ! by arithmetic while 10**k is exact too, and read as text beyond that,
    ! so the result is always the double nearest the decimal.
    elemental function to_units(x, k) result(r)
        real(real64), intent(in) :: x
        integer,      intent(in) :: k
        real(real64)             :: r
        real(real64) :: t
        integer :: e
        character(len=32) :: s
        integer :: ios
        call decimal_parts(scaled(x, k), t, e)
        t = anint(t)
        if (abs(k) <= exact_ten) then
            r = scaled(t, -k)
        else
            write(s,'(f18.0,a,i0)') t, 'E', -k
            read(s,'(f32.0)',iostat=ios) r
            if (ios /= 0 .or. .not. ieee_is_finite(r)) r = x
        end if
    end function to_units

    ! x * 10**k, dividing when k is negative: powers of ten up to 22 are
    ! exact, their reciprocals are not. In two steps at the ends of the
    ! range, where 10**k alone would overflow.
    elemental function scaled(x, k) result(r)
        real(real64), intent(in) :: x
        integer,      intent(in) :: k
        real(real64)             :: r
        integer, parameter :: step = 300
        if (k > step) then
            r = x * 10.0_real64**step * 10.0_real64**(k - step)
        else if (k >= 0) then
            r = x * 10.0_real64**k
        else if (k >= -step) then
            r = x / 10.0_real64**(-k)
        else
            r = x / 10.0_real64**step / 10.0_real64**(-k - step)
        end if
    end function scaled

    pure function is_whole(x) result(r)
        real(real64), intent(in) :: x
        logical :: r
        r = (x == aint(x))
    end function is_whole

end submodule hp_maths_sm
