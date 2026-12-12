! Pure elementary-maths kernels for the HP calculator (Phase 1, Layer 1).
!
! Each kernel is a pure function of value over complex(8) / real(8) only:
! no stack, no I/O, no angle/display/complex mode state, no engine state.
! Angle-unit scaling (degrees/radians), the polar/cartesian rpn_t
! representation, the multiple-roots table and Newton-Raphson all stay in
! the glue layer (rpn_stack_sm) -- they are not pure functions of value and
! so deliberately do not appear here.
!
! Naming: c_* take and return complex(8); r_* are real-only operations.
module hp_maths
    use iso_fortran_env, only: real64
    implicit none
    private

    ! Complex unary kernels
    public :: c_sqrt, c_cbrt, c_pow, c_pow_c, c_conj, c_negate, c_swap_reim
    public :: c_sin,  c_cos,  c_tan,  c_asin,  c_acos,  c_atan
    public :: c_sec,  c_csc,  c_cot,  c_asec,  c_acsc,  c_acot
    public :: c_sinh, c_cosh, c_tanh, c_asinh, c_acosh, c_atanh
    public :: c_sech, c_csch, c_coth, c_asech, c_acsch, c_acoth
    public :: c_exp,  c_exp2, c_exp10, c_ln,   c_log2,  c_log10
    ! Real-only kernels
    public :: r_cbrt, r_root, r_hypot, r_gamma, c_gamma, r_factorial, r_ncr, r_npr, r_atan2
    ! Statistics
    public :: r_cov
    ! Decimal rounding
    public :: r_decimal_clean, r_decimal_round, r_decimal_sig, r_decimal_exponent

    interface
        ! --- powers / roots ---
        pure module function c_sqrt(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_sqrt
        pure module function c_cbrt(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_cbrt
        ! z**x; a whole x multiplies (exact for small powers), any other x
        ! goes through the complex logarithm
        pure module function c_pow(z, x) result(w)
            complex(real64), intent(in) :: z
            real(real64), intent(in)    :: x
            complex(real64)             :: w
        end function c_pow
        ! z**w for a complex exponent: exp(w ln z), the principal value.
        ! 0**w is 0 when the real part of w is positive and has no value
        ! (an Infinity, which the calculator refuses) otherwise.
        pure module function c_pow_c(z, w) result(r)
            complex(real64), intent(in) :: z, w
            complex(real64)             :: r
        end function c_pow_c

        ! --- sign / parts ---
        pure module function c_conj(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_conj
        pure module function c_negate(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_negate
        pure module function c_swap_reim(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_swap_reim

        ! --- trigonometric (radians: any angle-unit scaling is the caller's job) ---
        pure module function c_sin(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_sin
        pure module function c_cos(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_cos
        pure module function c_tan(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_tan
        pure module function c_asin(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_asin
        pure module function c_acos(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acos
        pure module function c_atan(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_atan
        pure module function c_sec(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_sec
        pure module function c_csc(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_csc
        pure module function c_cot(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_cot
        pure module function c_asec(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_asec
        pure module function c_acsc(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acsc
        pure module function c_acot(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acot

        ! --- hyperbolic ---
        pure module function c_sinh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_sinh
        pure module function c_cosh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_cosh
        pure module function c_tanh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_tanh
        pure module function c_asinh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_asinh
        pure module function c_acosh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acosh
        pure module function c_atanh(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_atanh
        pure module function c_sech(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_sech
        pure module function c_csch(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_csch
        pure module function c_coth(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_coth
        pure module function c_asech(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_asech
        pure module function c_acsch(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acsch
        pure module function c_acoth(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_acoth

        ! --- exponential / logarithmic ---
        pure module function c_exp(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_exp
        pure module function c_exp2(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_exp2
        pure module function c_exp10(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_exp10
        pure module function c_ln(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_ln
        pure module function c_log2(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_log2
        pure module function c_log10(z) result(w)
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function c_log10

        ! --- real-only kernels ---
        pure module function r_cbrt(x) result(y)
            real(real64), intent(in) :: x
            real(real64)             :: y
        end function r_cbrt
        ! Real n-th root: an odd whole n gives a negative x its real root
        pure module function r_root(x, n) result(y)
            real(real64), intent(in) :: x, n
            real(real64)             :: y
        end function r_root
        pure module function r_hypot(x, y) result(h)
            real(real64), intent(in) :: x, y
            real(real64)             :: h
        end function r_hypot
        pure module function r_gamma(x) result(g)
            real(real64), intent(in) :: x
            real(real64)             :: g
        end function r_gamma
        pure module function c_gamma(z) result(g)
            complex(real64), intent(in) :: z
            complex(real64)             :: g
        end function c_gamma
        pure module function r_factorial(x) result(f)
            real(real64), intent(in) :: x
            real(real64)             :: f
        end function r_factorial
        pure module function r_ncr(n, r) result(c)
            real(real64), intent(in) :: n, r
            real(real64)             :: c
        end function r_ncr
        pure module function r_npr(n, r) result(p)
            real(real64), intent(in) :: n, r
            real(real64)             :: p
        end function r_npr
        pure module function r_atan2(y, x) result(a)
            real(real64), intent(in) :: y, x
            real(real64)             :: a
        end function r_atan2

        ! --- statistics ---
        ! Population covariance, two-pass (the means first) so that data far
        ! from zero does not cancel; r_cov(x,x) is the variance
        pure module function r_cov(x, y) result(c)
            real(real64), intent(in) :: x(:), y(:)
            real(real64)             :: c
        end function r_cov

        ! --- decimal rounding ---
        ! A double carries 15 decimal digits; these round on those digits,
        ! not on the binary value behind them, so that 1.005 to two places
        ! is 1.01. Ties go away from zero. The digits are found by an
        ! internal write, the only I/O in this module.

        ! x to 15 significant digits
        elemental module function r_decimal_clean(x) result(r)
            real(real64), intent(in) :: x
            real(real64)             :: r
        end function r_decimal_clean
        ! x to `places` decimal places
        elemental module function r_decimal_round(x, places) result(r)
            real(real64), intent(in) :: x
            integer,      intent(in) :: places
            real(real64)             :: r
        end function r_decimal_round
        ! x to `nsig` significant digits (1 to 15)
        elemental module function r_decimal_sig(x, nsig) result(r)
            real(real64), intent(in) :: x
            integer,      intent(in) :: nsig
            real(real64)             :: r
        end function r_decimal_sig
        ! The decimal exponent of the first of x's 15 digits; 0 for zero
        elemental module function r_decimal_exponent(x) result(e)
            real(real64), intent(in) :: x
            integer                  :: e
        end function r_decimal_exponent
    end interface

end module hp_maths
