! Unit tests of the calculator's kernels: the elementary maths (hp_maths),
! units (hp_units), the values of the stack (rpn_stack) and Lambert W
! (hp_lambert)
program utest_numerical

    use iso_fortran_env, only: real64
    use hp_maths
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_is_nan, ieee_positive_inf, ieee_quiet_nan
    use hp_units
    use rpn_stack, only: rpn_t, function_index, function_of_matrix, apply_function, MAT_SPECTRAL, MAT_NONE
    use amap, only: amap_t
    use hp_lambert, only: lambert_w

    implicit none

    ! Test bookkeeping
    integer            :: kpass = 0, kfail = 0
    real(8), parameter :: ktol = 1.0d-9
    real(8), parameter :: pi   = 4*atan(1.0d0)

    ! Pure elementary-maths kernels (hp_maths), tested independently of the
    ! calculator.
    maths_kernels: block
        integer :: i
        write(*,'(a)') 'hp_maths pure kernels: '
        ! powers / roots
        call check_c('c_sqrt',      c_sqrt((-1.0d0,0.0d0)),     (0.0d0, 1.0d0))
        call check_c('c_cbrt',      c_cbrt((8.0d0,0.0d0)),      (2.0d0, 0.0d0))
        ! a whole exponent multiplies, so (1,1)**2 is exactly (0,2)
        call check_true('c_pow((1,1),2) exact', c_pow((1.0d0,1.0d0), 2.0d0) == (0.0d0,2.0d0))
        call check_true('c_pow((1,1),3) exact', c_pow((1.0d0,1.0d0), 3.0d0) == (-2.0d0,2.0d0))
        call check_c('c_pow(2,-3)',  c_pow((2.0d0,0.0d0), -3.0d0),  (0.125d0,0.0d0))
        call check_c('c_pow(4,0.5)', c_pow((4.0d0,0.0d0), 0.5d0),   (2.0d0,0.0d0))
        call check_c('c_pow_c i**i',   c_pow_c((0.0d0,1.0d0), (0.0d0,1.0d0)), cmplx(exp(-pi/2), 0, 8))
        call check_c('c_pow_c e**(i pi)', c_pow_c(cmplx(exp(1.0d0),0,8), cmplx(0,pi,8)), (-1.0d0,0.0d0))
        call check_c('c_pow_c 2**3',   c_pow_c((2.0d0,0.0d0), (3.0d0,0.0d0)), (8.0d0,0.0d0))
        call check_true('c_pow_c 0**(1+i)', c_pow_c((0.0d0,0.0d0), (1.0d0,1.0d0)) == 0)
        call check_true('c_pow_c 0**i',     real(c_pow_c((0.0d0,0.0d0), (0.0d0,1.0d0))) > huge(1.0d0))
        ! sign / parts
        call check_c('c_conj',      c_conj((1.0d0,2.0d0)),      (1.0d0,-2.0d0))
        call check_c('c_negate',    c_negate((1.0d0,2.0d0)),    (-1.0d0,-2.0d0))
        call check_c('c_swap_reim', c_swap_reim((1.0d0,2.0d0)), (2.0d0, 1.0d0))
        ! trigonometric (radians)
        call check_c('c_sin',  c_sin(cmplx(pi/2,0.0d0,8)),  (1.0d0,0.0d0))
        call check_c('c_cos',  c_cos((0.0d0,0.0d0)),        (1.0d0,0.0d0))
        call check_c('c_tan',  c_tan((0.0d0,0.0d0)),        (0.0d0,0.0d0))
        call check_c('c_asin', c_asin((1.0d0,0.0d0)),       cmplx(pi/2,0.0d0,8))
        call check_c('c_acos', c_acos((1.0d0,0.0d0)),       (0.0d0,0.0d0))
        call check_c('c_atan', c_atan((1.0d0,0.0d0)),       cmplx(pi/4,0.0d0,8))
        call check_c('c_sec',  c_sec(cmplx(pi/3,0.0d0,8)),  (2.0d0,0.0d0))
        call check_c('c_csc',  c_csc(cmplx(pi/6,0.0d0,8)),  (2.0d0,0.0d0))
        call check_c('c_cot',  c_cot(cmplx(pi/4,0.0d0,8)),  (1.0d0,0.0d0))
        call check_c('c_asec', c_asec((2.0d0,0.0d0)),       cmplx(pi/3,0.0d0,8))
        call check_c('c_acsc', c_acsc((2.0d0,0.0d0)),       cmplx(pi/6,0.0d0,8))
        call check_c('c_acot', c_acot((1.0d0,0.0d0)),       cmplx(pi/4,0.0d0,8))
        call check_c('c_acot 0', c_acot((0.0d0,0.0d0)),     cmplx(pi/2,0.0d0,8))
        call check_true('c_sec overflow',  c_sec((0.0d0,1000.0d0)) == 0)
        call check_true('c_csc overflow',  c_csc((0.0d0,1000.0d0)) == 0)
        ! hyperbolic
        call check_c('c_sinh', c_sinh((0.0d0,0.0d0)),       (0.0d0,0.0d0))
        call check_c('c_cosh', c_cosh((0.0d0,0.0d0)),       (1.0d0,0.0d0))
        call check_c('c_tanh', c_tanh((0.0d0,0.0d0)),       (0.0d0,0.0d0))
        call check_c('c_asinh',c_asinh((0.0d0,0.0d0)),      (0.0d0,0.0d0))
        call check_c('c_acosh',c_acosh((1.0d0,0.0d0)),      (0.0d0,0.0d0))
        call check_c('c_atanh',c_atanh((0.0d0,0.0d0)),      (0.0d0,0.0d0))
        call check_c('c_sech', c_sech((0.0d0,0.0d0)),       (1.0d0,0.0d0))
        call check_true('c_sech overflow', c_sech((1000.0d0,0.0d0)) == 0)
        call check_true('c_csch overflow', c_csch((-800.0d0,0.0d0)) == 0)
        call check_true('c_sech overflow, complex', c_sech((1000.0d0,1.0d0)) == 0)
        call check_c('c_csch', c_csch((1.0d0,0.0d0)),       cmplx(1/sinh(1.0d0),0.0d0,8))
        call check_c('c_coth', c_coth((1.0d0,0.0d0)),       cmplx(1/tanh(1.0d0),0.0d0,8))
        call check_c('c_asech',c_asech((1.0d0,0.0d0)),      (0.0d0,0.0d0))
        call check_c('c_acsch',c_acsch(cmplx(1/sinh(1.0d0),0.0d0,8)), (1.0d0,0.0d0))
        call check_c('c_acoth',c_acoth(cmplx(1/tanh(1.0d0),0.0d0,8)), (1.0d0,0.0d0))
        ! exponential / logarithmic
        call check_c('c_exp',  c_exp((0.0d0,0.0d0)),        (1.0d0,0.0d0))
        call check_c('c_exp2', c_exp2((3.0d0,0.0d0)),       (8.0d0,0.0d0))
        call check_c('c_exp10',c_exp10((2.0d0,0.0d0)),      (100.0d0,0.0d0))
        call check_c('c_ln',   c_ln((1.0d0,0.0d0)),         (0.0d0,0.0d0))
        call check_c('c_log2', c_log2((8.0d0,0.0d0)),       (3.0d0,0.0d0))
        call check_c('c_log10',c_log10((1000.0d0,0.0d0)),   (3.0d0,0.0d0))
        ! real-only kernels
        call check_r('r_cbrt',       r_cbrt(27.0d0),        3.0d0)
        call check_r('r_cbrt(-8)',   r_cbrt(-8.0d0),       -2.0d0)
        call check_r('r_root(-32,5)',r_root(-32.0d0,5.0d0), -2.0d0)
        call check_r('r_root(16,4)', r_root(16.0d0,4.0d0),   2.0d0)
        call check_r('r_root(27,3)', r_root(27.0d0,3.0d0),   3.0d0)
        ! two-pass: values near 1e8 must not cancel (one-pass gave 0)
        call check_r('r_cov var',    r_cov([1d8+1, 1d8+2, 1d8+3], [1d8+1, 1d8+2, 1d8+3]), 2.0d0/3)
        call check_r('r_cov',        r_cov([1.0d0,3.0d0,5.0d0], [2.0d0,4.0d0,6.0d0]), 8.0d0/3)
        call check_r('r_cov const',  r_cov([2.0d0,2.0d0], [1.0d0,5.0d0]), 0.0d0)
        ! exact at the powers of ten, both ways
        call check_true('c_log10 powers', all([(c_log10(cmplx(10.0d0**i, 0, 8)) == cmplx(i, 0, 8), i = 0, 22)]))
        call check_true('c_log10 1e-k',   all([(c_log10(cmplx(1/10.0d0**i, 0, 8)) == cmplx(-i, 0, 8), i = 1, 22)]))
        call check_true('c_exp10 powers', all([(c_exp10(cmplx(i, 0, 8)) == cmplx(10.0d0**i, 0, 8), i = 0, 22)]))
        call check_c('c_log10 -1000',     c_log10((-1000.0d0,0.0d0)), cmplx(3.0d0, 4*atan(1.0d0)/log(10.0d0), 8))
        call check_r('r_cov const mean',  r_cov([0.1d0,0.1d0,0.1d0], [1.0d0,2.0d0,3.0d0]), 0.0d0)
        call check_true('clean huge',     r_decimal_clean(huge(1.0d0)) == huge(1.0d0))
        call check_true('round huge',     r_decimal_round(huge(1.0d0), 2) == huge(1.0d0))

        ! Decimal rounding: on the 15 digits, ties away from zero, and the
        ! result is the double nearest the decimal (so == is the test)
        call check_true('clean 0.1+0.2',      r_decimal_clean(0.1d0 + 0.2d0) == 0.3d0)
        call check_true('clean 0.29*100',     r_decimal_clean(0.29d0*100) == 29.0d0)
        call check_true('clean keeps pi',     abs(r_decimal_clean(pi) - pi) < 1.0d-14)
        call check_true('clean 0',            r_decimal_clean(0.0d0) == 0.0d0)
        call check_true('clean infinity',     r_decimal_clean(ieee_value(1.0d0, ieee_positive_inf)) > huge(1.0d0))
        call check_true('clean nan',          ieee_is_nan(r_decimal_round(ieee_value(1.0d0, ieee_quiet_nan), 2)))
        call check_true('round 1.005',        r_decimal_round(1.005d0, 2) == 1.01d0)
        call check_true('round 2.675',        r_decimal_round(2.675d0, 2) == 2.68d0)
        call check_true('round 0.125',        r_decimal_round(0.125d0, 2) == 0.13d0)
        call check_true('round -0.125',       r_decimal_round(-0.125d0, 2) == -0.13d0)
        call check_true('round 9.995 carry',  r_decimal_round(9.995d0, 2) == 10.0d0)
        call check_true('round 2.5 to 0',     r_decimal_round(2.5d0, 0) == 3.0d0)
        call check_true('round 0.4 to 0',     r_decimal_round(0.4d0, 0) == 0.0d0)
        call check_true('round 0.004',        r_decimal_round(0.004d0, 2) == 0.0d0)
        call check_true('round 0.005',        r_decimal_round(0.005d0, 2) == 0.01d0)
        call check_true('round 3.49825',      r_decimal_round(19.99d0*17.5d0/100, 2) == 3.5d0)
        call check_true('round big unchanged',r_decimal_round(1.0d20, 2) == 1.0d20)
        call check_true('round array',        all(r_decimal_round([1.005d0, 1.004d0], 2) == [1.01d0, 1.0d0]))
        call check_true('sig 1.005e-3',       r_decimal_sig(1.005d-3, 3) == 1.01d-3)
        call check_true('sig 999.995e9',      r_decimal_sig(999.995d9, 5) == 1.0d12)
        call check_true('sig -1.25e20',       r_decimal_sig(-1.25d20, 2) == -1.3d20)
        call check_true('sig subnormal',      r_decimal_sig(nearest(0.0d0, 1.0d0), 3) > 0)
        call check_true('sig 1.5e300',        r_decimal_sig(1.55d300, 2) == 1.6d300)
        call check_i('exponent 1234.5',       r_decimal_exponent(1234.5d0), 3)
        call check_i('exponent 0.001',        r_decimal_exponent(0.001d0), -3)
        call check_i('exponent 999.9999999999999999', r_decimal_exponent(999.99999999999994d0), 3)
        call check_i('exponent 0',            r_decimal_exponent(0.0d0), 0)
        call check_r('r_hypot',      r_hypot(3.0d0,4.0d0),  5.0d0)
        call check_r('r_gamma',      r_gamma(5.0d0),        24.0d0)
        call check_c('c_gamma(5)',   c_gamma((5.0d0,0.0d0)), (24.0d0,0.0d0))
        call check_c('c_gamma(1+i)', c_gamma((1.0d0,1.0d0)), (0.49801566811835604d0,-0.15494982830181069d0))
        call check_c('c_gamma(1/2)', c_gamma((0.5d0,0.0d0))**2, (3.141592653589793d0,0.0d0))
        call check_c('c_gamma: z gamma(z)', c_gamma((-2.5d0,1.5d0))*(-2.5d0,1.5d0), c_gamma((-1.5d0,1.5d0)))
        call check_c('c_gamma: reflection', c_gamma((0.3d0,2.0d0))*c_gamma((0.7d0,-2.0d0))*sin(3.141592653589793d0*(0.3d0,2.0d0)), (3.141592653589793d0,0.0d0))
        call check_r('r_factorial',  r_factorial(5.0d0),    120.0d0)
        call check_r('r_factorial(0)',r_factorial(0.0d0),   1.0d0)
        call check_r('r_ncr',        r_ncr(5.0d0,2.0d0),    10.0d0)
        call check_r('r_ncr(sym)',   r_ncr(52.0d0,47.0d0),  2598960.0d0)
        ! beyond gamma's range (n! overflows for n > 170): the ratio loop must not
        call check_r('r_ncr(200,3)', r_ncr(200.0d0,3.0d0),  1313400.0d0)
        call check_r('r_ncr(r>n)',   r_ncr(2.0d0,5.0d0),    0.0d0)
        call check_r('r_npr',        r_npr(5.0d0,2.0d0),    20.0d0)
        call check_r('r_npr(200,3)', r_npr(200.0d0,3.0d0),  7880400.0d0)
        ! npr with more taken than there are, and counts beyond the integers:
        ! an overflow is an Infinity (which the calculator refuses), never 1
        call check_r('r_npr(r>n)',   r_npr(200.0d0,300.0d0), 0.0d0)
        call check_r('r_npr(n,n)',   r_npr(5.0d0,5.0d0),    120.0d0)
        call check_r('r_npr(n,0)',   r_npr(5.0d0,0.0d0),    1.0d0)
        call check_true('r_npr huge', r_npr(1.0d12,3.0d9) > huge(1.0d0))
        call check_true('r_ncr huge', r_ncr(1.0d12,3.0d9) > huge(1.0d0))
        call check_true('r_ncr(1e9,4e8)', r_ncr(1.0d9,4.0d8) > huge(1.0d0))
        call check_r('r_atan2',      r_atan2(1.0d0,1.0d0),  pi/4)
        write(*,'(4x,a,i0,a,i0)') 'kernels - passed: ',kpass,'  failed: ',kfail
        if (kfail > 0) error stop 'hp_maths kernel test failed'
    end block maths_kernels

    ! Imperial -> metric conversions (hp_units). Expected values are worked
    ! out here from the definitions, not read back from the unit table.
    units: block
        integer :: p0, f0
        p0 = kpass
        f0 = kfail
        write(*,'(a)') 'hp_units conversions: '
        ! every unit name once, value 1 (catches a mistyped factor or alias)
        call check_q('1in',    0.0254d0)
        call check_q('1"',     0.0254d0)
        call check_q('1ft',    0.3048d0)
        call check_q("1'",     0.3048d0)
        call check_q('1yd',    3*0.3048d0)
        call check_q('1mi',    1760*3*0.3048d0)
        call check_q('1oz',    0.45359237d0/16)
        call check_q('1lb',    0.45359237d0)
        call check_q('1st',    14*0.45359237d0)
        call check_q('1floz',  4.54609d0/160)
        call check_q('1pt',    4.54609d0/8)
        call check_q('1gal',   4.54609d0)
        call check_q('1acre',  4840*(3*0.3048d0)**2/1.0d4)
        call check_q('1degF',  (1-32)*5/9.0d0)
        call check_q('1°F',    (1-32)*5/9.0d0)
        ! the examples in reports/UNITS-DESIGN.md
        call check_q('72in',     1.8288d0)
        call check_q('5''11"',   1.8034d0)
        call check_q('5ft11in',  1.8034d0)
        call check_q('11in5ft',  1.8034d0)                ! order is not enforced
        call check_q('5''11.5"', 1.8161d0)
        call check_q('7st5lb',   103*0.45359237d0)
        call check_q('2lb3oz',   35*0.45359237d0/16)
        call check_q('26.2mi',   42164.8128d0)
        call check_q('1gal2pt',  10*4.54609d0/8)
        call check_q('2.5acre',  1.0117141056d0)
        call check_q('98.6°F',   37.0d0)
        call check_q('98.6degF', 37.0d0)
        call check_q('212degF',  100.0d0)
        call check_q('.5in',     0.0127d0)
        call check_q('5.ft',     1.524d0)
        ! sign: applies to the whole imperial quantity before conversion
        call check_q('-5ft6in', -1.6764d0)
        call check_q('+1in',     0.0254d0)
        call check_q('-40degF', -40.0d0)
        call check_q('-40°F',   -40.0d0)
        ! target labels
        call check_s('label m',  label_of('1in'),   'm')
        call check_s('label kg', label_of('1st'),   'kg')
        call check_s('label L',  label_of('1pt'),   'L')
        call check_s('label ha', label_of('1acre'), 'ha')
        call check_s('label C',  label_of('1°F'),   '°C')
        ! bad quantities, each with its reason
        call check_bad('5ft3lb',   Q_MIXED_UNITS,   'mixed units')
        call check_bad('1in2degF', Q_MIXED_UNITS,   'mixed units')
        call check_bad('1degF2°F', Q_REPEATED_UNIT, 'repeated unit')
        call check_bad('5ft6ft',   Q_REPEATED_UNIT, 'repeated unit')
        call check_bad('5''6ft',   Q_REPEATED_UNIT, 'repeated unit')
        call check_bad('5ft6xx',   Q_UNKNOWN_UNIT,  'unknown unit')
        call check_bad('5ft6',     Q_UNKNOWN_UNIT,  'unknown unit')  ! trailing bare number
        ! not quantities: left to the calculator's normal reading
        call check_bad('ft',       Q_NOT_QUANTITY,  '')
        call check_bad('5',        Q_NOT_QUANTITY,  '')
        call check_bad('1e3',      Q_NOT_QUANTITY,  '')
        call check_bad('1d3',      Q_NOT_QUANTITY,  '')
        call check_bad('5xx',      Q_NOT_QUANTITY,  '')
        call check_bad('1.2.3in',  Q_NOT_QUANTITY,  '')
        call check_bad('.',        Q_NOT_QUANTITY,  '')
        call check_bad('-',        Q_NOT_QUANTITY,  '')
        call check_bad('',         Q_NOT_QUANTITY,  '')
        call check_bad('(1,2)',    Q_NOT_QUANTITY,  '')
        ! unit names
        call check_i('is_unit(in)',    merge(1,0,is_unit('in')),   1)
        call check_i('is_unit(°F)',    merge(1,0,is_unit('°F')),   1)
        call check_i('is_unit(In)',    merge(1,0,is_unit('In')),   0)
        call check_i('is_unit(inch)',  merge(1,0,is_unit('inch')), 0)
        call check_i('is_unit(st0)',   merge(1,0,is_unit('st0')),  0)
        call check_i('is_unit()',      merge(1,0,is_unit('')),     0)
        ! command form agrees with the literal form
        call check_conv('in',   72.0d0,  '72in')
        call check_conv('''',   5.5d0,   "5.5'")
        call check_conv('st',   7.0d0,   '7st')
        call check_conv('gal',  2.0d0,   '2gal')
        call check_conv('acre', 2.5d0,   '2.5acre')
        call check_conv('degF', 98.6d0,  '98.6degF')
        call check_conv('°F',   -40.0d0, '-40°F')
        call check_i('convert_unit(xx)', convert_status('xx'), Q_UNKNOWN_UNIT)
        call check_c('convert_unit_c(in)',  convert_unit_c('in', (72.0d0,12.0d0)), &
                     (1.8288d0,0.3048d0))
        call check_c('convert_unit_c(°F)',  convert_unit_c('°F', (212.0d0,9.0d0)), &
                     (100.0d0,5.0d0))
        call check_c('convert_unit_c(xx)',  convert_unit_c('xx', (1.0d0,2.0d0)), &
                     (1.0d0,2.0d0))
        ! targets: a one-off target after the quantity, or unit_targets_t
        call check_qt('9.4"cm',     targets_none(), 23.876d0,   'cm')
        call check_qt('9.4"→mm',    targets_none(), 238.76d0,   'mm')
        call check_qt('5''11"cm',   targets_none(), 180.34d0,   'cm')
        call check_qt('5''11"→m',   targets_none(), 1.8034d0,   'm')
        call check_qt('26.2mikm',   targets_none(), 42.1648128d0, 'km')
        call check_qt('1lbg',       targets_none(), 453.59237d0, 'g')
        call check_qt('1ptmL',      targets_none(), 568.26125d0, 'mL')
        call check_qt('1galml',     targets_none(), 4546.09d0,  'ml')
        call check_qt('98.6°F°C',   targets_none(), 37.0d0,     '°C')
        call check_qt('9.4"',       targets_of('mm'), 238.76d0, 'mm')
        call check_qt('5''11"',     targets_of('cm'), 180.34d0, 'cm')
        call check_qt('9.4"m',      targets_of('mm'), 0.23876d0, 'm')   ! one-off wins
        call check_qt('7st5lb',     targets_of('mm'), 103*0.45359237d0, 'kg') ! other kinds keep theirs
        call check_qt('1lb',        targets_of('g'),  453.59237d0, 'g')
        call check_qt('1pt',        targets_of('mL'), 568.26125d0, 'mL')
        call check_qt('-5ft6in',    targets_of('cm'), -167.64d0, 'cm')
        call check_bad('9.4"kg',    Q_MIXED_UNITS,  'mixed units')
        call check_bad('1lb°C',     Q_MIXED_UNITS,  'mixed units')
        call check_bad('5ftcm6in',  Q_NOT_QUANTITY, '')             ! a target only at the end
        call check_bad('5ft6incmm', Q_UNKNOWN_UNIT, 'unknown unit')
        call check_bad('9.4"xx',    Q_NOT_QUANTITY, '')
        call check_i('is_unit(incm)',   merge(1,0,is_unit('incm')),   1)
        call check_i('is_unit(in→cm)',  merge(1,0,is_unit('in→cm')),  1)
        call check_i('is_unit(inkg)',   merge(1,0,is_unit('inkg')),   1)  ! converts with a reason
        call check_i('is_unit(cm)',     merge(1,0,is_unit('cm')),     0)
        call check_i('is_unit(in→)',    merge(1,0,is_unit('in→')),    0)
        call check_conv('incm',  72.0d0, '72incm')
        call check_conv('in→km', 72.0d0, '72in→km')
        call check_i('convert_unit(inkg)', convert_status('inkg'), Q_MIXED_UNITS)
        call check_c('convert_unit_c(incm)', convert_unit_c('incm', (72.0d0,12.0d0)), &
                     (182.88d0,30.48d0))
        call check_c('convert_unit_c(inkg)', convert_unit_c('inkg', (1.0d0,2.0d0)), &
                     (1.0d0,2.0d0))
        block
            type(unit_targets_t) :: t
            type(quantity_t) :: q
            logical :: ok
            call check_s('targets default', t%names(), 'm kg L')
            call t%set('km', ok)
            call check_i('set km', merge(1,0,ok), 1)
            call t%set('g', ok)
            call t%set('l', ok)
            call check_s('targets set', t%names(), 'km g l')
            call t%set('xx', ok)
            call check_i('set xx', merge(1,0,ok), 0)
            call t%set('ft', ok)
            call check_i('set ft (imperial)', merge(1,0,ok), 0)
            call check_s('targets unchanged', t%names(), 'km g l')
            q = convert_unit('in', 72.0d0, t)
            call check_r('convert_unit(in) to km', q%value, 0.0018288d0)
            call check_s('convert_unit(in) to km label', q%label(), 'km')
        end block
        call check_s('metric_names', metric_names(), 'mm cm m km g kg mL ml L l ha °C')
        ! any unit to any unit of its kind: a metric source, an imperial result
        call check_qt('180cm',      targets_none(), 1.8d0,        'm')
        call check_qt('180cm',      targets_of('mm'), 1800.0d0,   'mm')
        call check_qt('180cm→ft',   targets_none(), 1.8d0/0.3048d0, 'ft')
        call check_qt('180cmft',    targets_none(), 1.8d0/0.3048d0, 'ft')
        call check_qt('180cm->ft',  targets_none(), 1.8d0/0.3048d0, 'ft')
        call check_qt('70kg→st',    targets_none(), 70.0d0/6.35029318d0, 'st')
        call check_qt('20°C→°F',    targets_none(), 68.0d0,       '°F')
        call check_qt('-40°C°F',    targets_none(), -40.0d0,      '°F')
        call check_qt('100°C→degF', targets_none(), 212.0d0,      'degF')
        call check_qt('2ha→acre',   targets_none(), 2.0d0/0.40468564224d0, 'acre')
        call check_qt('1L→pt',      targets_none(), 1.0d0/0.56826125d0, 'pt')
        call check_qt('1500mm→m',   targets_none(), 1.5d0,        'm')
        call check_qt('6ft→in',     targets_none(), 72.0d0,       'in')
        call check_qt('1m80cm',     targets_none(), 1.8d0,        'm')
        call check_qt('5mmm',       targets_none(), 0.005d0,      'm')    ! longest unit first
        call check_qt('5m→mm',      targets_none(), 5000.0d0,     'mm')
        call check_qt('1gal',       targets_none(), 4.54609d0,    'L')    ! not g to al
        call check_qt('180cm→ft',   targets_of('mm'), 1.8d0/0.3048d0, 'ft')
        call check_bad('180cmkg',   Q_MIXED_UNITS,   'mixed units')
        call check_bad('20°C5°F',   Q_MIXED_UNITS,   'mixed units')
        call check_bad('1m2m',      Q_REPEATED_UNIT, 'repeated unit')
        call check_bad('1mL2ml',    Q_REPEATED_UNIT, 'repeated unit')
        call check_bad('180cm→',    Q_NOT_QUANTITY,  '')
        call check_i('is_unit(m→ft)',  merge(1,0,is_unit('m→ft')),  1)
        call check_i('is_unit(m->ft)', merge(1,0,is_unit('m->ft')), 1)
        call check_i('is_unit(mft)',   merge(1,0,is_unit('mft')),   0)   ! a bare metric unit needs the arrow
        call check_i('is_unit(min)',   merge(1,0,is_unit('min')),   0)
        call check_i('is_unit(g)',     merge(1,0,is_unit('g')),     0)
        call check_i('is_unit(inft)',  merge(1,0,is_unit('inft')),  1)
        call check_conv('m→ft',  1.8034d0, '1.8034m→ft')
        call check_conv('kg->lb', 70.0d0,  '70kglb')
        call check_conv('°C→°F', 37.0d0,   '37°C°F')
        call check_conv('inft',  72.0d0,   '72in→ft')
        call check_i('convert_unit(m→kg)', convert_status('m→kg'), Q_MIXED_UNITS)
        call check_c('convert_unit_c(m→ft)', convert_unit_c('m→ft', (3.048d0,0.3048d0)), &
                     (10.0d0,1.0d0))
        call check_c('convert_unit_c(°C→°F)', convert_unit_c('°C→°F', (100.0d0,5.0d0)), &
                     (212.0d0,9.0d0))
        call check_s('unit_names', unit_names(), &
                     'in " '''' ft '' yd mi oz lb st floz pt gal acre degF °F')
        ! '' is another way to type "
        call check_qt('5''11''''',   targets_none(), 1.8034d0,     'm')
        call check_qt('1''''',       targets_none(), 0.0254d0,     'm')
        call check_qt('5''11''''→cm', targets_none(), 180.34d0,    'cm')
        call check_qt('1ft→''''',    targets_none(), 12.0d0,       "''")
        call check_bad('5''11''''2"', Q_REPEATED_UNIT, 'repeated unit')
        ! angles: deg ° rad, minutes and seconds after an angle unit; with
        ! no result unit the angle mode held in the targets (default deg)
        angles: block
            type(unit_targets_t) :: td, tr
            type(quantity_t) :: q
            real(real64), parameter :: d2r = acos(-1.0d0)/180
            logical :: ok
            call td%set_angle(.true.)
            call tr%set_angle(.false.)
            call check_qt('1deg→rad',     targets_none(), d2r,           'rad')
            call check_qt('1deg->rad',    targets_none(), d2r,           'rad')
            call check_qt('1degrad',      targets_none(), d2r,           'rad')
            call check_qt('1°→rad',       targets_none(), d2r,           'rad')
            call check_qt('1rad→deg',     targets_none(), 1/d2r,         'deg')
            call check_qt('1rad→°',       targets_none(), 1/d2r,         '°')
            call check_qt('90deg',        targets_none(), 90.0d0,        'deg')
            call check_qt('90deg',        td,             90.0d0,        'deg')
            call check_qt('90deg',        tr,             90*d2r,        'rad')
            call check_qt('1rad',         td,             1/d2r,         'deg')
            call check_qt('1rad',         tr,             1.0d0,         'rad')
            call check_qt('90deg→deg',    tr,             90.0d0,        'deg')
            call check_qt('12deg30''15''''', td,          12.5d0 + 15.0d0/3600, 'deg')
            call check_qt('12°30''15"',   td,             12.5d0 + 15.0d0/3600, 'deg')
            call check_qt('12deg30''15"', tr,             (12.5d0 + 15.0d0/3600)*d2r, 'rad')
            call check_qt('-12deg30''',   td,             -12.5d0,       'deg')
            call check_qt('0deg30''',     td,             0.5d0,         'deg')
            call check_qt('12deg30''→rad', td,            12.5d0*d2r,    'rad')
            call check_qt('12deg30''rad', td,             12.5d0*d2r,    'rad')
            call check_qt('1deg→''',      td,             60.0d0,        "'")
            call check_qt('1deg→"',       td,             3600.0d0,      '"')
            call check_qt('1°→''''',      td,             3600.0d0,      "''")
            call check_qt('30''→rad',     td,             0.5d0*d2r,     'rad')   ! minutes: the result is an angle
            call check_qt('30''→deg',     td,             0.5d0,         'deg')
            call check_qt('30"→deg',      td,             30.0d0/3600,   'deg')
            call check_qt('30''',         td,             9.144d0,       'm')     ! alone it is feet
            call check_qt('30''→"',       td,             360.0d0,       '"')     ! and feet to inches
            call check_qt('1degF',        td,             (1-32)*5/9.0d0, '°C')         ! not 1 deg in F
            call check_bad('12deg30deg',  Q_REPEATED_UNIT, 'repeated unit')
            call check_bad('12deg30°',    Q_REPEATED_UNIT, 'repeated unit')
            call check_bad('12deg5''6''', Q_REPEATED_UNIT, 'repeated unit')
            call check_bad('12deg5kg',    Q_MIXED_UNITS,   'mixed units')
            call check_bad('1deg→m',      Q_MIXED_UNITS,   'mixed units')
            call check_bad('5ft3deg',     Q_MIXED_UNITS,   'mixed units')
            call check_i('is_unit(deg→rad)', merge(1,0,is_unit('deg→rad')), 1)
            call check_i('is_unit(rad->deg)', merge(1,0,is_unit('rad->deg')), 1)
            call check_i('is_unit(''→deg)', merge(1,0,is_unit('''→deg')),   1)
            call check_i('is_unit(deg)',   merge(1,0,is_unit('deg')),       0)   ! deg and rad set the angle mode
            call check_i('is_unit(rad)',   merge(1,0,is_unit('rad')),       0)
            call check_i('is_unit(°)',     merge(1,0,is_unit('°')),         0)
            call check_i('is_unit(degrad)', merge(1,0,is_unit('degrad')),   0)   ! an angle needs the arrow
            call check_conv('deg→rad', 180.0d0, '180deg→rad')
            call check_conv('rad→deg', 1.0d0,   '1rad→deg')
            call check_conv('''→deg',  90.0d0,  '90''→deg')
            q = convert_unit('''', 30.0d0, tr)
            call check_r('convert_unit('') is feet', q%value, 9.144d0)
            call check_i('convert_unit(deg→m)', convert_status('deg→m'), Q_MIXED_UNITS)
            call check_c('convert_unit_c(deg→rad)', convert_unit_c('deg→rad', (180.0d0,90.0d0)), &
                         cmplx(180*d2r, 90*d2r, real64))
            call tr%set('rad', ok)
            call check_i('to rad refused', merge(1,0,ok), 0)
            call tr%set('deg', ok)
            call check_i('to deg refused', merge(1,0,ok), 0)
            call check_s('angle_names', angle_names(), 'deg ° rad '' " ''''')
        end block angles
        ! decimal comma: the mark is passed in, the other mark is not a number
        call check_r('5,5ft (comma)',     value_of('5,5ft', ','),     1.6764d0)
        call check_r('98,6°F (comma)',    value_of('98,6°F', ','),    37.0d0)
        call check_r('-5ft6,5in (comma)', value_of('-5ft6,5in', ','), -1.6891d0)
        call check_r('72in (comma)',      value_of('72in', ','),      1.8288d0)
        call check_i('5.5ft (comma)',     status_of('5.5ft', ','),    Q_NOT_QUANTITY)
        call check_i('5,5ft (point)',     status_of('5,5ft', '.'),    Q_NOT_QUANTITY)
        call check_i('5ft6.5in (comma)',  status_of('5ft6.5in', ','), Q_UNKNOWN_UNIT)
        ! plain real literals: what the calculator accepts as a number
        call check_lit('12',        '.', .true.)
        call check_lit('+5',        '.', .true.)
        call check_lit('-5',        '.', .true.)
        call check_lit('2.5',       '.', .true.)
        call check_lit('.5',        '.', .true.)
        call check_lit(repeat('7', 400), '.', .true.)
        call check_lit(repeat('7', 401), '.', .false.)
        call check_lit('1.'//repeat('7', 400)//'e5', '.', .false.)
        call check_lit('5.',        '.', .true.)
        call check_lit('-.5',       '.', .true.)
        call check_lit('1e3',       '.', .true.)
        call check_lit('1d3',       '.', .true.)
        call check_lit('1e+2',      '.', .true.)
        call check_lit('1e-2',      '.', .true.)
        call check_lit('1.5E-3',    '.', .true.)
        call check_lit('2D+10',     '.', .true.)
        call check_lit('inf',       '.', .true.)
        call check_lit('-Inf',      '.', .true.)
        call check_lit('Infinity',  '.', .true.)
        call check_lit('NaN',       '.', .true.)
        call check_lit('2,5',       ',', .true.)
        call check_lit(',5',        ',', .true.)
        call check_lit('1,5e-2',    ',', .true.)
        ! ... and what a list-directed read would have taken silently
        call check_lit('2,5',       '.', .false.)
        call check_lit('2.5',       ',', .false.)
        call check_lit('1/2',       '.', .false.)
        call check_lit('2*3',       '.', .false.)
        call check_lit('3*',        '.', .false.)
        call check_lit(',',         '.', .false.)
        call check_lit('1+2',       '.', .false.)
        call check_lit('2-3',       '.', .false.)
        call check_lit('1;2',       ',', .false.)
        call check_lit('1,5,5',     ',', .false.)
        call check_lit('1.2.3',     '.', .false.)
        call check_lit('',          '.', .false.)
        call check_lit('-',         '.', .false.)
        call check_lit('.',         '.', .false.)
        call check_lit('1e',        '.', .false.)
        call check_lit('1e+',       '.', .false.)
        call check_lit('e3',        '.', .false.)
        call check_lit('1e2.5',     '.', .false.)
        call check_lit('1e2e3',     '.', .false.)
        call check_lit('--5',       '.', .false.)
        call check_lit('5 ',        '.', .false.)
        call check_lit('pi',        '.', .false.)
        call check_lit('5ft',       '.', .false.)
        write(*,'(4x,a,i0,a,i0)') 'units - passed: ',kpass-p0,'  failed: ',kfail-f0
        if (kfail > f0) error stop 'hp_units test failed'
    end block units

    ! A value of the stack that holds a matrix (rpn_t)
    matrix_values: block
        type(rpn_t) :: a, b, c(2)
        complex(8), allocatable :: m(:,:)
        integer :: p0, f0
        p0 = kpass
        f0 = kfail
        write(*,'(a)') 'rpn_t matrix values: '
        call check_true('a new value is a number', .not. a%is_matrix() .and. a%rows() == 0 .and. a%cols() == 0)
        m = a%get_matrix()
        call check_true('whose matrix is 0 by 0', size(m, 1) == 0 .and. size(m, 2) == 0)
        call a%set_matrix(reshape([(1.0d0,0.0d0), (3.0d0,0.0d0), (2.0d0,0.0d0), (4.0d0,0.0d0), &
                                   (5.0d0,0.0d0), (6.0d0,0.0d0)], [2, 3]))
        call check_true('set_matrix makes it a matrix', a%is_matrix() .and. a%rows() == 2 .and. a%cols() == 3)
        call check_true('which is not a real number', .not. a%is_real())
        call check_true('and has no polar form', a%is_cartesian())
        b = a
        m = b%get_matrix()
        call check_true('assignment copies the matrix', b%is_matrix() .and. all(shape(m) == [2, 3]) .and. &
                        m(2,1) == (3.0d0,0.0d0) .and. m(1,3) == (5.0d0,0.0d0))
        call b%set_matrix(reshape([(9.0d0,0.0d0)], [1, 1]))
        m = a%get_matrix()
        call check_true('the copy is its own', m(1,1) == (1.0d0,0.0d0) .and. a%rows() == 2 .and. b%rows() == 1)
        b = rpn_t()
        call b%set_value((7.0d0,0.0d0))
        call check_true('a number assigned over a matrix leaves a number', .not. b%is_matrix() .and. b%is_real())
        c = a
        call check_true('an array of values takes a matrix each', c(1)%is_matrix() .and. c(2)%cols() == 3)
        c = rpn_t()
        call check_true('and gives them up', .not. (c(1)%is_matrix() .or. c(2)%is_matrix()))
        write(*,'(4x,a,i0,a,i0)') 'values - passed: ',kpass-p0,'  failed: ',kfail-f0
        if (kfail > f0) error stop 'rpn_t matrix test failed'
    end block matrix_values

    ! Lambert W (hp_lambert), over its whole range and on both branches
    lambert: block
        real(8) :: w(2), x
        integer :: n, i, p0, f0
        logical :: ok, good
        real(8), parameter :: e = exp(1.0d0)
        p0 = kpass; f0 = kfail
        call lambert_w(1.0d0, w, n, ok)
        call check_true('W(1)',  ok .and. n == 1 .and. abs(w(1) - 0.5671432904097838d0) < 1d-15)
        call lambert_w(0.0d0, w, n, ok)
        call check_true('W(0)',  ok .and. n == 1 .and. w(1) == 0)
        call lambert_w(e, w, n, ok)
        call check_true('W(e)',  ok .and. n == 1 .and. abs(w(1) - 1) < 1d-15)
        call lambert_w(-1/e, w, n, ok)
        call check_true('W(-1/e)', ok .and. n == 1 .and. w(1) == -1)
        call lambert_w(-0.5d0, w, n, ok)
        call check_true('W(-0.5): none', ok .and. n == 0)
        call lambert_w(-0.1d0, w, n, ok)
        call check_true('W(-0.1): two', ok .and. n == 2)
        call check_true('W0(-0.1)',  abs(w(1) + 0.11183255915896297d0) < 1d-15)
        call check_true('W-1(-0.1)', abs(w(2) + 3.5771520639572972d0) < 1d-14)
        ! small arguments are not 0: W(x) = x - x**2 + ...
        call lambert_w(1d-10, w, n, ok)
        call check_true('W(1e-10)',  ok .and. abs(w(1)/1d-10 - (1 - 1d-10)) < 1d-15)
        call lambert_w(1d-300, w, n, ok)
        call check_true('W(1e-300)', ok .and. w(1) == 1d-300)
        call lambert_w(-1d-9, w, n, ok)
        call check_true('W0(-1e-9)', ok .and. n == 2 .and. abs(w(1)/(-1d-9) - (1 + 1d-9)) < 1d-15)
        call check_true('W-1(-1e-9)', abs(w(2) + log(-w(2)) - log(1d-9)) < 1d-13)
        call lambert_w(-1d-300, w, n, ok)
        call check_true('W-1(-1e-300)', ok .and. n == 2 .and. abs(w(2) + log(-w(2)) - log(1d-300)) < 1d-12)
        ! large arguments, where the old solver gave up
        good = .true.
        do i = 1, 308
            x = 10.0d0**i
            call lambert_w(x, w, n, ok)
            if (.not. (ok .and. n == 1)) good = .false.
            if (abs(w(1) + log(w(1)) - log(x)) > 1d-13*log(x)) good = .false.
        end do
        call check_true('W(1e1 .. 1e308)', good)
        call lambert_w(huge(1.0d0), w, n, ok)
        call check_true('W(huge)', ok .and. abs(w(1) + log(w(1)) - log(huge(1.0d0))) < 1d-12)
        ! every root satisfies w e^w = x, across (-1/e, e)
        good = .true.
        do i = -367, 2718
            x = i/1000.0d0
            call lambert_w(x, w, n, ok)
            if (.not. ok .or. n /= merge(2, 1, x < 0)) good = .false.
            if (abs(w(1)*exp(w(1)) - x) > 2d-15) good = .false.
            if (n == 2) then
                if (abs(w(2)*exp(w(2)) - x) > 2d-15 .or. w(2) >= -1 .or. w(1) <= -1) good = .false.
            end if
        end do
        call check_true('w e^w = x on (-1/e, e)', good)
        ! beside the branch point the two roots are -1 -+ p, p = sqrt(2(e x + 1))
        call lambert_w(-1/e + 1d-9, w, n, ok)
        call check_true('beside -1/e: two', ok .and. n == 2)
        call check_true('either side of -1', abs(w(1) + w(2) + 2) < 1d-8 .and. w(1) > -1 .and. w(2) < -1)
        call check_true('by sqrt(2e 1e-9)',  abs((w(1) - w(2))/2 - sqrt(2*e*1d-9)) < 1d-7)
        ! the series and the solver agree where they meet (p = 1e-3)
        call lambert_w((0.999d-3**2/2 - 1)/e, w, n, ok)
        x = w(1)
        call lambert_w((1.001d-3**2/2 - 1)/e, w, n, ok)
        call check_true('series meets solver', ok .and. abs((w(1) - x) - 2d-6) < 1d-8)
        write(*,'(4x,a,i0,a,i0)') 'lambert - passed: ',kpass-p0,'  failed: ',kfail-f0
        if (kfail > f0) error stop 'Lambert W test failed'
    end block lambert

    ! The map of names to values (amap), and the table of functions
    names: block
        type(amap_t) :: map, copy
        type(rpn_t)  :: a, r
        complex(8)   :: z
        integer      :: p0, f0, op
        p0 = kpass; f0 = kfail
        call check_true('an empty map holds nothing', map%size() == 0 .and. .not. map%contains('pi'))
        call map%set('pi', 3.0d0)
        call map%set('two_pi', 6.0d0)
        call check_true('a name set is held', map%contains('pi') .and. map%size() == 2)
        call check_true('with its value', map%get_value('two_pi') == 6.0d0)
        call map%set('pi', 3.14d0)
        call check_true('set again it is replaced, not added', &
                        map%get_value('pi') == 3.14d0 .and. map%size() == 2)
        call check_true('the start of a name is not the name', .not. map%contains('p'))
        call check_true('nor is a longer one', .not. map%contains('pi_over_2'))
        call check_true('nor one longer than any key', &
                        .not. map%contains('two_pi          x'))
        call check_true('a name not held has the out-of-band value', &
                        map%get_value('e') == huge(0.0d0))
        copy = map
        call map%clear()
        call check_true('cleared, it is empty', map%size() == 0 .and. .not. map%contains('pi'))
        call check_true('and a copy is its own', copy%size() == 2 .and. copy%contains('pi'))

        call check_true('sin is a function', function_index('sin') > 0)
        call check_true('by any of its names', &
                        function_index('csc') == function_index('cosec') .and. function_index('csc') > 0)
        call check_true('a number is not', function_index('12') == 0)
        call check_true('nor is the start of a name', function_index('si') == 0)
        call check_true('nor a blank', function_index(' ') == 0)
        call check_true('sin has a matrix form, gamma has none', &
                        function_of_matrix(function_index('sin')) == MAT_SPECTRAL .and. &
                        function_of_matrix(function_index('gamma')) == MAT_NONE)
        call a%set_value((4.0d0, 0.0d0))
        r = apply_function(function_index('sqrt'), a)
        call check_c('sqrt by the table', r%get_value(), (2.0d0, 0.0d0))
        r = apply_function(function_index('1/'), a)
        call check_c('1/ by the table', r%get_value(), (0.25d0, 0.0d0))
        call a%set_value((90.0d0, 0.0d0))
        r = apply_function(function_index('cos'), a)
        z = r%get_value()
        call check_true('cos of 90 degrees is exactly 0', z == 0)
        do op = 1, 200
            if (function_index('acoth') == op) exit
        end do
        call check_true('the table ends within its bounds', op <= 64)
        write(*,'(4x,a,i0,a,i0)') 'names - passed: ', kpass - p0, '  failed: ', kfail - f0
    end block names

    stop

contains

    subroutine check_c(name, got, expected)
        character(*), intent(in) :: name
        complex(8),   intent(in) :: got, expected
        if (abs(got - expected) < ktol) then
            kpass = kpass + 1
        else
            kfail = kfail + 1
            write(*,'(4x,a)') name//' - FAILED'
            write(*,'(8x,a,2f0.10)') 'got      = ',got
            write(*,'(8x,a,2f0.10)') 'expected = ',expected
        end if
    end subroutine check_c

    ! A literal that must convert to the expected metric value
    subroutine check_q(token, expected)
        character(*), intent(in) :: token
        real(8),      intent(in) :: expected
        type(quantity_t) :: q
        q = parse_quantity(token)
        if (q%ok()) then
            call check_r(token, q%value, expected)
        else
            kfail = kfail + 1
            write(*,'(4x,a,i0)') token//' - FAILED: status ',q%status
        end if
    end subroutine check_q

    ! A token that must not convert, with its status and '???' reason
    subroutine check_bad(token, status, reason)
        character(*), intent(in) :: token, reason
        integer,      intent(in) :: status
        type(quantity_t) :: q
        q = parse_quantity(token)
        call check_i('status '//token, q%status, status)
        call check_s('reason '//token, q%reason(), reason)
    end subroutine check_bad

    ! A quantity with targets: its value and label
    subroutine check_qt(token, to, expected, label)
        character(*), intent(in) :: token, label
        type(unit_targets_t), intent(in) :: to
        real(8),      intent(in) :: expected
        type(quantity_t) :: q
        q = parse_quantity(token, '.', to)
        if (q%ok()) then
            call check_r(token, q%value, expected)
            call check_s(token//' label', q%label(), label)
        else
            kfail = kfail + 1
            write(*,'(4x,a,i0)') token//' - FAILED: status ',q%status
        end if
    end subroutine check_qt

    function targets_none() result(t)
        type(unit_targets_t) :: t
    end function targets_none

    ! Default targets but name
    function targets_of(name) result(t)
        character(*), intent(in) :: name
        type(unit_targets_t) :: t
        logical :: ok
        call t%set(name, ok)
    end function targets_of

    ! Command form against the literal form for the same value and unit
    subroutine check_conv(name, x, token)
        character(*), intent(in) :: name, token
        real(8),      intent(in) :: x
        type(quantity_t) :: qc, ql
        qc = convert_unit(name, x)
        ql = parse_quantity(token)
        call check_r('convert_unit('//name//')', qc%value, ql%value)
        call check_s('convert_unit label('//name//')', qc%label(), ql%label())
    end subroutine check_conv

    function value_of(token, mark) result(r)
        character(*), intent(in) :: token
        character(1), intent(in) :: mark
        real(8) :: r
        type(quantity_t) :: q
        q = parse_quantity(token, mark)
        r = merge(q%value, huge(r), q%ok())
    end function value_of

    function status_of(token, mark) result(r)
        character(*), intent(in) :: token
        character(1), intent(in) :: mark
        integer :: r
        type(quantity_t) :: q
        q = parse_quantity(token, mark)
        r = q%status
    end function status_of

    subroutine check_lit(text, mark, expected)
        character(*), intent(in) :: text
        character(1), intent(in) :: mark
        logical,      intent(in) :: expected
        call check_i('is_real_literal('//text//') mark '//mark, &
                     merge(1,0,is_real_literal(text, mark)), merge(1,0,expected))
    end subroutine check_lit

    function label_of(token) result(r)
        character(*), intent(in) :: token
        character(len=:), allocatable :: r
        type(quantity_t) :: q
        q = parse_quantity(token)
        r = q%label()
    end function label_of

    function convert_status(name) result(r)
        character(*), intent(in) :: name
        integer :: r
        type(quantity_t) :: q
        q = convert_unit(name, 1.0d0)
        r = q%status
    end function convert_status

    subroutine check_i(name, got, expected)
        character(*), intent(in) :: name
        integer,      intent(in) :: got, expected
        if (got == expected) then
            kpass = kpass + 1
        else
            kfail = kfail + 1
            write(*,'(4x,2(a,i0))') name//' - FAILED: got ',got,' != ',expected
        end if
    end subroutine check_i

    subroutine check_s(name, got, expected)
        character(*), intent(in) :: name, got, expected
        if (got == expected .and. len(got) == len(expected)) then
            kpass = kpass + 1
        else
            kfail = kfail + 1
            write(*,'(4x,a)') name//' - FAILED: got "'//got//'" != "'//expected//'"'
        end if
    end subroutine check_s

    subroutine check_true(name, ok)
        character(*), intent(in) :: name
        logical,      intent(in) :: ok
        if (ok) then
            kpass = kpass + 1
        else
            kfail = kfail + 1
            write(*,'(4x,a)') name//' - FAILED'
        end if
    end subroutine check_true

    subroutine check_r(name, got, expected)
        character(*), intent(in) :: name
        real(8),      intent(in) :: got, expected
        if (abs(got - expected) < ktol) then
            kpass = kpass + 1
        else
            kfail = kfail + 1
            write(*,'(4x,2(a,f0.10))') name//' - FAILED: got ',got,' != ',expected
        end if
    end subroutine check_r


end program utest_numerical
