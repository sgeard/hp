# Test harness for the hp calculator
#
#   tclsh test_hp.tcl ?-fails? ?command ...?
# -fails reports only the failures and the totals (`make ftest FAILS=1`).
# The other arguments are the command that runs hp, default ./hp; `make wintest`
# passes `podman exec -i CTR wine hp.exe` to run the suite under wine.

set fails_only [expr {[lindex $argv 0] eq "-fails"}]
if {$fails_only} {
    set argv [lrange $argv 1 end]
}
set hp_cmd [expr {[llength $argv] > 0 ? $argv : {./hp}}]
set n_passed 0
set n_failed 0

proc pass {msg} {
    global n_passed fails_only
    incr n_passed
    if {!$fails_only} {
        puts "PASS: $msg"
    }
}

proc fail {msg} {
    global n_failed
    incr n_failed
    puts "FAIL: $msg"
}

# Run and check the result
proc check {opts com_string ref} {
    global hp_cmd
    if {$opts eq {}} {
        set harg [list "$com_string ="]
    } else {
        set harg [list {*}$opts "$com_string ="]
    }
    set result [exec -ignorestderr -- {*}$hp_cmd {*}$harg]
    # Only report the first line if the test passes
    set brief_ref [lindex [split "$ref" \n] 0]
    if {$result eq $ref } {
        pass "'$com_string' => '$brief_ref'"
    } else {
        fail "'$com_string' => '$result', expected '$ref'"
    }
}

#------------------------------------------------------------------------------

# Basic arithmetic
check ""   "2 3 +"          5.000000
check ""   "3 ^2"           9.000000
check ""   "2 3 ^x"         8.000000
check ""   "9 ^/2"          3.000000

# Trig
check ""   "90 sin"              "1.000000"
check ""  "radians pi 2 / sin"   "1.000000"
check ""  "radians pi cos"       "-1.000000"
check ""  "45 tan"               "1.000000"
check ""  "1 asin"               "90.000000"

# Reciprocal trig and hyperbolic, and their inverses
check ""  "60 sec"               "2.000000"
check ""  "30 csc"               "2.000000"
check ""  "30 cosec"             "2.000000"
check ""  "45 cot"               "1.000000"
check ""  "radians pi 4 / cot"   "1.000000"
check ""  "2 asec"               "60.000000"
check ""  "2 acsc"               "30.000000"
check ""  "2 acosec"             "30.000000"
check ""  "1 acot"               "45.000000"
check ""  "radians 1 acot 4 *"   "3.141593"
check ""  "0 sech"               "1.000000"
check ""  "1 csch"               "0.850918"
check ""  "1 cosech"             "0.850918"
check ""  "1 coth"               "1.313035"
check ""  "1 asech"              "0.000000"
check ""  "1 csch acsch"         "1.000000"
check ""  "1 csch acosech"       "1.000000"
check ""  "2 acoth"              "0.549306"

# Complex mode: circular trig is always radians, whatever the angle mode
check "-c" "(0,1) sec"           "(0.648054,0.000000)"
check "-c" "(0,1) sin"           "(0.000000,1.175201)"
check "-c" "(1,0) atan"          "(0.785398,0.000000)"
check "-c" "(1,0) acot"          "(0.785398,0.000000)"
check "-c" "(2,0) acsc"          "(0.523599,0.000000)"
check "-c" "(2,0) asec"          "(1.047198,0.000000)"
check "-c" "(0.5,0.5) tan atan"  "(0.500000,0.500000)"

# Signed zero always displays as 0, whatever the compiler's complex maths returns
check ""   "0 --"                "0.000000"
check "-c" "(0.5,0) acos"        "(1.047198,0.000000)"
check "-c" "(0,0) --"            "(0.000000,0.000000)"

# Complex - mixed polar/cartesian arithmetic
check "-c" "(1,90)p (1,0) +"  "(1.414214,45.000000) p"
check "-c" "(2,0) (0,1) *"    "(0.000000,2.000000)"
check "-c" "5 ^/2 1 + 2 / -- acos"  "(3.141593,1.061275)"

# Hypotenuse / parallel operator ||  (binary in real mode)
check ""   "3 4 ||"         "5.000000"

# regression: || must consume both operands. If it leaks the 2nd (y=3),
# the following + silently sees 5+3=8; correct consumption leaves one
# operand, so + reports underflow and x stays 5.
check ""   "3 4 || +"       "+ ??? needs 2 operands
5.000000"
check ""   "3 4 5 || ||"    "7.071068"

# || in complex mode is the modulus (unary); stable under chaining
check "-c" "(3,4) ||"       "(5.000000,0.000000)"
check "-c" "(3,4) || ||"    "(5.000000,0.000000)"

# Lambert W
check ""   "1 W"            "0.567143"
check ""   "-0.1 W"         "-3.577152"
check ""   "-0.1 W xy"      "-0.111833"

# Factorial
check "" "5 !"              "120.000000"
check "" "5 sqrt !"         "2.513480"

# Examples in help
check "" "fix2 18 2 - 8 2 / *"                   "64.00"
check "" "2 -- complex sqrt"                     "(0.000000,-1.414214)"
check "-c" "radians (1,pi_over_2)p ^ * degrees"  "(1.000000,180.000000) p"

# Stats
set ref "    count n        -> 3
    means ux , uy  -> 3.000000 , 4.000000
  stddevs sx , sy  -> 1.632993 , 1.632993
  medians mx , my  -> 3.000000 , 4.000000
lower_qs lqx , lqy -> 2.000000 , 3.000000
upper_qs uqx , uqy -> 4.000000 , 5.000000

Regression:  y = ax + b
   gradient a      ->1.000000
  intercept b      -> 1.000000
 covariance cov    -> 2.666667
correlation corr   -> 1.000000"
check "" "{ 1,2 3,4 5,6 } cov"   $ref

# Stats - bad input must be rejected cleanly, never silently truncated or crash
# multi-comma token (e.g. 690,540,500) is malformed: reject, not read as (690,540)
check "" "{ 690,540,500 }"  "690,540,500 ???
empty set { } -- no statistics"
# trailing comma / empty half used to crash with forrtl severe (24)
check "" "{ 1, }"           "1, ???
empty set { } -- no statistics"
# empty set must not index off the end of a zero-length array
check "" "{ }"              "empty set { } -- no statistics"
# a single pair has no regression (was NaN from divide-by-zero)
check "" "{ 1,2 }"          "    count n        -> 1
    means ux , uy  -> 1.000000 , 2.000000
  stddevs sx , sy  -> 0.000000 , 0.000000
  medians mx , my  -> 1.000000 , 2.000000
lower_qs lqx , lqy -> 1.000000 , 2.000000
upper_qs uqx , uqy -> 1.000000 , 2.000000

Regression: needs at least 2 points"

# nint: nearest integer; an exact .5 tie rounds to the even neighbour
check "" "3.4 nint"    "3.000000"
check "" "3 nint"      "3.000000"
check "" "2.5 nint"    "2.000000"
check "" "3.5 nint"    "4.000000"
check "" "-2.5 nint"   "-2.000000"

# Permutations and combinations; n beyond gamma's 170! range must not overflow
check "" "5 2 npr"     "20.000000"
check "" "5 2 ncr"     "10.000000"
check "" "200 3 npr"   "7880400.000000"
check "" "200 3 ncr"   "1313400.000000"

# Cube root of a negative real is real, not the principal complex branch
check "" "8 -- cbrt"   "-2.000000"
check "" "27 ^/3"      "3.000000"

# Stack underflow reports an error and leaves the stack unchanged
check "" "5 +"         "+ ??? needs 2 operands
5.000000"
check "" "sin"         "sin ??? needs 1 operand
0.000000"

# Both Lambert-W roots are real stack entries (drop exposes W0 in y)
check "" "-0.1 W drop" "-0.111833"

# Binary ops convert a polar operand to cartesian before ops that read
# raw parts (atan2); the result stays polar
check "-c" "(1,60)p 1 atan2"  "(26.565051,0.000000) p"

# regression: an x-only sequence followed by a pair sequence used to write
# to an unallocated/stale y_seq (crash)
set ref "    count n -> 3
    mean ux -> 2.000000
  stddev sx -> 0.816497
  median mx -> 2.000000
lower_q lqx -> 1.500000
upper_q uqx -> 2.500000
    count n        -> 2
    means ux , uy  -> 2.000000 , 3.000000
  stddevs sx , sy  -> 1.000000 , 1.000000
  medians mx , my  -> 2.000000 , 3.000000
lower_qs lqx , lqy -> 2.000000 , 3.000000
upper_qs uqx , uqy -> 2.000000 , 3.000000

Regression:  y = ax + b
   gradient a      ->1.000000
  intercept b      -> 1.000000
 covariance cov    -> 1.000000
correlation corr   -> 1.000000"
check "" "{ 1 2 3 } { 1,2 3,4 }" $ref

# Imperial -> metric conversion (reports/UNITS-DESIGN.md). Arguments reach hp
# as UTF-8 whatever the locale, so the °F spelling is tested too.
encoding system utf-8

check ""   {72in}          "1.828800"
check ""   {5'11"}         "1.803400"
check ""   {5ft11in}       "1.803400"
check ""   {5'11.5"}       "1.816100"
check ""   {7st5lb}        "46.720014"
check ""   {2lb3oz}        "0.992233"
check ""   {26.2mi}        "42164.812800"
check ""   {1gal2pt}       "5.682613"
check ""   {2.5acre}       "1.011714"
check ""   {98.6°F}        "37.000000"
check ""   {98.6degF}      "37.000000"
check ""   {-40degF}       "-40.000000"
check ""   {-5ft6in}       "-1.676400"
check ""   {1 floz 1 yd}   "0.914400"
check ""   {72in 72 in -}  "0.000000"
# command form: a bare unit name converts x in place
check ""   {72 in}         "1.828800"
check ""   {212 °F}        "100.000000"
check ""   {in}            "in ??? needs 1 operand
0.000000"
# plain numbers keep their reading
check ""   {1e3 1d3 +}     "2000.000000"
# bad quantities report why and leave the stack alone
check ""   {5ft3lb}        "5ft3lb ??? mixed units
0.000000"
check ""   {5ft6ft}        "5ft6ft ??? repeated unit
0.000000"
check ""   {5'6ft}         "5'6ft ??? repeated unit
0.000000"
check ""   {5ft6xx}        "5ft6xx ??? unknown unit
0.000000"
check ""   {1in2degF}      "1in2degF ??? mixed units
0.000000"
check ""   {5ft6}          "5ft6 ??? unknown unit
0.000000"
check ""   {5xx}           "5xx ???
0.000000"
# target units: 'to' / '→' sets one per kind; a unit after a quantity once
check ""   {to mm 9.4"}       "238.760000"
check ""   {→ cm 5'11"}       "180.340000"
check ""   {→km 26.2mi}       "42.164813"
check ""   {to mm 9.4" 1ft +} "543.560000"
check ""   {to g 1lb}         "453.592370"
check ""   {to mL 1pt}        "568.261250"
check ""   {to mm 7st5lb}     "46.720014"
check ""   {9.4"cm}           "23.876000"
check ""   {9.4"→mm}          "238.760000"
check ""   {to mm 9.4"m}      "0.238760"
check ""   {72 incm}          "182.880000"
check ""   {72 in→mm}         "1828.800000"
check ""   {to cm 72 in}      "182.880000"
check ""   {98.6°F°C}         "37.000000"
check ""   {9.4"kg}           "9.4\"kg ??? mixed units
0.000000"
check ""   {2 inkg}           "inkg ??? mixed units
2.000000"
check ""   {to ft 1in}        "to ft ??? unknown unit
0.025400"
check ""   {to}               "to m kg L
0.000000"
check ""   {to mm to}         "to mm kg L
0.000000"
check "-c" {to cm (72,12) in} "(182.880000,30.480000)"
# complex mode: literals push (value,0); a polar x keeps its form
check "-c" {72in}          "(1.828800,0.000000)"
check "-c" {(72,12) in}    "(1.828800,0.304800)"
check "-c" {(72,30)p in}   "(1.828800,30.000000) p"

# Numbers are checked before they are read: each of these used to be taken
# silently (2,5 as 2, 1/2 as 1, 2*3 as 3, 1+2 as 100, 2-3 as 0.002, and a
# null value pushed whatever was there before)
foreach bad {2,5 1/2 2*3 3* , 1+2 2-3 1e 1e+ 1.2.3 1;2} {
    check "" "7 $bad" "$bad ???\n7.000000"
}
check ""   {1e3 1d3 +}     "2000.000000"
check ""   {1e+2}          "100.000000"
check ""   {1e-2}          "0.010000"
check ""   {1E-3}          "0.001000"
check ""   {+5}            "5.000000"
check ""   {.5}            "0.500000"
check ""   {5.}            "5.000000"
check ""   {-.5}           "-0.500000"
check ""   {inf}           "Infinity"
check "-c" {(1,2) (1,)}    "(1,) ???\n(1.000000,2.000000)"
check "-c" {(1;2)}         "(1;2) ???\n(0.000000,0.000000)"

# Decimal comma (reports/DECIMAL-COMMA-DESIGN.md): an option, never the locale.
# ',' is the decimal mark and ';' separates complex parts and stats pairs.
check "-comma"      {2,5 2 *}        "5,000000"
check "-comma"      {fix2 1 3 /}     "0,33"
check "-comma"      {0,5 --}         "-0,500000"
check "-comma"      {,5 1e-2 +}      "0,510000"
check "-comma"      {5,5ft}          "1,676400"
check "-comma"      {98,6°F}         "37,000000"
check "-comma"      {72 in}          "1,828800"
check {-comma -c}   {(1,5;2) 2 *}    "(3,000000;4,000000)"
check {-comma -c}   {(1;90)p}        "(1,000000;90,000000) p"
check {-comma -c}   {(pi;e)}         "(3,141593;2,718282)"
check "-comma"      {{ 1,5 2,5 } ux} "    count n -> 2
    mean ux -> 2,000000
  stddev sx -> 0,500000
  median mx -> 2,000000
lower_q lqx -> 2,000000
upper_q uqx -> 2,000000"
check "-comma"      {{ 1,5;2 3;4 } cov} "    count n        -> 2
    means ux , uy  -> 2,250000 ; 3,000000
  stddevs sx , sy  -> 0,750000 ; 1,000000
  medians mx , my  -> 2,250000 ; 3,000000
lower_qs lqx , lqy -> 2,250000 ; 3,000000
upper_qs uqx , uqy -> 2,250000 ; 3,000000

Regression:  y = ax + b
   gradient a      ->1,333333
  intercept b      -> 0,000000
 covariance cov    -> 0,750000
correlation corr   -> 1,000000"
# strict: the other mode's mark is an error, never a different number
check "-comma"      {7 2.5}          "2.5 ???\n7,000000"
check "-comma"      {7 1,5,5}        "1,5,5 ???\n7,000000"
check "-comma"      {7 5.5ft}        "5.5ft ???\n7,000000"
check ""            {7 5,5ft}        "5,5ft ???\n7.000000"
check {-comma -c}   {(1,2)}          "(1,2) ???\n(0,000000;0,000000)"
check "-comma"      {{ 1,5;2;3 }}    "1,5;2;3 ???\nempty set { } -- no statistics"
check "-comma"      {5ft3lb}         "5ft3lb ??? mixed units\n0,000000"
# the mode is a command too, so it can change mid-expression
check ""            {comma 2,5 point 2 *}  "5.000000"
check ""            {comma 2,5 2 *}        "5,000000"
check "-comma"      {point 2.5 2 *}        "5.000000"

# Interactive input: lines fed on stdin to 'hp -np'. Each conversion confirms
# itself before the stack dump; expression arguments never do.
proc check_lines {opts lines ref} {
    global hp_cmd
    set input [join [concat $lines q] \n]
    set result [exec -ignorestderr -- {*}$hp_cmd -np {*}$opts << $input]
    if {$result eq $ref} {
        pass "stdin [list $lines]"
    } else {
        fail "stdin [list $lines] => '$result', expected '$ref'"
    }
}

check_lines {} {{5'11"}} "0.000000
5'11\" = 1.803400 m
1.803400"
check_lines {} {{72 in}} "0.000000
72.000000 in = 1.828800 m
1.828800"
check_lines {} {fix2 {7st5lb} {98.6 °F}} "0.000000
0.00
7st5lb = 46.72 kg
46.72
98.60 °F = 37.00 °C
37.00"
check_lines {} {{5ft3lb}} "0.000000
5ft3lb ??? mixed units
0.000000"
check_lines {} {{to mm} {9.4"} {72 incm} to} "0.000000
0.000000
9.4\" = 238.760000 mm
238.760000
72.000000 incm = 182.880000 cm
182.880000
to mm kg L
182.880000"
check_lines {} {{to q}} "0.000000
to m kg L"
# an expression argument stays quiet; later interactive lines confirm
check_lines {1gal} {{1 pt}} "4.546090
1.000000 pt = 0.568261 L
0.568261"
# comma mode: the confirmation follows the mode, and 'comma' works on a line
check_lines {-comma} {{5,5ft} {3 ft}} "0,000000
5,5ft = 1,676400 m
1,676400
3,000000 ft = 0,914400 m
0,914400"
check_lines {} {comma {2,5 2 *} point} "0.000000
0,000000
5,000000
5.000000"
# complex mode: a real value confirms, a complex one does not
check_lines {-c} {{(72,0) in} {(72,12) in}} "(0.000000,0.000000)
72.000000 in = 1.828800 m
(1.828800,0.000000)
(1.828800,0.304800)"

# Logarithms: log is ln, log10 is base 10 (lg is gone)
check ""   {100 ln}         4.605170
check ""   {100 log}        4.605170
check ""   {1000 log10}     3.000000
check ""   {8 log2}         3.000000
check ""   {100 lg}         "lg ???\n100.000000"

# BUGS.md 32: a 3-digit exponent keeps its E
check ""   {170 !}          "7.257416E+306"
check ""   {5e-100}         "500.000000E-102"
check ""   {1e-8}           "10.000000E-09"
# BUGS.md 33: plain only while the places can show a digit
check ""   {2e-7}           "200.000000E-09"
check ""   {1e-6}           "0.000001"
check ""   {fix2 0.001}     "1.00E-03"
check ""   {fix2 0.01}      "0.01"
# BUGS.md 40: fix0 is whole numbers below 1e7, engineering beyond
check ""   {fix0 2.5}       "3"
check ""   {fix0 0.3}       "0"
check ""   {fix0 1e20}      "100E+18"
check ""   {fix0 -1e20}     "-100E+18"
check ""   {fix0 1e150 1e150 *} "1E+300"
check ""   {fix0 0 ln}      "-Infinity"
check ""   {fix0 inf}       "Infinity"
check ""   {fix0 nan}       "NaN"
check "-c" {fix0 (inf,nan)} "(Infinity,NaN)"
check "-c" {fix0 (1e20,3)}  "(100E+18,3)"
# BUGS.md 39: a degrees complex angle round-trips
check ""   {2 asin sin}     "2.000000"
# BUGS.md 34: interactive lines say when real mode hides an imaginary part
check_lines {} {{-4 sqrt} {4 sqrt} {sq}} "0.000000
sqrt gives (0.000000,2.000000): complex, real mode shows the real part
0.000000
2.000000
4.000000"
check ""   {-4 sqrt}        "0.000000"
check ""   {-4 sqrt sq}     "-4.000000"
# ... and a negative real has a real odd root in real mode
check ""   {-8 3 ^/x}       "-2.000000"
check ""   {-32 5 ^/x}      "-2.000000"
check "-c" {-8 3 ^/x}       "(1.000000,1.732051)"
# BUGS.md 35: division by zero is an error, the stack unchanged
check ""   {1 0 /}          "/ ??? division by zero\n0.000000"
check ""   {0 1/}           "1/ ??? division by zero\n0.000000"
check "-c" {(1,1) (0,0) /}  "/ ??? division by zero\n(0.000000,0.000000)"
check "-c" {(1,1) (0,90)p /} "/ ??? division by zero\n(0.000000,90.000000) p"
# BUGS.md 36: a whole exponent multiplies, exactly
check "-c" {(1,1) sq ri}    "(2.000000,0.000000)"
check "-c" {(1,1) 2 ^x ri}  "(2.000000,0.000000)"
check "-c" {(1,1) cb}       "(-2.000000,2.000000)"
# BUGS.md 38/10: two-pass statistics; constant x has no regression
check ""   {{ 100000001 100000002 100000003 } sx} "    count n -> 3
    mean ux -> 100.000002E+06
  stddev sx -> 0.816497
  median mx -> 100.000002E+06
lower_q lqx -> 100.000002E+06
upper_q uqx -> 100.000002E+06"
check ""   {{ 1,2 1,3 }}    "    count n        -> 2
    means ux , uy  -> 1.000000 , 2.500000
  stddevs sx , sy  -> 0.000000 , 0.500000
  medians mx , my  -> 1.000000 , 2.500000
lower_qs lqx , lqy -> 1.000000 , 2.500000
upper_qs uqx , uqy -> 1.000000 , 2.500000

Regression: x is constant -- no fit"
check ""   {{ 1,2 2,2 3,2 } a} "    count n        -> 3
    means ux , uy  -> 2.000000 , 2.000000
  stddevs sx , sy  -> 0.816497 , 0.000000
  medians mx , my  -> 2.000000 , 2.000000
lower_qs lqx , lqy -> 1.500000 , 2.000000
upper_qs uqx , uqy -> 2.500000 , 2.000000

Regression:  y = ax + b
   gradient a      ->0.000000
  intercept b      -> 2.000000
 covariance cov    -> 0.000000
correlation corr   -> undefined, y is constant"

# --- Programs ---------------------------------------------------------------
# Recorded between 'prgm' and 'prgm'; a label's name runs it
check ""   "prgm lbl hyp sq xy sq + sqrt rtn prgm 3 4 hyp"   "5.000000"
check ""   "prgm lbl hyp sq xy sq + sqrt rtn prgm 3 4 gsb hyp" "5.000000"
# A loop with a test: the sum 1..n
set sum "prgm lbl sum st0 0 lbl top rc0 x=0 gto done + 1 m0- drop gto top lbl done drop rtn prgm"
check ""   "$sum 10 sum"    "55.000000"
check ""   "$sum 100 sum"   "5050.000000"
# A label used as a command inside a program is a call
check ""   "prgm lbl abs x<0 -- rtn lbl f abs 1 + rtn prgm -5 f 7 f +"   "14.000000"
# The end of the program is a return; a label is no barrier
check ""   "prgm lbl a 1 + lbl b 2 * prgm 3 a"   "8.000000"
check ""   "prgm lbl a 1 + lbl b 2 * prgm 3 b"   "6.000000"
# Built-in commands win over a label of the same name; gsb still reaches it
check ""   "prgm lbl sq 7 rtn prgm 3 sq"       "9.000000"
check ""   "prgm lbl sq 7 rtn prgm 3 gsb sq"   "7.000000"
# Units and 'to' work in a program as they do when typed
check ""   "prgm lbl conv to mm 1 in rtn prgm conv"  "25.400000"

# The tests: the next step runs when the test is true, is skipped when false
foreach {y x op expected} {
    1 0 x=0  1    1 2 x=0  0    1 2 x!=0 1    1 0 x!=0 0    1 0 x≠0 0
    1 -2 x<0 1    1 0 x<0  0    1 2 x>0  1    1 0 x>0  0
    1 0 x<=0 1    1 2 x<=0 0    1 0 x≤0  1    1 0 x>=0 1    1 -2 x>=0 0   1 -2 x≥0 0
    2 2 x=y  1    2 3 x=y  0    2 3 x!=y 1    2 2 x!=y 0    2 2 x≠y 0
    3 2 x<y  1    2 2 x<y  0    2 3 x>y  1    2 2 x>y  0
    2 2 x<=y 1    2 3 x<=y 0    2 2 x≤y  1    2 2 x>=y 1    3 2 x>=y 0    3 2 x≥y 0
} {
    check "" "prgm lbl t $op gto yes 0 rtn lbl yes 1 rtn prgm $y $x t" "$expected.000000"
}
# Real mode compares what it shows, the real parts; complex mode whole values
check ""   "prgm lbl t x=0 gto yes 0 rtn lbl yes 1 rtn prgm -4 sqrt t"            "1.000000"
check "-c" "prgm lbl t x=0 gto yes 0 rtn lbl yes 1 rtn prgm -4 sqrt t"            "(0.000000,0.000000)"
check "-c" "prgm lbl t x=y gto yes 0 rtn lbl yes 1 rtn prgm (1,2) (1,3) t"        "(0.000000,0.000000)"
check "-c" "prgm lbl t x=y gto yes 0 rtn lbl yes 1 rtn prgm (2,0) (2,0)p t"   "(1.000000,0.000000)"
check "-c" "prgm lbl t x<y gto yes 0 rtn lbl yes 1 rtn prgm (2,5) (1,9) t"        "(1.000000,0.000000)"
# Typed, a test changes nothing
check ""   "1 x=0 5"        "5.000000"
check ""   "x=y"            "x=y ??? needs 2 operands
0.000000"

# stop and cont; gto and rtn from the keyboard
check ""   "prgm lbl a 1 + stop 10 * rtn prgm 1 a"          "2.000000"
check ""   "prgm lbl a 1 + stop 10 * rtn prgm 1 a cont"     "20.000000"
check ""   "prgm lbl a 1 + lbl b 10 * prgm 1 gto b cont"    "10.000000"
check ""   "prgm lbl a 1 + lbl b 10 * prgm 1 gto b rtn cont" "20.000000"
check ""   "cont"           "cont ??? no program
0.000000"

# Errors stop the program at the step that failed; cont tries it again
check ""   "prgm lbl a + 2 * rtn prgm 5 a"   "+ ??? needs 2 operands
stopped at step 002 +
5.000000"
check ""   "prgm lbl a + 2 * rtn prgm 5 a 1 cont"   "+ ??? needs 2 operands
stopped at step 002 +
12.000000"
check ""   "prgm lbl a 1 frog rtn prgm a"    "frog ???
stopped at step 003 frog
1.000000"
check ""   "prgm lbl a gto nowhere prgm a"   "gto nowhere ??? no such label
stopped at step 002 gto nowhere
0.000000"
check ""   "prgm lbl a a prgm a"             "a ??? too many calls pending
stopped at step 002 a
0.000000"
check ""   "prgm lbl a gto a prgm a"         "run ??? step limit
stopped at step 001 lbl a
0.000000"
check ""   "gto zz"         "gto zz ??? no such label
0.000000"
check ""   "gsb zz"         "gsb zz ??? no such label
0.000000"
check ""   "lbl a"          "lbl a ??? only when recording
0.000000"
check ""   "3 gsb"          "gsb ??? needs a label
3.000000"
check ""   "prgm lbl a lbl a prgm 2"   "lbl a ??? label exists
2.000000"

# list and clp act in either mode and are never recorded
check ""   "list"           "no program
0.000000"
check ""   "prgm lbl a 2 * gto a gsb a stop rtn list prgm 4"   " 001 lbl a
 002 2
 003 *
 004 gto a
 005 gsb a
 006 stop
>007 rtn
4.000000"
check ""   "prgm lbl a 2 * prgm clp list 3 a"   "no program
a ???
3.000000"

# Recording line by line: the last step stands in for the stack
check_lines {} {prgm {lbl a} sq prgm {3 a}} "0.000000
prgm 000
prgm 001 lbl a
prgm 002 sq
0.000000
9.000000"
# q quits while recording
check_lines {} {prgm {lbl a}} "0.000000
prgm 000
prgm 001 lbl a"

# --- Programs, slice 2: flags, counters, pse, stepping and editing -----------
# Flags: fs? runs the next step when set, fc? when clear
set fl "prgm lbl f fs?1 10 fc?1 20 rtn prgm"
check ""   "$fl f"              "20.000000"
check ""   "$fl sf1 f"          "10.000000"
check ""   "$fl sf1 cf1 f"      "20.000000"
check ""   "$fl sf2 f"          "20.000000"
check ""   "$fl sf1 cla f"      "20.000000"
foreach n {0 9} {
    check "" "prgm lbl f fs?$n 1 rtn prgm sf$n f"   "1.000000"
    check "" "prgm lbl f fc?$n 1 rtn prgm sf$n 7 f" "7.000000"
}
# Typed, a flag test changes nothing
check ""   "fs?1 5"         "5.000000"
check ""   "sfa"            "sfa ???
0.000000"

# Counters. dse: 5 times round; isg from 1 to 3
check ""   "5 st0 prgm lbl f 0 lbl t 1 + dse0 gto t rtn prgm f"   "5.000000"
check ""   "1.003 st1 prgm lbl f 0 lbl t rc1 int + isg1 gto t rtn prgm f"   "6.000000"
check ""   "1.003 st1 prgm lbl f 0 lbl t rc1 int + isg1 gto t rtn prgm f rc1"   "4.003000"
# a step other than 1; dse stops at the limit
check ""   "fix5 0.01002 st2 prgm lbl f 0 lbl t 1 + isg2 gto t rtn prgm f rc2"   "12.01002"
check ""   "fix5 10.00203 st2 prgm lbl f 0 lbl t 1 + dse2 gto t rtn prgm f rc2"  "1.00203"
check ""   "fix5 10.00203 st2 prgm lbl f 0 lbl t 1 + dse2 gto t rtn prgm f"      "3.00000"
# the fraction is read to the nearest fifth place: 1.01 is a limit of 10
check ""   "1.01 st3 prgm lbl f 0 lbl t 1 + isg3 gto t rtn prgm f"   "10.000000"
# typed, the memory changes and nothing is skipped
check ""   "fix3 5 st0 dse0 7 rc0"      "4.000"
check ""   "fix3 5 st0 isg0 rc0"        "6.000"
# a negative count, through zero
check ""   "fix3 -2.005 st3 isg3 rc3 isg3 rc3 isg3 rc3"   "1.005"
check ""   "fix3 -2.005 st3 isg3 isg3 rc3"                "0.005"
check ""   "fix3 0.005 st3 dse3 rc3"                      "-1.005"
# complex: the real part is the counter, the imaginary part is kept
check "-c" "fix3 (2.005,7) st0 isg0 rc0"   "(3.005,7.000)"
check ""   "1e11 st4 isg4 cl"   "isg4 ??? not a counter
0.000000"

# pse shows the stack as the program runs
check ""   "prgm lbl f 1 pse 2 pse + rtn prgm f"   "1.000000
2.000000
3.000000"
check ""   "4 pse"          "4.000000
4.000000"

# sst applies one step and bst goes back one; both show the step
check ""   "prgm lbl f 1 2 + rtn prgm gto f sst sst sst sst"   "step 001 lbl f
step 002 1
step 003 2
step 004 +
3.000000"
check ""   "prgm lbl f 1 2 + rtn prgm sst sst bst sst sst sst"   "step 001 lbl f
step 002 1
step 002 1
step 002 1
step 003 2
step 004 +
3.000000"
# past the last step is the program's end, then round to the top
check ""   "prgm 1 2 prgm sst sst sst sst +"   "step 001 1
step 002 2
step 003 rtn
step 001 1
3.000000"
check ""   "prgm 1 prgm bst"    "step 000
0.000000"
# sst into a test honours it
check ""   "prgm x=0 5 6 prgm 1 sst sst"   "step 001 x=0
step 003 6
6.000000"
check ""   "sst"            "sst ??? no program
0.000000"
check ""   "bst"            "bst ??? no program
0.000000"

# Editing: steps go in after the pointer, which 'at' moves
check ""   "prgm lbl a 1 + rtn at 1 2 * list prgm 3 a"   " 001 lbl a
 002 2
>003 *
 004 1
 005 +
 006 rtn
7.000000"
check ""   "prgm lbl a 1 + rtn at 0 9 list prgm"   ">001 9
 002 lbl a
 003 1
 004 +
 005 rtn
0.000000"
check ""   "prgm lbl a 1 + rtn at 0 list prgm"   " 001 lbl a
 002 1
 003 +
 004 rtn
0.000000"
# at a label; a number comes before a label of the same name
check ""   "prgm lbl a 1 + lbl b 2 * at a 10 * prgm 3 a"   "62.000000"
check ""   "prgm 5 lbl 1 6 at 1 del list prgm"   " 001 lbl 1
 002 6
0.000000"
# del takes the step at the pointer; the pointer moves back
check ""   "prgm lbl a 1 + 5 * rtn at 3 del del list prgm 3 a"   ">001 lbl a
 002 5
 003 *
 004 rtn
15.000000"
check ""   "prgm lbl a 1 + frog rtn at 4 del prgm 3 a"   "4.000000"
# a deleted label's name is free again
check ""   "prgm lbl a 1 at a del lbl a 2 prgm a"   "1.000000"
# sst and bst move the pointer when recording, and stop at the ends
check ""   "prgm 1 2 3 bst bst 9 sst sst sst 8 bst bst bst bst bst bst 7 list prgm"   ">001 7
 002 1
 003 9
 004 2
 005 3
 006 8
0.000000"
# prgm always starts at the end
check ""   "prgm 1 2 at 0 prgm prgm 3 list prgm"   " 001 1
 002 2
>003 3
0.000000"
# changing the program ends a stopped run: cont starts from the top
check ""   "prgm lbl a 1 stop 2 rtn prgm a prgm 9 prgm cont +"   "2.000000"
check ""   "prgm lbl a 1 stop 2 rtn prgm a prgm list prgm cont" " 001 lbl a
 002 1
 003 stop
 004 2
>005 rtn
2.000000"
# errors
check ""   "prgm 1 at 5 at zz at 0 del prgm"   "at 5 ??? no such step
at zz ??? no such label
del ??? no step
0.000000"
check ""   "del at 3"       "del ??? only when recording
at 3 ??? only when recording
0.000000"
check ""   "prgm 1 at"      "at ??? needs a step or a label
prgm 001 1"
# while recording, the step at the pointer stands in for the stack
check_lines {} {prgm {lbl a 1 +} {at 1} {2 *} bst del prgm {3 4 a}} "0.000000
prgm 000
prgm 003 +
prgm 001 lbl a
prgm 003 *
prgm 002 2
prgm 001 lbl a
0.000000
13.000000"

# --- Programs, slice 3: a live session, and the listing for the window -------

# Lines from a pipe are all waiting from the start, so without -w they must
# not stop a program: this one runs 20000 steps with a line still to come
check_lines {} {{5000 st0 prgm lbl f 0 lbl t 1 + dse0 gto t rtn prgm} f {2 *}} "0.000000
5000.000000
5000.000000
10000.000000"

# -w: the listing is sent when the program, the edit pointer or the stopped
# step has changed, and not otherwise
check_lines {-w} {{prgm lbl a 1 +} {at 1} 5 prgm 7 {clp}} "0.000000
@begin rec
@ 001 lbl a
@ 002 1
@>003 +
@end
prgm 003 +
@begin rec
@>001 lbl a
@ 002 1
@ 003 +
@end
prgm 001 lbl a
@begin rec
@ 001 lbl a
@>002 5
@ 003 1
@ 004 +
@end
prgm 002 5
@begin run
@ 001 lbl a
@ 002 5
@ 003 1
@ 004 +
@end
0.000000
7.000000
@begin run
@end
7.000000"
check_lines {-w} {{prgm lbl a 1 + stop 2 + rtn prgm} {1 a} cont} "0.000000
@begin run
@ 001 lbl a
@ 002 1
@ 003 +
@ 004 stop
@ 005 2
@ 006 +
@ 007 rtn
@end
0.000000
@begin run
@ 001 lbl a
@ 002 1
@ 003 +
@ 004 stop
@>005 2
@ 006 +
@ 007 rtn
@end
2.000000
@begin run
@ 001 lbl a
@ 002 1
@ 003 +
@ 004 stop
@ 005 2
@ 006 +
@ 007 rtn
@end
4.000000"

# `make wintest` runs hp.exe through podman and wine, where its standard input
# is not a Windows pipe and cannot be looked into: the checks that depend on
# a line being seen while a program runs are skipped there, and say so.
set sees_input [expr {$hp_cmd eq {./hp}}]

# A live session: hp -w on a pipe, each line sent after a wait in ms. Returns
# what hp wrote and how long it all took. A session that only makes sense if
# hp sees its input (needs_input) is not run where it cannot.
proc live {script {needs_input 0}} {
    global hp_cmd sees_input
    if {$needs_input && !$sees_input} { return {{} 0} }
    set f [open "|[list {*}$hp_cmd -np -w]" r+]
    fconfigure $f -buffering line -encoding utf-8
    set t0 [clock milliseconds]
    foreach {ms line} $script {
        after $ms
        puts $f $line
    }
    puts $f q
    set out [read $f]
    catch {close $f}
    return [list $out [expr {[clock milliseconds] - $t0}]]
}

proc check_live {what cond {needs_input 0}} {
    global sees_input
    if {$needs_input && !$sees_input} {
        puts "SKIP: live: $what (hp cannot see waiting input through this command)"
        return
    }
    if {[uplevel 1 [list expr $cond]]} {
        pass "live: $what"
    } else {
        fail "live: $what; hp wrote '[uplevel 1 {set out}]' in [uplevel 1 {set ms}] ms"
    }
}

# A line sent while a program runs stops it; cont carries on from there.
# The program counts in memory 0, which the stopping line recalls.
lassign [live {0 {prgm lbl a 1 m0+ gto a prgm} 0 a 500 rc0 200 cont 500 rc0 200 {}} 1] out ms
set xs [regexp -all -inline -line {^\d+\.000000$} $out]
check_live "a line stops a running program" {[regexp -all {stopped at step 00[1-4] } $out] == 2} 1
check_live "and not by the step limit" {![string match *limit* $out]} 1
check_live "cont carries on from where it stopped" {[lindex $xs 5] > [lindex $xs 3] && [lindex $xs 3] > 0} 1
check_live "the stopped step is marked in the listing" {[regexp -all -line {^@>00[1-4] } $out] == 2} 1

# The line that stopped the program is then obeyed as usual
lassign [live {0 {prgm lbl a gto a prgm} 0 a 500 {3 4 +}} 1] out ms
check_live "the line that stops a program is obeyed" \
    {[string match "*stopped at step 00*" $out] && [string match "*\n7.000000\n" $out]} 1

# pse waits a second in a live session, unless a line arrives first
lassign [live {0 {prgm lbl p 1 pse 2 pse + rtn prgm} 0 p 2500 {}}] out ms
check_live "pse pauses and the program finishes" \
    {[string match "*\n1.000000\n2.000000\n3.000000\n" $out] && $ms >= 2500}
lassign [live {0 {prgm lbl p 1 pse 2 pse + rtn prgm} 0 p 300 5}] out ms
check_live "a line during a pause stops the program" \
    {[string match "*\n1.000000\nstopped at step 004 2\n*" $out] && [string match "*\n5.000000\n" $out] && $ms < 1500} 1
lassign [live {0 {prgm lbl p 1 pse 2 + rtn prgm} 0 sst 0 sst 0 sst 0 sst 0 sst 0 sst}] out ms
check_live "pse does not pause under sst" {[string match "*\n3.000000\n" $out] && $ms < 900}

# --- Programs, slice 4a: the index memory and the indirect forms -------------

# i is a memory like the others
check {} "3 sti rci" "3.000000"
check {} "3 sti 2 mi+ rci" "5.000000"
check {} "3 sti 2 mi- rci" "1.000000"
check {} "3 sti 2 mi* rci" "6.000000"
check {} "3 sti 2 mi/ rci" "1.500000"
check {} "3 sti 8 swi rci" "8.000000"
check {} "3 sti 8 swi" "3.000000"
check {} "3 sti cli rci" "0.000000"
check {} "3 sti cla rci" "0.000000"
check {} "complex (1,2) sti rci" "(1.000000,2.000000)"
check {} "1.5 sti 2 st1 msh" "  0: 0.000000
  1: 2.000000
  2: 0.000000
  3: 0.000000
  4: 0.000000
  5: 0.000000
  6: 0.000000
  7: 0.000000
  8: 0.000000
  9: 0.000000
  i: 1.500000
2.000000"

# (i) is the memory whose number is in i
check {} "5 sti 7 st(i) rc5" "7.000000"
check {} "9 st4 4 sti rc(i)" "9.000000"
check {} "2 sti 10 st2 4 m(i)+ rc2" "14.000000"
check {} "2 sti 10 st2 4 m(i)- rc2" "6.000000"
check {} "2 sti 10 st2 4 m(i)* rc2" "40.000000"
check {} "2 sti 10 st2 4 m(i)/ rc2" "2.500000"
check {} "0 sti 6 st0 1 sw(i) rc0" "1.000000"
check {} "9 sti 6 st9 cl(i) rc9" "0.000000"
check {} "2.9 sti 6 st2 rc(i)" "6.000000"
check {} "complex (3,8) sti 6 st3 rc(i)" "(6.000000,0.000000)"
check {} "2 sti 3.005 st2 isg(i) rc2" "4.005000"
check {} "2 sti 3 st2 dse(i) rc2" "2.000000"
check {} "4 sti isgi rci" "5.000000"
check {} "12 sti rc(i)" "rc(i) ??? no memory 12
12.000000"
check {} "10 sti 1 st(i)" "st(i) ??? no memory 10
1.000000"
check {} "-1 sti cl(i)" "cl(i) ??? no memory -1
-1.000000"
check {} "1e20 sti rc(i) fix0" "rc(i) ??? no memory ?
100E+18"
check {} "cla st(i)" "st(i) ??? needs 1 operand
0.000000"

# Counting in i and working through the memories with (i)
check {} "10 st1 20 st2 30 st3 prgm lbl sum 0 lbl t rc(i) + dsei gto t rtn prgm 3 sti sum" "60.000000"

# gto (i) and gsb (i) go to the label named by the number in i
check {} "prgm lbl pick sti gsb (i) rtn lbl 1 10 rtn lbl 2 20 rtn lbl 3 30 rtn prgm 2 pick" "20.000000"
check {} "prgm lbl a gto (i) lbl 1 10 rtn lbl 2 20 rtn prgm 1 sti a" "10.000000"
check {} "prgm lbl 3 100 rtn prgm 3.7 sti gsb (i)" "100.000000"
check {} "prgm lbl 3 100 rtn prgm 3 sti gto (i) cont" "100.000000"
check {} "prgm lbl a gto (i) prgm 7 sti a" "gto (i) ??? no such label 7
stopped at step 002 gto (i)
7.000000"
check {} "4 sti gsb (i)" "gsb (i) ??? no such label 4
4.000000"
check {} "prgm lbl a gsb (i) lbl 2 42 prgm list" "001 lbl a
002 gsb (i)
003 lbl 2
004 42
0.000000"
check {} "prgm lbl (i) prgm list" "lbl (i) ??? not a label name
no program
0.000000"

# --- Programs, slice 4b: solve and integ --------------------------------------

# solve: the guesses in y and x are a bracket; the root is left in x, the
# estimate before it in y and the function there in z
check {} "prgm lbl f sq 2 - rtn prgm 1 2 solve f" "1.414214"
check {} "prgm lbl f sq 2 - rtn prgm 2 1 solve f" "1.414214"
check {} "prgm lbl f sq 2 - rtn prgm -2 -1 solve f" "-1.414214"
check {} "prgm lbl f sq 2 - rtn prgm 1 2 solve f r" "1.414214"
check {} "prgm lbl f 3 - rtn prgm 3 5 solve f r r" "0.000000"
check {} "prgm lbl f sq 1 - * 1 - rtn prgm 1 2 solve f" "1.324718"
check {} "radians prgm lbl f cos rtn prgm 1 2 solve f 2 *" "3.141593"
# no change of sign between the guesses: the search goes outward
check {} "prgm lbl f sq 2 - rtn prgm 3 4 solve f" "1.414214"
check {} "prgm lbl f exp 5 - rtn prgm 0 0 solve f exp" "5.000000"
# a root of high order takes longer than the search may
check {} "prgm lbl f cb rtn prgm -1 2 solve f 1e9 * nint" "0.000000"
# what was under the guesses is kept
check {-v} "prgm lbl f 3 - rtn prgm 8 9 3 5 solve f" "t: 8.000000
s: 9.000000
z: 0.000000
y: 5.000000
x: 3.000000"
# failures leave the stack as it was
check {} "prgm lbl f sq 1 + rtn prgm 1 2 solve f +" "solve f ??? no root
3.000000"
check {} "1 2 solve nope" "solve nope ??? no such label
2.000000"
check {} "prgm lbl f sq rtn prgm cla 1 solve f" "solve f ??? needs 2 operands
1.000000"
check {} "solve" "solve ??? needs a label
0.000000"
check {} "prgm lbl f ln rtn prgm -3 -2 solve f +" "solve f ??? needs a real value
-5.000000"
check {} "prgm lbl f drop drop drop drop drop rtn prgm 1 2 solve f +" "solve f ??? needs a real value
3.000000"
check {} "prgm lbl f 1 0 / rtn prgm 1 2 solve f +" "/ ??? division by zero
3.000000"
check {} "prgm lbl f sq 2 - stop rtn prgm 1 2 solve f +" "stop ??? inside solve or integ
3.000000"
check {} "prgm lbl f gsb f rtn prgm 1 2 solve f +" "f ??? too many calls pending
3.000000"
# by the label whose number is in i
check {} "prgm lbl 3 sq 2 - rtn prgm 3 sti 1 2 solve (i)" "1.414214"
check {} "3 sti 1 2 solve (i)" "solve (i) ??? no such label 3
2.000000"

# solve as a step: the program carries on after it, and stops at it when
# it fails
check {} "prgm lbl f sq 2 - rtn lbl go 1 2 solve f 10 * rtn prgm go" "14.142136"
check {} "prgm lbl f sq rc0 - rtn lbl root st0 drop 0 rc0 1 + solve f rtn prgm 9 root" "3.000000"
check {} "prgm lbl f sq 1 + rtn lbl go 1 2 solve f 5 rtn prgm go" "solve f ??? no root
stopped at step 009 solve f
2.000000"
check {} "prgm lbl f 0 / rtn lbl go 1 2 solve f 5 rtn prgm go +" "/ ??? division by zero
stopped at step 008 solve f
3.000000"
check {} "prgm lbl f sq 2 - rtn lbl go 1 2 solve f 10 * rtn prgm list" "001 lbl f
002 sq
003 2
004 -
005 rtn
006 lbl go
007 1
008 2
009 solve f
010 10
011 *
012 rtn
0.000000"
# one step under sst; a stopped program is not disturbed by a solve typed
check_lines {} {{prgm lbl f sq 2 - rtn lbl go 1 2 solve f 10 * rtn prgm} {gto go} sst sst sst sst sst} "0.000000
0.000000
0.000000
step 006 lbl go
0.000000
step 007 1
1.000000
step 008 2
2.000000
step 009 solve f
1.414214
step 010 10
10.000000"
check_lines {} {{prgm lbl f sq 2 - rtn lbl go 7 stop 1 + rtn prgm} go {cl 1 2 solve f} {cl 7 cont}} "0.000000
0.000000
7.000000
1.414214
8.000000"

# integ: lower limit in y, upper in x; the integral in x, its error in y
check {} "radians prgm lbl f sin rtn prgm 0 pi integ f" "2.000000"
check {} "radians prgm lbl f sin rtn prgm pi 0 integ f" "-2.000000"
check {} "prgm lbl f 1/ rtn prgm 1 e integ f fix9" "1.000000000"
check {} "prgm lbl f sq 1 + 1/ 4 * rtn prgm 0 1 integ f fix9" "3.141592654"
check {} "prgm lbl f sqrt rtn prgm 0 1 integ f" "0.666667"
check {} "prgm lbl f sq rtn prgm 0 3 integ f r 1e-9 - x<0 drop" "9.000000"
check {} "prgm lbl f sq rtn prgm 2 2 integ f" "0.000000"
check {-v} "prgm lbl f drop 1 rtn prgm 8 9 2 7 integ f" "s: 8.000000
z: 9.000000
y: 0.000000
x: 5.000000"
check {} "prgm lbl f 1/ rtn prgm 0 1 integ f +" "integ f ??? did not converge
1.000000"
check {} "prgm lbl f ln rtn prgm -2 -1 integ f +" "integ f ??? needs a real value
-3.000000"
check {} "0 1 integ nope" "integ nope ??? no such label
1.000000"
check {} "prgm lbl f sq rtn lbl go 0 3 integ f 1 + rtn prgm go" "10.000000"
# one inside another: the double integral of sin(xy) over the unit square,
# and a root of an integral
check {} "radians prgm lbl in rc0 * sin rtn lbl out st0 drop 0 1 integ in rtn prgm 0 1 integ out" "0.239812"
check {} "prgm lbl f 2 * rtn lbl area st1 drop 0 rc1 integ f 9 - rtn prgm 1 5 solve area" "3.000000"

# In a live session a line stops a solve or an integ like any program; it
# is abandoned, with the stack as it was. The function is slow (a million
# turns of a loop) but well inside the step limit, and has no root.
set slow {lbl f sq 1 + st1 drop 1e6 st0 lbl t dse0 gto t rc1 rtn}
lassign [live [list 0 "prgm $slow prgm" 0 {2 5 integ f} 500 + 200 {}] 1] out ms
check_live "a line stops an integ typed" {[string match "*\nstopped in integ f\n*" $out]} 1
check_live "and the stack is as it was" {[string match "*\n7.000000\n" $out]} 1
lassign [live [list 0 "prgm $slow lbl go 2 5 solve f 1 rtn prgm" 0 go 500 + 200 {}] 1] out ms
check_live "a line stops a solve step" {[string match "*\nstopped at step 017 solve f\n*" $out]} 1
check_live "the program stands at the step, the stack as it was" \
    {[regexp -line {^@>017 solve f$} $out] && [string match "*\n7.000000\n" $out]} 1

# --- Matrices, slice 1: a matrix as a value -----------------------------------

# entry: brackets are tokens wherever they stand; shown on one line as typed
check {} "\[ \[1 2] \[3 4] ]" "\[ \[1.000000 2.000000] \[3.000000 4.000000] ]"
check {} "\[\[1 2]\[3 4]]" "\[ \[1.000000 2.000000] \[3.000000 4.000000] ]"
check {} "fix0 \[\[1]]" "\[ \[1] ]"
check {} "fix0 \[\[1 2 3]]" "\[ \[1 2 3] ]"
check {} "fix0 \[\[1]\[2]\[3]]" "\[ \[1] \[2] \[3] ]"
check {} "fix2 \[\[1 pi]\[e -2.5]]" "\[ \[1.00 3.14] \[2.72 -2.50] ]"
check {-c} "\[\[1 (0,1)]\[(2,-3) 4]]" "\[ \[(1.000000,0.000000) (0.000000,1.000000)] \[(2.000000,-3.000000) (4.000000,0.000000)] ]"
check {-comma} "\[\[1,5 2]]" "\[ \[1,500000 2,000000] ]"
check {-c -comma} "\[\[(1,5;2) 2]]" "\[ \[(1,500000;2,000000) (2,000000;0,000000)] ]"
check {-v} "7 \[\[1 2]] 8" "z: 7.000000
y: \[ \[1.000000 2.000000] ]
x: 8.000000"
# a flat list is still statistics, and a matrix leaves the statistics alone
check {} "{ 1 2 3 } \[\[9 9]] drop ux" "    count n -> 3
    mean ux -> 2.000000
  stddev sx -> 0.816497
  median mx -> 2.000000
lower_q lqx -> 1.500000
upper_q uqx -> 2.500000
2.000000"
# a long line
check {} "fix0 \[\[1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40]] dim" "40"

# mistakes give the matrix up, and the rest of it is passed over
check {} "\[\[1 2]\[3]] 7" "] ??? ragged matrix
7.000000"
check {} "\[\[1 2]\[3 x]\[5 6]] 7" "x ??? not a number
7.000000"
check {} "\[\[1 \[2]]\[3 4]] 7" "\[ ??? inside a row
7.000000"
check {} "\[\[1 2] 5 \[3 4]] 7" "5 ??? outside a row
7.000000"
check {} "\[\[]] 7" "] ??? empty row
7.000000"
check {} "\[\[1 (1,2)]] 7" "(1,2) ??? not a number
7.000000"
check {} "\[\[1 2]" "= ??? matrix not closed
0.000000"

# a single row needs no brackets of its own
check {} "fix0 \[1 2 3]" "\[ \[1 2 3] ]"
check {} "fix0 \[ 1 2 3 ] T" "\[ \[1] \[2] \[3] ]"
check {-c} "fix0 \[(1,2) 3]" "\[ \[(1,2) (3,0)] ]"
check {} "fix0 \[\[1 2]\[3 4]] \[5 6] T *" "\[ \[17] \[39] ]"
check {} "\[ ] 7" "] ??? empty matrix
7.000000"
check {} "\[1 \[2] 3] 7" "\[ ??? inside a row
7.000000"
check {} "\[1 x 3] 7" "x ??? not a number
7.000000"
check {} "\[x 3] 7" "x ??? not a number
7.000000"
check {} "\[1 2" "= ??? matrix not closed
0.000000"
check_lines {} [list "fix0 \[1 2" "3]"] "0.000000
2
\[ \[1 2 3] ]"
# braces are for statistics: a matrix in them is refused and passed over
check {} "{{1 2}{3 4}} 7" "{ ??? a matrix is entered as \[ \[1 2] \[3 4] ]
7.000000"
check {} "\[ { 1 } ] 7" "{ ??? not a number
7.000000"
check_lines {} [list "{{1 2}" "5"] "0.000000
{ ??? a matrix is entered as \[ \[1 2] \[3 4] ]
0.000000
5.000000"

# over several lines: the rows so far are counted; a mistake is not carried
# to the next line
check_lines {} [list "\[\[1 2]" "\[3 4]" "]" "\[\[1 2]\[3 x]" "5 ]"] "0.000000
1
2
\[ \[1.000000 2.000000] \[3.000000 4.000000] ]
x ??? not a number
\[ \[1.000000 2.000000] \[3.000000 4.000000] ]
] ???
5.000000"

# building
check {} "fix0 3 idn" "\[ \[1 0 0] \[0 1 0] \[0 0 1] ]"
check {} "fix0 2 3 zero" "\[ \[0 0 0] \[0 0 0] ]"
check {} "fix0 7 2 3 zero drop" "7"
check {} "0 idn" "idn ??? needs a whole size from 1 to 1000
0.000000"
check {} "2.5 idn" "idn ??? needs a whole size from 1 to 1000
2.500000"
check {} "2 1001 zero" "zero ??? needs a whole size from 1 to 1000
1001.000000"
check {} "cla 3 zero" "zero ??? needs 2 operands
3.000000"
check {} "\[\[1]] idn drop" "idn ??? not for a matrix
0.000000"

# T and dim
check {} "fix0 \[\[1 2 3]\[4 5 6]] T" "\[ \[1 4] \[2 5] \[3 6] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] T T" "\[ \[1 2 3] \[4 5 6] ]"
check {-c} "fix0 \[\[(1,2) 3]] T" "\[ \[(1,2)] \[(3,0)] ]"
check {-v} "\[\[1 2 3]\[4 5 6]] fix0 dim" "z: \[ \[1 2 3] \[4 5 6] ]
y: 2
x: 3"
check {} "5 T" "T ??? needs a matrix
5.000000"
check {} "cla dim" "dim ??? needs 1 operand
0.000000"

# moved and stored like a number
check {} "fix0 \[\[1 2]] ^ T xy drop" "\[ \[1] \[2] ]"
check {-v} "fix0 \[\[1 2]] 5 xy R r" "y: 5
x: \[ \[1 2] ]"
check {} "fix0 \[\[1 2]] clx" "0"
check {} "fix0 \[\[1 2]\[3 4]] st3 cl rc3 T" "\[ \[1 3] \[2 4] ]"
check {} "fix0 \[\[1 2]] sti 5 swi rci" "5"
check {} "fix0 \[\[1 2]] sti 5 swi" "\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] st2 cl2 rc2" "0"
check {} "fix0 2 sti \[\[7 8]] st(i) cl rc2" "\[ \[7 8] ]"
check {} "fix0 \[\[1 2]] st1 cla rc1" "0"
check {} "fix0 \[\[1 2]] st1 msh" "  0: 0
  1: \[ \[1 2] ]
  2: 0
  3: 0
  4: 0
  5: 0
  6: 0
  7: 0
  8: 0
  9: 0
  i: 0
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]\[3 4]] radians degrees" "\[ \[1 2] \[3 4] ]"

# everything that works on numbers refuses a matrix; a number above or
# below one is not affected
check {} "fix0 \[\[1 2]] gamma" "gamma ??? not for a matrix
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] 3 %" "% ??? not for a matrix
3"
check {} "fix0 \[\[1 2]] x=0" "x=0 ??? not for a matrix
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] 3 x=y" "x=y ??? not for a matrix
3"
check {} "fix0 \[\[1 2]] in" "in ??? not for a matrix
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] int" "int ??? not for a matrix
\[ \[1 2] ]"
check {-c} "fix0 \[\[1 2]] to_pol" "to_pol ??? not for a matrix
\[ \[(1,0) (2,0)] ]"
check {-v} "fix0 \[\[1 2]] 3 sq" "y: \[ \[1 2] ]
x: 9"
check {} "fix0 \[\[1 2]] st1 4 m1+" "m1+ ??? not for a matrix
4"
check {} "fix0 4 st1 \[\[1 2]] m1+ rc1" "m1+ ??? not for a matrix
4"
check {} "fix0 \[\[1 2]] st1 isg1" "isg1 ??? not a counter
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] sti 5 st(i)" "st(i) ??? no memory ?
5"
check {} "prgm lbl f drop \[\[1]] rtn prgm 1 2 solve f +" "solve f ??? needs a real value
3.000000"
check {} "prgm lbl f rtn prgm \[\[1]] 2 solve f drop" "solve f ??? not for a matrix
\[ \[1.000000] ]"

# --- Matrices, slice 2: arithmetic --------------------------------------------

# + and - element by element, on two matrices of the same shape
check {} "fix0 \[\[1 2]\[3 4]] \[\[5 6]\[7 8]] +" "\[ \[6 8] \[10 12] ]"
check {} "fix0 \[\[1 2]\[3 4]] \[\[5 6]\[7 8]] -" "\[ \[-4 -4] \[-4 -4] ]"
check {} "fix0 \[\[1 2]\[3 4]] \[\[5 6]\[7 8]] \u2212" "\[ \[-4 -4] \[-4 -4] ]"
check {-v} "fix0 9 \[\[1 2]] \[\[3 4]] +" "y: 9
x: \[ \[4 6] ]"
check {} "fix0 \[\[1 2]] \[\[1 2 3]] +" "+ ??? matrices differ in shape
\[ \[1 2 3] ]"
check {} "fix0 \[\[1 2]] \[\[1]\[2]] -" "- ??? matrices differ in shape
\[ \[1] \[2] ]"
check {} "fix0 \[\[1 2]] 3 +" "+ ??? needs two matrices
3"
check {} "fix0 3 \[\[1 2]] -" "- ??? needs two matrices
\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] +" "+ ??? needs 2 operands
\[ \[1 2] ]"

# * is the matrix product, y times x; a number scales
check {} "fix0 \[\[1 2]\[3 4]] \[\[5 6]\[7 8]] *" "\[ \[19 22] \[43 50] ]"
check {} "fix0 \[\[5 6]\[7 8]] \[\[1 2]\[3 4]] *" "\[ \[23 34] \[31 46] ]"
check {} "fix0 \[\[1 2]\[3 4]] \[\[5 6]\[7 8]] \u00d7" "\[ \[19 22] \[43 50] ]"
check {} "fix0 \[\[1 2 3]] \[\[4]\[5]\[6]] *" "\[ \[32] ]"
check {} "fix0 \[\[4]\[5]\[6]] \[\[1 2 3]] *" "\[ \[4 8 12] \[5 10 15] \[6 12 18] ]"
check {} "fix0 \[\[1 2]\[3 4]] 2 idn *" "\[ \[1 2] \[3 4] ]"
check {} "fix0 \[\[1 2]] \[\[1 2]] *" "* ??? columns of y differ from rows of x
\[ \[1 2] ]"
check {} "fix0 3 \[\[1 2]] *" "\[ \[3 6] ]"
check {} "fix0 \[\[1 2]] 3 *" "\[ \[3 6] ]"
check {-c} "fix0 \[\[1 (0,1)]] (0,1) *" "\[ \[(0,1) (-1,0)] ]"
check {-c} "fix0 (2,0) to_pol \[\[1 2]] *" "\[ \[(2,0) (4,0)] ]"

# / by a number scales
check {} "fix2 \[\[1 2]] 4 /" "\[ \[0.25 0.50] ]"
check {} "fix0 \[\[2 4]] 2 \u00f7" "\[ \[1 2] ]"
check {} "fix0 \[\[1 2]] 0 /" "/ ??? division by zero
0"

# ^x raises a square matrix to a whole power (other powers: slice 8)
check {} "fix0 \[\[1 2]\[3 4]] 2 ^x" "\[ \[7 10] \[15 22] ]"
check {} "fix0 \[\[1 2]\[3 4]] 3 ^x" "\[ \[37 54] \[81 118] ]"
check {} "fix0 \[\[1 2]\[3 4]] 1 ^x" "\[ \[1 2] \[3 4] ]"
check {} "fix0 \[\[1 2]\[3 4]] 0 ^x" "\[ \[1 0] \[0 1] ]"
check {} "fix0 \[\[1 1]\[1 0]] 30 ^x" "\[ \[1346269 832040] \[832040 514229] ]"
check {} "fix0 \[\[1 2 3]] 2 ^x" "^x ??? needs a square matrix
2"
check {} "fix0 \[\[1 2]] \[\[1 2]] ^x" "^x ??? not for a matrix
\[ \[1 2] ]"

# -- negates and _ conjugates; T _ is the Hermitian transpose
check {} "fix0 \[\[1 -2]\[3 4]] --" "\[ \[-1 2] \[-3 -4] ]"
check {-c} "fix0 \[\[1 (0,1)]] _" "\[ \[(1,0) (0,-1)] ]"
check {-c} "fix0 \[\[1 (0,1)]] T _" "\[ \[(1,0)] \[(0,-1)] ]"
check {} "fix0 \[\[1 -2]] _" "\[ \[1 -2] ]"

# the Hermitian conjugate, typed as the dagger or H: T _ in one step; a
# number is conjugated
check {-c} "fix0 \[\[1 (0,1)]] \u2020" "\[ \[(1,0)] \[(0,-1)] ]"
check {-c} "fix0 \[\[1 (0,1)]] H" "\[ \[(1,0)] \[(0,-1)] ]"
check {-c} "fix0 \[\[(1,2) 3]\[4 (5,-6)]] H" "\[ \[(1,-2) (4,0)] \[(3,0) (5,6)] ]"
check {} "fix0 \[\[1 2]\[3 4]] H" "\[ \[1 3] \[2 4] ]"
check {} "fix0 \[\[1 2 3]] \u2020" "\[ \[1] \[2] \[3] ]"
check {-c} "fix0 (3,4) H" "(3,-4)"
check {-c} "fix0 (3,4) \u2020" "(3,-4)"
check {} "fix0 5 H" "5"
check {} "prgm lbl a H rtn prgm fix0 \[\[1 2]] gsb a" "\[ \[1] \[2] ]"
check {-v} "fix0 7 \[\[1 2]] --" "y: 7
x: \[ \[-1 -2] ]"

# from memories, and in a program
check {} "fix0 \[\[1 2]\[3 4]] st1 \[\[0 1]\[1 0]] st2 rc1 rc2 * rc2 rc1 * -" "\[ \[-1 -3] \[3 1] ]"
check {} "fix0 prgm lbl a ^ * rtn prgm \[\[1 2]\[3 4]] a" "\[ \[7 10] \[15 22] ]"

# --- Matrices, slice 3: inverse, solution, determinant ------------------------

# 1/ is the inverse
check {} "fix2 \[\[1 2]\[3 4]] 1/" "\[ \[-2.00 1.00] \[1.50 -0.50] ]"
check {} "fix0 \[\[0 1]\[1 0]] 1/" "\[ \[0 1] \[1 0] ]"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] 1/" "\[ \[0 0 1] \[-2 1 3] \[3 -1 -5] ]"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] ^ 1/ *" "\[ \[1 0 0] \[0 1 0] \[0 0 1] ]"
check {-c} "fix2 \[\[(0,1) 0]\[0 2]] 1/" "\[ \[(0.00,-1.00) (0.00,0.00)] \[(0.00,0.00) (0.50,0.00)] ]"
check {} "fix2 \[\[4]] 1/" "\[ \[0.25] ]"
# of a matrix with no inverse, singular or not square: the pseudo-inverse
check {} "fix4 \[\[1 2]\[2 4]] 1/" "\[ \[0.0400 0.0800] \[0.0800 0.1600] ]"
check {} "fix0 \[\[0 0]\[0 0]] 1/" "\[ \[0 0] \[0 0] ]"
check {} "fix4 \[\[1 2 3]] 1/" "\[ \[0.0714] \[0.1429] \[0.2143] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] 1/" "\[ \[-1.3333 -0.3333 0.6667] \[1.0833 0.3333 -0.4167] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] ^ 1/ xy * 2 idn - norm 1 +" "1.0000"
check {} "fix4 \[\[1 2]\[2 4]] ^ 1/ pinv - norm 1 +" "1.0000"
check {} "fix0 \[\[1e-20 0]\[0 1e-20]] 1/ 1e-20 *" "\[ \[1 0] \[0 1] ]"

# B A / is the X with A X = B; a number over a matrix scales the inverse
check {} "fix2 \[\[5]\[6]] \[\[1 2]\[3 4]] /" "\[ \[-4.00] \[4.50] ]"
check {} "fix0 \[\[4]\[5]\[6]] \[\[2 1 1]\[1 3 2]\[1 0 0]] /" "\[ \[6] \[15] \[-23] ]"
check {} "fix2 \[\[5 1]\[6 0]] \[\[1 2]\[3 4]] /" "\[ \[-4.00 -2.00] \[4.50 1.50] ]"
check {} "fix2 1 \[\[1 2]\[3 4]] /" "\[ \[-2.00 1.00] \[1.50 -0.50] ]"
check {} "fix0 2 \[\[1 2]\[3 4]] \u00f7" "\[ \[-4 2] \[3 -1] ]"
check {-v} "fix0 9 \[\[5]\[6]] \[\[1 0]\[0 1]] /" "y: 9
x: \[ \[5] \[6] ]"
check {} "fix0 \[\[5 6]] \[\[1 2]\[3 4]] /" "/ ??? rows of y differ from rows of x
\[ \[1 2] \[3 4] ]"
# no exact X, or more than one: the X that brings A X nearest B, the
# smallest of them. More equations than unknowns is a least-squares fit:
# the line through (0,1) (1,3) (2,2) (3,5)
check {} "fix4 \[\[1]\[3]\[2]\[5]] \[\[1 0]\[1 1]\[1 2]\[1 3]] /" "\[ \[1.1000] \[1.1000] ]"
# fewer: the shortest solution of x + 2y + 3z = 14
check {} "fix4 \[\[14]] \[\[1 2 3]] /" "\[ \[1.0000] \[2.0000] \[3.0000] ]"
check {} "fix4 \[\[5 6]] \[\[1 2 3]] /" "\[ \[0.3571 0.4286] \[0.7143 0.8571] \[1.0714 1.2857] ]"
check {} "fix4 3 \[\[1 2 3]] /" "\[ \[0.2143] \[0.4286] \[0.6429] ]"
# singular: consistent equations are solved, the others fitted
check {} "fix4 \[\[5]\[10]] \[\[1 2]\[2 4]] /" "\[ \[1.0000] \[2.0000] ]"
check {} "fix4 \[\[5]\[6]] \[\[1 2]\[2 4]] /" "\[ \[0.6800] \[1.3600] ]"
check {} "fix4 3 \[\[1 2]\[2 4]] /" "\[ \[0.1200 0.2400] \[0.2400 0.4800] ]"
check {} "fix0 \[\[5]\[6]] 2 2 zero /" "\[ \[0] \[0] ]"
check {-c} "fix4 \[\[(0,2)]\[(0,4)]] \[\[1]\[2]] /" "\[ \[(0.0000,2.0000)] ]"
check {} "fix0 \[\[5 6]] \[\[1 2 3]\[4 5 6]] /" "/ ??? rows of y differ from rows of x
\[ \[1 2 3] \[4 5 6] ]"

# a negative power is that power of the inverse
check {} "fix2 \[\[1 2]\[3 4]] -1 ^x" "\[ \[-2.00 1.00] \[1.50 -0.50] ]"
check {} "fix2 \[\[1 2]\[3 4]] -2 ^x" "\[ \[5.50 -2.50] \[-3.75 1.75] ]"
check {} "fix4 \[\[1 2]\[2 4]] -1 ^x" "\[ \[0.0400 0.0800] \[0.0800 0.1600] ]"
check {} "fix0 \[\[1 2 3]] -1 ^x" "^x ??? needs a square matrix
-1"

# det: exact up to 4 by 4, by LU above
check {} "fix0 \[\[1 2]\[3 4]] det" "-2"
check {} "\[\[1 2]\[3 4]] det 2 + 1e300 *" "0.000000"
check {} "fix0 \[\[7]] det" "7"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] det" "-1"
check {} "\[\[1 2 3 4]\[5 6 7 8]\[2 6 4 8]\[3 1 1 2]] det 72 - 1e300 *" "0.000000"
check {} "fix6 \[\[2 1 0 0 1]\[1 3 1 0 0]\[0 1 4 1 0]\[0 0 1 5 1]\[1 0 0 1 6]] det" "442.000000"
check {} "fix0 \[\[1 2]\[2 4]] det" "0"
check {} "fix0 \[\[1 2 3 4 5]\[2 4 6 8 10]\[0 1 2 1 0]\[0 0 1 2 1]\[0 0 0 1 2]] det" "0"
check {-c} "fix0 \[\[(0,1) 0]\[0 (0,1)]] det" "(-1,0)"
check {-v} "fix0 9 \[\[1 2]\[3 4]] det" "y: 9
x: -2"
check {} "fix0 \[\[1 2 3]] det" "det ??? needs a square matrix
\[ \[1 2 3] ]"
check {} "fix0 5 det" "det ??? needs a matrix
5"

# tr and norm
check {} "fix0 \[\[1 2]\[3 4]] tr" "5"
check {} "fix0 \[\[1 2 3]] tr" "tr ??? needs a square matrix
\[ \[1 2 3] ]"
check {} "fix0 \[\[3 4]] norm" "5"
check {} "fix0 \[\[3]\[4]] norm" "5"
check {-c} "fix0 \[\[(0,3) 4]] norm" "(5,0)"
check {} "fix4 \[\[1 2]\[3 4]] norm" "5.4772"
check {} "fix0 5 norm" "norm ??? needs a matrix
5"
check {} "fix0 tr" "tr ??? needs 1 operand
0"

# in a program
check {} "fix0 prgm lbl a ^ det xy 1/ rtn prgm \[\[1 2]\[3 4]] a drop" "-2"

# --- Matrices, slice 4: elements ----------------------------------------------

# A row col get: the element in x, the matrix kept in y
check {} "fix0 \[\[1 2 3]\[4 5 6]] 2 3 get" "6"
check {} "fix0 \[\[1 2 3]\[4 5 6]] 1 1 get" "1"
check {} "fix0 \[\[1 2 3]\[4 5 6]] 2 3 get drop" "\[ \[1 2 3] \[4 5 6] ]"
check {-v} "fix0 8 \[\[1 2]\[3 4]] 2 1 get" "z: 8
y: \[ \[1 2] \[3 4] ]
x: 3"
check {-c} "fix0 \[\[1 (2,3)]] 1 2 get" "(2,3)"
check {} "fix0 \[\[1 2]\[3 4]] 3 1 get" "get ??? no such element
1"
check {} "fix0 \[\[1 2]\[3 4]] 1 0 get" "get ??? no such element
0"
check {} "fix0 \[\[1 2]\[3 4]] 1.5 1 get" "get ??? no such element
1"
check {} "fix0 \[\[1 2]] \[\[1]] 1 get" "get ??? no such element
1"
check {-v} "fix0 \[\[1 2]] 1 3 get" "get ??? no such element
z: \[ \[1 2] ]
y: 1
x: 3"
check {} "fix0 5 1 1 get" "get ??? needs a matrix
1"
check {} "fix0 1 1 get" "get ??? needs 3 operands
1"

# A value row col put: the matrix with that element changed
check {} "fix0 \[\[1 2]\[3 4]] 9 2 1 put" "\[ \[1 2] \[9 4] ]"
check {-v} "fix0 8 \[\[1 2]\[3 4]] 7 1 2 put" "y: 8
x: \[ \[1 7] \[3 4] ]"
check {-c} "fix0 \[\[1 2]\[3 4]] (0,1) 1 2 put" "\[ \[(1,0) (0,1)] \[(3,0) (4,0)] ]"
check {} "fix0 2 2 zero 5 1 1 put 6 2 2 put" "\[ \[5 0] \[0 6] ]"
check {} "fix0 \[\[1 2]] 9 1 3 put" "put ??? no such element
3"
check {} "fix0 \[\[1 2]] 9 2 1 put" "put ??? no such element
1"
check {} "fix0 \[\[1 2]] \[\[1]] 1 1 put" "put ??? not for a matrix
1"
check {} "fix0 5 9 1 1 put" "put ??? needs a matrix
1"
check {} "fix0 \[\[1 2]] 1 1 put" "put ??? needs 4 operands
1"

# in a program: the sum of the diagonal of a 2 by 2
check {} "fix0 prgm lbl d 1 1 get xy 2 2 get xy drop + rtn prgm \[\[1 2]\[3 4]] d" "5"

# --- Matrices, slice 5: singular values ---------------------------------------

# sv: the singular values as a column, largest first
check {} "fix4 \[\[3 0]\[0 4]] sv" "\[ \[4.0000] \[3.0000] ]"
check {} "fix4 \[\[3 4]] sv" "\[ \[5.0000] ]"
check {} "fix4 \[\[3]\[4]] sv" "\[ \[5.0000] ]"
check {} "fix4 \[\[1 1]\[1 1]] sv" "\[ \[2.0000] \[0.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] sv" "\[ \[9.5255] \[0.5143] ]"
check {-c} "fix4 \[\[(0,1) 0]\[0 2]] sv" "\[ \[(2.0000,0.0000)] \[(1.0000,0.0000)] ]"
check {-v} "fix0 9 \[\[3 0]\[0 4]] sv" "y: 9
x: \[ \[4] \[3] ]"

# svd: U, S and V, with A = U S V^H
check {} "fix4 \[\[1 2]\[3 4]] svd drop" "\[ \[5.4650 0.0000] \[0.0000 0.3660] ]"
check {} "fix4 \[\[1 2]\[3 4]] svd T * *" "\[ \[1.0000 2.0000] \[3.0000 4.0000] ]"
check {} "fix4 \[\[1 2 3]\[4 5 6]] svd T * *" "\[ \[1.0000 2.0000 3.0000] \[4.0000 5.0000 6.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] svd T * *" "\[ \[1.0000 2.0000] \[3.0000 4.0000] \[5.0000 6.0000] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] svd dim" "2"
check {} "fix0 \[\[1 2 3]\[4 5 6]] svd dim drop" "3"
check {} "fix0 \[\[1 2 3]\[4 5 6]] svd drop drop dim +" "4"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] svd drop drop ^ T xy * 2 idn - norm 1 +" "1.0000"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] svd ^ T xy * 2 idn - norm 1 +" "1.0000"
check {-c} "fix4 \[\[(1,1) 2]\[3 (0,4)]] svd _ T * * \[\[(1,1) 2]\[3 (0,4)]] - norm 1 +" "(1.0000,0.0000)"
check {-v} "fix0 9 \[\[2]] svd" "s: 9
z: \[ \[1] ]
y: \[ \[2] ]
x: \[ \[1] ]"

# rank and cond
check {} "fix0 \[\[1 2]\[3 4]] rank" "2"
check {} "fix0 \[\[1 2]\[2 4]] rank" "1"
check {} "fix0 \[\[1 2 3]\[4 5 6]\[7 8 9]] rank" "2"
check {} "fix0 \[\[1 2 3]\[4 5 6]] rank" "2"
check {} "fix0 2 3 zero rank" "0"
check {} "fix4 \[\[4 0]\[0 2]] cond" "2.0000"

# nullity is the columns less the rank
check {} "fix0 \[\[1 2]\[3 4]] nullity" "0"
check {} "fix0 \[\[1 2]\[2 4]] nullity" "1"
check {} "fix0 \[\[1 2 3]\[4 5 6]\[7 8 9]] nullity" "1"
check {} "fix0 \[\[1 2 3]\[4 5 6]] nullity" "1"
check {} "fix0 \[\[1 2]\[3 4]\[5 6]] nullity" "0"
check {} "fix0 2 3 zero nullity" "3"
check {} "fix0 5 nullity" "nullity ??? needs a matrix
5"

# null: the vectors the matrix takes to zero, as columns of length 1 with
# the largest element positive
check {} "fix4 \[\[1 2]\[2 4]] null" "\[ \[0.8944] \[-0.4472] ]"
check {} "fix4 \[\[1 2]\[2 4]\[3 6]] null" "\[ \[0.8944] \[-0.4472] ]"
check {} "fix4 \[\[1 2 3]\[4 5 6]\[7 8 9]] null" "\[ \[-0.4082] \[0.8165] \[-0.4082] ]"
check {} "fix4 \[\[1 2 3]\[4 5 6]] null" "\[ \[-0.4082] \[0.8165] \[-0.4082] ]"
check {} "fix4 \[\[1 2 3]\[4 5 6]\[7 8 9]] ^ null * norm 1 +" "1.0000"
# a wide matrix: three columns, taken to zero, at right angles
check {} "fix0 \[\[1 1 1 1]] null dim" "3"
check {} "fix4 \[\[1 1 1 1]] ^ null * norm 1 +" "1.0000"
check {} "fix4 \[\[1 1 1 1]] null ^ T xy * 3 idn - norm 1 +" "1.0000"
check {} "fix0 2 2 zero null" "\[ \[1 0] \[0 1] ]"
check {-c} "fix4 \[\[1 (0,1)]\[(0,1) -1]] null" "\[ \[(0.7071,0.0000)] \[(0.0000,0.7071)] ]"
check {} "fix0 \[\[1 2]\[3 4]] null" "null ??? no null space
\[ \[1 2] \[3 4] ]"
check {} "fix0 5 null" "null ??? needs a matrix
5"
check {} "fix4 \[\[1 2]\[3 4]] cond" "14.9330"
check {} "fix4 \[\[1 2]\[2 4]] cond 1/ 1 +" "1.0000"
check {} "fix0 3 idn cond" "1"

# pinv: the inverse where there is one, the pseudo-inverse where not
check {} "fix4 \[\[1 2]\[3 4]] pinv" "\[ \[-2.0000 1.0000] \[1.5000 -0.5000] ]"
check {} "fix4 \[\[1 1]\[1 1]] pinv" "\[ \[0.2500 0.2500] \[0.2500 0.2500] ]"
check {} "fix4 \[\[3 4]] pinv" "\[ \[0.1200] \[0.1600] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] ^ pinv xy * 2 idn - norm 1 +" "1.0000"
check {-c} "fix4 \[\[(0,2)]] pinv" "\[ \[(0.0000,-0.5000)] ]"

# refusals
check {} "fix0 5 sv" "sv ??? needs a matrix
5"
check {} "fix0 5 svd" "svd ??? needs a matrix
5"
check {} "fix0 rank" "rank ??? needs 1 operand
0"
check {} "fix0 5 cond" "cond ??? needs a matrix
5"
check {} "fix0 5 pinv" "pinv ??? needs a matrix
5"

# in a program: a least-squares line through (0,1) (1,3) (2,2) (3,5)
check {} "fix4 prgm lbl fit pinv xy * rtn prgm \[\[1]\[3]\[2]\[5]] \[\[1 0]\[1 1]\[1 2]\[1 3]] fit" "\[ \[1.1000] \[1.1000] ]"

# --- Matrices, slice 6: eigenvalues -------------------------------------------

# ev: the eigenvalues as a column, largest real part first
check {} "fix4 \[\[2 0]\[0 3]] ev" "\[ \[3.0000] \[2.0000] ]"
check {} "fix4 \[\[2 1]\[1 2]] ev" "\[ \[3.0000] \[1.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]] ev" "\[ \[5.3723] \[-0.3723] ]"
check {} "fix4 \[\[2 0 0]\[0 3 4]\[0 4 9]] ev" "\[ \[11.0000] \[2.0000] \[1.0000] ]"
check {} "fix4 \[\[0 1 0]\[0 0 1]\[6 -11 6]] ev" "\[ \[3.0000] \[2.0000] \[1.0000] ]"
check {} "fix4 \[\[1 1 0]\[0 1 1]\[0 0 1]] ev" "\[ \[1.0000] \[1.0000] \[1.0000] ]"
check {} "fix4 2 2 zero ev" "\[ \[0.0000] \[0.0000] ]"
check {} "fix4 \[\[7]] ev" "\[ \[7.0000] ]"
check {} "fix4 \[\[1 2]\[2 1]] ev 1 1 get" "3.0000"
check {-v} "fix0 9 \[\[2 0]\[0 3]] ev" "y: 9
x: \[ \[3] \[2] ]"

# complex eigenvalues: a pair, the positive imaginary part first
check {-c} "fix4 \[\[0 1]\[-1 0]] ev" "\[ \[(0.0000,1.0000)] \[(0.0000,-1.0000)] ]"
check {-c} "fix4 \[\[1 -2]\[2 1]] ev" "\[ \[(1.0000,2.0000)] \[(1.0000,-2.0000)] ]"
check {-c} "fix4 \[\[0 0 1]\[1 0 0]\[0 1 0]] ev" "\[ \[(1.0000,0.0000)] \[(-0.5000,0.8660)] \[(-0.5000,-0.8660)] ]"
check {-c} "fix4 \[\[(0,1) 1]\[0 2]] ev" "\[ \[(2.0000,0.0000)] \[(0.0000,1.0000)] ]"
check {-c} "fix4 \[\[2 (0,1)]\[(0,-1) 2]] ev" "\[ \[(3.0000,0.0000)] \[(1.0000,0.0000)] ]"

# eig: V and D, with A V = V D
check {} "fix4 \[\[2 0]\[0 3]] eig" "\[ \[3.0000 0.0000] \[0.0000 2.0000] ]"
check {} "fix4 \[\[2 0]\[0 3]] eig drop" "\[ \[0.0000 1.0000] \[1.0000 0.0000] ]"
check {} "fix4 \[\[2 1]\[1 2]] eig drop" "\[ \[0.7071 0.7071] \[0.7071 -0.7071] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig" "\[ \[5.0000 0.0000] \[0.0000 2.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig drop" "\[ \[0.7071 -0.4472] \[0.7071 0.8944] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig xy st1 xy * rc1 1/ *" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {} "fix4 \[\[0 1 0]\[0 0 1]\[6 -11 6]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {-c} "fix4 \[\[2 0 1]\[1 3 0]\[0 1 4]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "(1.0000,0.0000)"
check {-c} "fix4 \[\[1 -2]\[2 1]] eig drop" "\[ \[(0.7071,0.0000) (0.7071,0.0000)] \[(0.0000,-0.7071) (0.0000,0.7071)] ]"
check {-c} "fix4 \[\[1 -2]\[2 1]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "(1.0000,0.0000)"
check {-c} "fix4 \[\[(0,1) 1]\[0 2]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "(1.0000,0.0000)"
check {} "fix4 3 idn eig" "\[ \[1.0000 0.0000 0.0000] \[0.0000 1.0000 0.0000] \[0.0000 0.0000 1.0000] ]"
check {} "fix4 \[\[1 1]\[0 1]] eig" "\[ \[1.0000 0.0000] \[0.0000 1.0000] ]"
check {-v} "fix0 9 \[\[2]] eig" "z: 9
y: \[ \[1] ]
x: \[ \[2] ]"

# refusals: the matrix stays
check {} "fix0 \[\[0 1]\[-1 0]] ev" "ev ??? needs complex mode
\[ \[0 1] \[-1 0] ]"
check {} "fix0 \[\[1 2]\[-2 1]] eig" "eig ??? needs complex mode
\[ \[1 2] \[-2 1] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] ev" "ev ??? needs a square matrix
\[ \[1 2 3] \[4 5 6] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] eig" "eig ??? needs a square matrix
\[ \[1 2 3] \[4 5 6] ]"
check {} "fix0 5 ev" "ev ??? needs a matrix
5"
check {} "fix0 5 eig" "eig ??? needs a matrix
5"
check {} "fix0 eig" "eig ??? needs 1 operand
0"

# in a program: the largest eigenvalue
check {} "fix4 prgm lbl big ev 1 1 get xy drop rtn prgm \[\[2 1]\[1 2]] big" "3.0000"

# in a program: recorded as typed, a step each; sst steps through it
check {} "fix0 prgm lbl a \[\[1 2]\[3 4]] T rtn prgm a" "\[ \[1 3] \[2 4] ]"
check {} "prgm lbl a \[\[1 2]] rtn prgm list" "001 lbl a
002 \[
003 \[
004 1
005 2
006 ]
007 ]
008 rtn
0.000000"
check_lines {} [list "prgm lbl a \[\[1 2]] T rtn prgm" "fix0 gto a" sst sst sst sst sst sst sst sst] "0.000000
0.000000
0
step 001 lbl a
0
step 002 \[
0
step 003 \[
0
step 004 1
0
step 005 2
0
step 006 ]
1
step 007 ]
\[ \[1 2] ]
step 008 T
\[ \[1] \[2] ]"

# --- Matrices, slice 8: powers and logarithms of a matrix ---------------------

# exp is the series, so a defective matrix has one; a real matrix gives a
# real one
check {} "fix4 \[\[1 2]\[3 4]] exp" "\[ \[51.9690 74.7366] \[112.1048 164.0738] ]"
check {} "fix4 \[\[0 1]\[0 0]] exp" "\[ \[1.0000 1.0000] \[0.0000 1.0000] ]"
check {} "fix4 \[\[0 1]\[-1 0]] exp" "\[ \[0.5403 0.8415] \[-0.8415 0.5403] ]"
check {} "fix4 \[\[1 2]\[3 4]] alog2" "\[ \[10.4827 14.1519] \[21.2278 31.7106] ]"
check {} "fix4 \[\[1 0]\[0 2]] alog10" "\[ \[10.0000 0.0000] \[0.0000 100.0000] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] exp" "exp ??? needs a square matrix
\[ \[1 2 3] \[4 5 6] ]"
check {} "fix0 \[\[1000 0]\[0 1]] exp" "exp ??? overflow
\[ \[1000 0] \[0 1] ]"

# sq and cb are products
check {} "fix0 \[\[1 2]\[3 4]] sq" "\[ \[7 10] \[15 22] ]"
check {} "fix0 \[\[1 2]\[3 4]] cb" "\[ \[37 54] \[81 118] ]"
check {} "fix0 \[\[1 2]] sq" "sq ??? needs a square matrix
\[ \[1 2] ]"

# roots and logarithms go by the eigenvalues, and undo their inverses
check {} "fix4 \[\[4 1]\[2 3]] sqrt" "\[ \[1.9621 0.2740] \[0.5479 1.6882] ]"
check {} "fix4 \[\[4 1]\[2 3]] sqrt sq" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] ln" "\[ \[1.3040 0.3054] \[0.6109 0.9986] ]"
check {} "fix4 \[\[4 1]\[2 3]] ln exp" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] log2" "\[ \[1.8813 0.4406] \[0.8813 1.4406] ]"
check {} "fix4 \[\[4 1]\[2 3]] log10 alog10" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] cbrt cb" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[8 0]\[0 -27]] cbrt" "\[ \[2.0000 0.0000] \[0.0000 -3.0000] ]"

# a symmetric matrix by its orthonormal vectors; a singular one has a root
check {} "fix4 \[\[1 2]\[2 4]] sqrt" "\[ \[0.4472 0.8944] \[0.8944 1.7889] ]"
check {} "fix4 \[\[2 0 0]\[0 2 0]\[1 0 3]] sqrt sq" "\[ \[2.0000 0.0000 0.0000] \[0.0000 2.0000 0.0000] \[1.0000 0.0000 3.0000] ]"

# complex eigenvalues in conjugate pairs give a real matrix
check {} "fix4 \[\[0 1]\[-1 0]] ln" "\[ \[0.0000 1.5708] \[-1.5708 0.0000] ]"

# a negative eigenvalue makes the root complex: complex mode only
check {} "fix0 \[\[1 2]\[3 4]] sqrt" "sqrt ??? needs complex mode
\[ \[1 2] \[3 4] ]"
check {-c} "fix4 \[\[1 2]\[3 4]] sqrt" "\[ \[(0.5537,0.4644) (0.8070,-0.2124)] \[(1.2104,-0.3186) (1.7641,0.1458)] ]"
check {-c} "fix4 \[\[0 1]\[1 0]] ln" "\[ \[(0.0000,1.5708) (0.0000,-1.5708)] \[(0.0000,-1.5708) (0.0000,1.5708)] ]"

# what has no answer
check {} "fix0 \[\[1 1]\[0 1]] ln" "ln ??? defective matrix
\[ \[1 1] \[0 1] ]"
check {} "fix0 \[\[0 1]\[0 0]] sqrt" "sqrt ??? defective matrix
\[ \[0 1] \[0 0] ]"
check {} "fix0 \[\[1 2]\[2 4]] ln" "ln ??? singular matrix
\[ \[1 2] \[2 4] ]"
check {} "fix0 \[\[1 2 3]] sqrt" "sqrt ??? needs a square matrix
\[ \[1 2 3] ]"

# ^x with a power that is not whole, and ^/x
check {} "fix4 \[\[4 1]\[2 3]] 1.5 ^x" "\[ \[8.3964 2.7840] \[5.5679 5.6124] ]"
check {} "fix4 \[\[4 1]\[2 3]] -0.5 ^x" "\[ \[0.5338 -0.0866] \[-0.1733 0.6205] ]"
check {} "fix4 \[\[2 1]\[1 2]] st1 sqrt rc1 0.5 ^x -" "\[ \[0.0000 0.0000] \[0.0000 0.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] 2 ^/x" "\[ \[1.9621 0.2740] \[0.5479 1.6882] ]"
check {} "fix4 \[\[4 1]\[2 3]] 3 ^/x 3 ^x" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix1 \[\[1 2]\[3 4]] 0.5 ^x" "^x ??? needs complex mode
0.5"
check {} "fix1 \[\[1 1]\[0 1]] 0.5 ^x" "^x ??? defective matrix
0.5"
check {} "fix1 \[\[1 2]\[2 4]] -0.5 ^x" "^x ??? singular matrix
-0.5"
check {} "fix0 \[\[4 1]\[2 3]] 0 ^/x" "^/x ??? division by zero
0"
check {} "fix0 2 \[\[4 1]\[2 3]] ^/x" "^/x ??? not for a matrix
\[ \[4 1] \[2 3] ]"

# a number to the power of a matrix
check {} "fix4 2 \[\[1 2]\[3 4]] ^x" "\[ \[10.4827 14.1519] \[21.2278 31.7106] ]"
check {} "fix4 e \[\[1 2]\[3 4]] ^x" "\[ \[51.9690 74.7366] \[112.1048 164.0738] ]"
check {} "fix0 0 \[\[1 2]\[3 4]] ^x" "^x ??? needs a number that is not zero
\[ \[1 2] \[3 4] ]"
check {} "fix0 -2 \[\[1 2]\[3 4]] ^x" "^x ??? needs complex mode
\[ \[1 2] \[3 4] ]"
check {} "fix0 2 \[\[1 2 3]] ^x" "^x ??? needs a square matrix
\[ \[1 2 3] ]"

# in a program
check {} "prgm lbl a exp rtn prgm fix4 \[\[0 1]\[0 0]] gsb a" "\[ \[1.0000 1.0000] \[0.0000 1.0000] ]"

# --- Matrices, slice 9: trigonometric and hyperbolic functions ---------------

# the angle mode is honoured, as for a number
check {} "fix4 \[\[30 0]\[0 90]] sin" "\[ \[0.5000 0.0000] \[0.0000 1.0000] ]"
check {} "fix4 \[\[0.5 0]\[0 1]] asin" "\[ \[30.0000 0.0000] \[0.0000 90.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]] sin" "\[ \[0.0174 0.0349] \[0.0523 0.0697] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] sin" "\[ \[-0.4656 -0.1484] \[-0.2226 -0.6882] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] cos" "\[ \[0.8554 -0.1109] \[-0.1663 0.6891] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] tan" "\[ \[-0.6051 -0.3127] \[-0.4691 -1.0742] ]"
# complex mode is radians
check {-c} "fix4 \[\[30 0]\[0 90]] sin" "\[ \[(-0.9880,0.0000) (0.0000,0.0000)] \[(0.0000,0.0000) (0.8940,0.0000)] ]"

# the inverses undo them
check {} "fix4 \[\[0.1 0.2]\[0.3 0.4]] asin sin" "\[ \[0.1000 0.2000] \[0.3000 0.4000] ]"
check {} "fix4 \[\[0.2 0.1]\[0.1 0.2]] acos cos" "\[ \[0.2000 0.1000] \[0.1000 0.2000] ]"
check {} "fix4 \[\[1 2]\[3 4]] atan tan" "\[ \[1.0000 2.0000] \[3.0000 4.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] asec sec" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] acsc csc" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[2 1]\[1 2]] acot cot" "\[ \[2.0000 1.0000] \[1.0000 2.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] csc \[\[3 1]\[1 3]] sin *" "\[ \[1.0000 0.0000] \[0.0000 1.0000] ]"

# hyperbolic functions: sinh + cosh is exp, whatever the angle mode
check {} "fix4 \[\[1 2]\[3 4]] sinh \[\[1 2]\[3 4]] cosh +" "\[ \[51.9690 74.7366] \[112.1048 164.0738] ]"
check {} "fix4 \[\[1 2]\[3 4]] tanh" "\[ \[-0.0321 0.4721] \[0.7081 0.6760] ]"
check {} "fix4 \[\[0 1]\[-1 0]] sinh" "\[ \[0.0000 0.8415] \[-0.8415 0.0000] ]"
check {} "fix4 \[\[0 1]\[-1 0]] cosh" "\[ \[0.5403 0.0000] \[0.0000 0.5403] ]"
check {} "fix4 \[\[1 2]\[3 4]] asinh sinh" "\[ \[1.0000 2.0000] \[3.0000 4.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] acosh cosh" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[0.1 0.2]\[0.3 0.4]] tanh atanh" "\[ \[0.1000 0.2000] \[0.3000 0.4000] ]"
check {} "fix4 \[\[0.3 0.1]\[0.1 0.3]] asech sech" "\[ \[0.3000 0.1000] \[0.1000 0.3000] ]"
check {} "fix4 \[\[3 1]\[1 3]] acsch csch" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] acoth coth" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"

# a small element of a diagonal matrix is kept beside a large one
check {} "fix4 \[\[0.001 0]\[0 50]] sinh" "\[ \[0.0010 0.0000] \[0.0000 2.5924E+21] ]"

# refusals leave the matrix
check {} "fix0 \[\[1 2]] sin" "sin ??? needs a square matrix
\[ \[1 2] ]"
check {} "fix0 \[\[1 1]\[0 1]] sin" "sin ??? defective matrix
\[ \[1 1] \[0 1] ]"
check {} "fix0 \[\[1 2]\[3 4]] asin" "asin ??? needs complex mode
\[ \[1 2] \[3 4] ]"
check {} "fix0 \[\[0 0]\[0 90]] cot" "cot ??? not finite at an eigenvalue
\[ \[0 0] \[0 90] ]"
check {} "fix0 \[\[1 0]\[0 1]] atanh" "atanh ??? not finite at an eigenvalue
\[ \[1 0] \[0 1] ]"
check {-c} "fix4 \[\[1 2]\[3 4]] asin" "\[ \[(0.0849,0.5651) (0.6797,0.8236)] \[(1.0195,1.2354) (1.1044,1.8005)] ]"

# Summary
puts "\nPassed: $n_passed  Failed: $n_failed"
exit [expr {$n_failed > 0 ? 1 : 0}]
