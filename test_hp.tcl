# Test harness for the hp calculator
#
#   tclsh test_hp.tcl ?command ...?
# The arguments are the command that runs hp, default ./hp; `make wintest`
# passes `podman exec -i CTR wine hp.exe` to run the suite under wine.

set hp_cmd [expr {$argc > 0 ? $argv : {./hp}}]
set n_passed 0
set n_failed 0

# Run and check the result
proc check {opts com_string ref} {
    global n_failed n_passed hp_cmd
    if {$opts eq {}} {
        set harg [list "$com_string ="]
    } else {
        set harg [list {*}$opts "$com_string ="]
    }
    set result [exec -ignorestderr -- {*}$hp_cmd {*}$harg]
    # Only report the first line if the test passes
    set brief_ref [lindex [split "$ref" \n] 0]
    if {$result eq $ref } {
        puts "PASS: '$com_string' => '$brief_ref'"
        incr n_passed
    } else {
        puts "FAIL: '$com_string' => '$result', expected '$ref'"
        incr n_failed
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
  stddevs sx , xy  -> 1.632993 , 1.632993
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
  stddevs sx , xy  -> 0.000000 , 0.000000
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
  stddevs sx , xy  -> 1.000000 , 1.000000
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
  stddevs sx , xy  -> 0,750000 ; 1,000000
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
    global n_failed n_passed hp_cmd
    set input [join [concat $lines q] \n]
    set result [exec -ignorestderr -- {*}$hp_cmd -np {*}$opts << $input]
    if {$result eq $ref} {
        puts "PASS: stdin [list $lines]"
        incr n_passed
    } else {
        puts "FAIL: stdin [list $lines] => '$result', expected '$ref'"
        incr n_failed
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

# Summary
puts "\nPassed: $n_passed  Failed: $n_failed"
exit [expr {$n_failed > 0 ? 1 : 0}]
