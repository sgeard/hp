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
    # hp ending badly (a crash) is this check's failure, not the suite's end
    if {[catch {exec -ignorestderr -- {*}$hp_cmd {*}$harg} result]} {
        fail "'$com_string' => hp failed: [lindex [split $result \n] end], expected '$ref'"
        return
    }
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
check ""   "2 3 +"          5
check ""   "3 ^2"           9
check ""   "2 3 ^x"         8
check ""   "9 ^/2"          3

# Trig
check ""   "90 sin"              "1"
check ""  "radians pi 2 / sin"   "1"
check ""  "radians pi cos"       "-1"
check ""  "45 tan"               "1"
check ""  "1 asin"               "90"

# Reciprocal trig and hyperbolic, and their inverses
check ""  "60 sec"               "2"
check ""  "30 csc"               "2"
check ""  "30 cosec"             "2"
check ""  "45 cot"               "1"
check ""  "radians pi 4 / cot"   "1"
check ""  "2 asec"               "60"
check ""  "2 acsc"               "30"
check ""  "2 acosec"             "30"
check ""  "1 acot"               "45"
check ""  "radians 1 acot 4 *"   "3.141593"
check ""  "0 sech"               "1"
check ""  "1 csch"               "0.850918"
check ""  "1 cosech"             "0.850918"
check ""  "1 coth"               "1.313035"
check ""  "1 asech"              "0"
check ""  "1 csch acsch"         "1"
check ""  "1 csch acosech"       "1"
check ""  "2 acoth"              "0.549306"

# Complex mode: circular trig is always radians, whatever the angle mode
check "-c" "(0,1) sec"           "0.648054"
check "-c" "(0,1) sin"           "1.175201i"
check "-c" "(1,0) atan"          "0.785398"
check "-c" "(1,0) acot"          "0.785398"
check "-c" "(2,0) acsc"          "0.523599"
check "-c" "(2,0) asec"          "1.047198"
check "-c" "0.5+0.5i tan atan"  "0.500000+0.500000i"

# Signed zero always displays as 0, whatever the compiler's complex maths returns
check ""   "0 --"                "0"
check "-c" "(0.5,0) acos"        "1.047198"
check "-c" "(0,0) --"            "0"

# Complex - mixed polar/cartesian arithmetic
check "-c" "(1,90)p (1,0) +"  "1.414214∠45"
check "-c" "(2,0) (0,1) *"    "2i"
check "-c" "5 ^/2 1 + 2 / -- acos"  "3.141593-1.061275i"

# Hypotenuse / parallel operator ||  (binary in real mode)
check ""   "3 4 ||"         "5"

# regression: || must consume both operands. If it leaks the 2nd (y=3),
# the following + silently sees 5+3=8; correct consumption leaves one
# operand, so + reports underflow and x stays 5.
check ""   "3 4 || +"       "+ ??? needs 2 operands
5"
check ""   "3 4 5 || ||"    "7.071068"

# || in complex mode is the modulus (unary); stable under chaining
check "-c" "(3,4) ||"       "5"
check "-c" "(3,4) || ||"    "5"

# Lambert W
check ""   "1 W"            "0.567143"
check ""   "-0.1 W"         "-3.577152"
check ""   "-0.1 W xy"      "-0.111833"

# Factorial
check "" "5 !"              "120"
check "" "5 sqrt !"         "2.513480"

# Examples in help
check "" "fix2 18 2 - 8 2 / *"                   "64.00"
check "" "2 -- complex sqrt"                     "1.414214i"
check "-c" "radians (1,pi_over_2)p ^ * degrees"  "1∠180"

# Stats: the table of results is shown when nothing follows the list
check "" {{ 1,2 2,4 3,7 }} " n = 3                         x         y
 mean            ux uy         2  4.333333
 s.d.            sx sy         1  2.516611
 pop s.d.        px py  0.816497  2.054805
 sum         sumx sumy         6        13
 sum sq    sumx2 sumy2        14        69
 min         minx miny         1         2
 lower q       lqx lqy  1.500000         3
 median          mx my         2         4
 upper q       uqx uqy  2.500000  5.500000
 max         maxx maxy         3         7

 y = a x + b
 a       2.500000
 b      -0.666667
 corr    0.993399
 r2      0.986842
 cov     2.500000
 sumxy         31"
check "" {{ 1 2 3 4 }} " n = 4                   x
 mean         ux  2.500000
 s.d.         sx  1.290994
 pop s.d.     px  1.118034
 sum        sumx        10
 sum sq    sumx2        30
 min        minx         1
 lower q     lqx  1.500000
 median       mx  2.500000
 upper q     uqx  3.500000
 max        maxx         4"
# a result asked for after the list is shown alone
check "" {{ 1,2 3,4 5,6 } cov} "4"
check "" {{ 1 2 3 4 } sx} "1.290994"
check "" {{ 1 2 3 4 } px} "1.118034"
check "" {{ 1 2 3 4 } sumx sumx2 +} "40"
check "" {{ 1 2 3 4 } minx maxx +} "5"
check "" {{ 1,2 2,4 3,7 } sumxy} "31"
check "" {{ 1,2 2,4 3,7 } r2} "0.986842"
check "" {{ 1,2 2,4 3,7 } sy} "2.516611"
check "" {{ 1,2 2,4 3,7 } 4 fit} "9.333333"
# no line fitted, and one value has no estimate of its spread
check "" {4 fit} "fit ??? no fitted line\n4"
check "" {{ 5 } sx} "sx ???\n0"
# S adds x to the data and takes it off the stack; the total is sumx
check "" {2.49 S 1.20 S 0.85 S sumx}        "4.540000"
check "" {2.49 S 1.20 S 0.85 S n}           "3"
check "" {1 Σ 2 Σ 3 Σ ux}                   "2"
check "" {7 2 S}                            "7"
check "" {{ 1 2 3 } 4 S sumx}               "10"
check "" {{ 1,2 2,4 } 7 3 S sumy}           "13"
check "" {{ 1,2 2,4 } 3 S}                  "S ??? needs 2 operands\n3"
check "" {S}                                "S ??? needs 1 operand\n0"
check "-c" {(1,2) S}                        "S ??? needs a real number\n1+2i"
check "" {1 S 2 S cls sumx}                 "sumx ???\n0"
check "" {1 S 2 S cla stat}                 "stat ??? no data\n0"
check "" {1 S 3 S stat} " n = 2                   x
 mean         ux         2
 s.d.         sx  1.414214
 pop s.d.     px         1
 sum        sumx         4
 sum sq    sumx2        10
 min        minx         1
 lower q     lqx         2
 median       mx         2
 upper q     uqx         2
 max        maxx         3
0"
# undo: the stack and the data as they were before the last change
check "" {3 4 + undo ss}                    "y: 3\nx: 4\n4"
check "" {3 4 + ← -}                        "-1"
check "" {3 4 + ss undo -}                  "x: 7\n-1"
check "" {undo}                             "undo ??? nothing to undo\n0"
check "" {3 4 + undo undo}                  "undo ??? nothing to undo\n4"
check "" {1 S 12 S undo sumx +}             "13"
check "" {{ 1 2 3 } { 4 5 } undo sumx}      "6"
check "" {5 [ 1 2 ] undo}                   "5"
check "" {1 2 3 cl undo +}                  "5"
check "" {prgm lbl .f 2 * 1 + rtn prgm 5 .f undo} "5"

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
check "" {{ 1,2 }} " n = 1                  x  y
 mean            ux uy  1  2
 s.d.            sx sy  -  -
 pop s.d.        px py  0  0
 sum         sumx sumy  1  2
 sum sq    sumx2 sumy2  1  4
 min         minx miny  1  2
 lower q       lqx lqy  1  2
 median          mx my  1  2
 upper q       uqx uqy  1  2
 max         maxx maxy  1  2

 no line: needs at least 2 points
 sumxy  2"

# nint: nearest integer; an exact .5 tie rounds to the even neighbour
check "" "3.4 nint"    "3"
check "" "3 nint"      "3"
check "" "2.5 nint"    "2"
check "" "3.5 nint"    "4"
check "" "-2.5 nint"   "-2"

# Permutations and combinations; n beyond gamma's 170! range must not overflow
check "" "5 2 npr"     "20"
check "" "5 2 ncr"     "10"
check "" "200 3 npr"   "7880400"
check "" "200 3 ncr"   "1313400"

# Cube root of a negative real is real, not the principal complex branch
check "" "8 -- cbrt"   "-2"
check "" "27 ^/3"      "3"

# Stack underflow reports an error and leaves the stack unchanged
check "" "5 +"         "+ ??? needs 2 operands
5"
check "" "sin"         "sin ??? needs 1 operand
0"

# Both Lambert-W roots are real stack entries (drop exposes W0 in y)
check "" "-0.1 W drop" "-0.111833"

# Binary ops convert a polar operand to cartesian before ops that read
# raw parts (atan2); the result stays polar. Complex coordinates are refused.
check "-c" "(2,0)p 2 atan2"  "45∠0"
check "-c" "(1,60)p 1 atan2" "atan2 ??? needs real numbers\n1"

# regression: an x-only sequence followed by a pair sequence used to write
# to an unallocated/stale y_seq (crash)
check "" {{ 1 2 3 } { 1,2 3,4 }} " n = 2                         x         y
 mean            ux uy         2         3
 s.d.            sx sy  1.414214  1.414214
 pop s.d.        px py         1         1
 sum         sumx sumy         4         6
 sum sq    sumx2 sumy2        10        20
 min         minx miny         1         2
 lower q       lqx lqy         2         3
 median          mx my         2         3
 upper q       uqx uqy         2         3
 max         maxx maxy         3         4

 y = a x + b
 a       1
 b       1
 corr    1
 r2      1
 cov     2
 sumxy  14"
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
check ""   {98.6°F}        "37"
check ""   {98.6degF}      "37"
check ""   {-40degF}       "-40"
check ""   {-5ft6in}       "-1.676400"
check ""   {1 floz 1 yd}   "0.914400"
check ""   {72in 72 in -}  "0"
# command form: a bare unit name converts x in place
check ""   {72 in}         "1.828800"
check ""   {212 °F}        "100"
check ""   {in}            "in ??? needs 1 operand
0"
# plain numbers keep their reading
check ""   {1e3 1d3 +}     "2000"
# bad quantities report why and leave the stack alone
check ""   {5ft3lb}        "5ft3lb ??? mixed units
0"
check ""   {5ft6ft}        "5ft6ft ??? repeated unit
0"
check ""   {5'6ft}         "5'6ft ??? repeated unit
0"
check ""   {5ft6xx}        "5ft6xx ??? unknown unit
0"
check ""   {1in2degF}      "1in2degF ??? mixed units
0"
check ""   {5ft6}          "5ft6 ??? unknown unit
0"
check ""   {5xx}           "5xx ???
0"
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
check ""   {98.6°F°C}         "37"
check ""   {9.4"kg}           "9.4\"kg ??? mixed units
0"
check ""   {2 inkg}           "inkg ??? mixed units
2"
# the other way, for one value: any unit to any unit of its kind
check ""   {180cm→ft}         "5.905512"
check ""   {180cmft}          "5.905512"
check ""   {180cm->ft}        "5.905512"
check ""   {70kg→st}          "11.023113"
check ""   {20°C→°F}          "68"
check ""   {-40°C→°F}         "-40"
check ""   {2ha→acre}         "4.942108"
check ""   {1L→pt}            "1.759754"
check ""   {1500mm→m}         "1.500000"
check ""   {6ft→in}           "72"
check ""   {180cm}            "1.800000"
check ""   {to mm 180cm}      "1800"
check ""   {to mm 180cm→ft}   "5.905512"
check ""   {1m80cm}           "1.800000"
check ""   {5mmm}             "0.005000"
check ""   {1.8034 m→ft}      "5.916667"
check ""   {1.8034 m->ft}     "5.916667"
check ""   {70 kg→lb}         "154.323584"
check ""   {37 °C→°F}         "98.600000"
check ""   {72 in→ft}         "6"
check ""   {-> cm 5'11"}      "180.340000"
check ""   {->cm 5'11"}       "180.340000"
check ""   {14st6lb 5'11" ^2 /} "28.172992"
check ""   {2 g *}            "19.613300"
check ""   {1.8 mft}          "mft ???
1.800000"
check ""   {5 cm}             "cm ???
5"
check ""   {180cmkg}          "180cmkg ??? mixed units
0"
check ""   {5 m→kg}           "m→kg ??? mixed units
5"
check ""   {20°C5°F}          "20°C5°F ??? mixed units
0"
check ""   {to ft}            "to ft ??? unknown unit
0"
check "-c" {3.048+0.3048i m→ft} "10+i"
# '' is another way to type "
check ""   {5'11''}           "1.803400"
check ""   {5'11''→cm}        "180.340000"
check ""   {72 ''}            "1.828800"
check ""   {5'11''2"}         "5'11''2\" ??? repeated unit
0"
# angles: deg ° rad, with minutes and seconds; no result unit = the angle mode
check ""   {1deg→rad}         "0.017453"
check ""   {1deg->rad}        "0.017453"
check ""   {1degrad}          "0.017453"
check ""   {1°→rad}           "0.017453"
check ""   {1rad→deg}         "57.295780"
check ""   {180 deg→rad}      "3.141593"
check ""   {pi rad->deg}      "180"
check ""   {90deg}            "90"
check ""   {rad 90deg}        "1.570796"
check ""   {rad 90° sin}      "1"
check ""   {1rad}             "57.295780"
check ""   {rad 1rad}         "1"
check ""   {12deg30'15''}     "12.504167"
check ""   {12°30'15"}        "12.504167"
check ""   {-12deg30'}        "-12.500000"
check ""   {0deg30'}          "0.500000"
check ""   {30deg30' sin}     "0.507538"
check ""   {rad 12deg30'→deg} "12.500000"
check ""   {1deg→'}           "60"
check ""   {1°→''}            "3600"
check ""   {30'→rad}          "0.008727"
check ""   {90 '→deg}         "1.500000"
check ""   {30'}              "9.144000"
check ""   {rad 30'}          "9.144000"
check ""   {deg 30 sin}       "0.500000"
check "-c" {(180,90) deg→rad} "3.141593+1.570796i"
check ""   {12deg30deg}       "12deg30deg ??? repeated unit
0"
check ""   {12deg5kg}         "12deg5kg ??? mixed units
0"
check ""   {1deg→m}           "1deg→m ??? mixed units
0"
check ""   {180 degrad}       "degrad ???
180"
check ""   {180 °}            "° ???
180"
check ""   {to rad}           "to rad ??? unknown unit
0"
check ""   {to ft 1in}        "to ft ??? unknown unit
0.025400"
check ""   {to}               "to m kg L
0"
check ""   {to mm to}         "to mm kg L
0"
check "-c" {to cm (72,12) in} "182.880000+30.480000i"
# complex mode: literals push (value,0); a polar x keeps its form
check "-c" {72in}          "1.828800"
check "-c" {(72,12) in}    "1.828800+0.304800i"
check "-c" {(72,30)p in}   "1.828800∠30"

# Numbers are checked before they are read: each of these used to be taken
# silently (2,5 as 2, 1/2 as 1, 2*3 as 3, 1+2 as 100, 2-3 as 0.002, and a
# null value pushed whatever was there before)
foreach bad {2,5 1/2 2*3 3* , 1+2 2-3 1e 1e+ 1.2.3 1;2} {
    check "" "7 $bad" "$bad ???\n7"
}
check ""   {1e3 1d3 +}     "2000"
check ""   {1e+2}          "100"
check ""   {1e-2}          "0.010000"
check ""   {1E-3}          "0.001000"
check ""   {+5}            "5"
check ""   {.5}            "0.500000"
check ""   {5.}            "5"
check ""   {-.5}           "-0.500000"
check ""   {inf}           "inf ??? out of range\n0"
check "-c" {(1,2) (1,)}    "(1,) ???\n1+2i"
check "-c" {(1;2)}         "(1;2) ???\n0"

# Complex numbers as typed: i, bi, a+bi and r∠θ beside (re,im) and (r,θ)p
check "-c" {i}             "i"
check "-c" {-i}            "-i"
check "-c" {+i}            "i"
check "-c" {2i}            "2i"
check "-c" {.5i}           "0.500000i"
check "-c" {1+i}           "1+i"
check "-c" {-1-i}          "-1-i"
check "-c" {1-2i}          "1-2i"
check "-c" {1+i 1-i *}     "2"
check "-c" {i sq}          "-1"
# a sign after an exponent's e belongs to the exponent
check "-c" {1e+2i}         "100i"
check "-c" {1e5-2e-3i}     "100000-0.002000i"
# either part may be a constant; e here is the constant, not an exponent
check "-c" {pi+i}          "3.141593+i"
check "-c" {e+2i}          "2.718282+2i"
check "-c" {1+pii}         "1+3.141593i"
check "-c" {pi}            "3.141593"
check "-c" {2∠30}          "2∠30"
check "-c" {2∠-30}         "2∠-30"
check "-c" {radians 1∠pi_over_2 ^ * degrees} "1∠180"
check {-comma -c} {1,5+2,5i 2 * (1;2) +} "4+7i"
# < is the plain-text spelling of ∠
check "-c" {2<30}          "2∠30"
check "-c" {2<-30}         "2∠-30"
check "-c" {radians 1<π}   "1∠3.141593"
check ""   {2<90 im}       "2"
check {-comma -c} {1,5<30} "1,500000∠30"
foreach bad {1+-2i ii 1+ 1+2 ∠30 2∠ <30 2< 2<3<4 (1,2 (1,2)q 2i3 1+2i+3i} {
    check "-c" "7 $bad" "$bad ???\n7"
}
# real mode takes them too: the value is whole, the display shows the real part
check ""   {i sq}          "-1"
check ""   {1+i 1-i *}     "2"
check ""   {(3,4) abs}     "5"
check ""   {3+4i im}       "4"
# real mode works on cartesian values: a polar entry is converted
check ""   {2∠90 im}       "2"
check ""   {2∠90 1 + re}   "1"
# matrices: any cartesian form in complex mode, real numbers only in real mode
check {-c} "fix0 \[1+i 2-i]"      "\[ \[1+i 2-i] ]"
check {-c} "fix0 \[\[i 2i]\[(1,2) 3]]" "\[ \[i 2i] \[1+2i 3] ]"
check {-c} "\[1 2∠30] 7"   "2∠30 ??? not a number\n7"
check {}   "\[1 2∠30] 7"   "2∠30 ??? not a number\n7"
# π is pi and ↑ is ^ (duplicate)
check ""   {π}             "3.141593"
check ""   {2 π *}         "6.283185"
check ""   {5 ↑ *}         "25"
check ""   {5 ↑ undo +}    "+ ??? needs 2 operands\n5"
check ""   {prgm lbl .sq ↑ * rtn prgm 7 .sq} "49"
check "-c" {π+i}           "3.141593+i"
check "-c" {(π,1)}         "3.141593+i"
check "-c" {radians 1∠π}   "1∠3.141593"
check ""   {[π 1]}         "\[ \[3.141593 1] ]"

# Decimal comma (reports/DECIMAL-COMMA-DESIGN.md): an option, never the locale.
# ',' is the decimal mark and ';' separates complex parts and stats pairs.
check "-comma"      {2,5 2 *}        "5"
check "-comma"      {fix2 1 3 /}     "0,33"
check "-comma"      {0,5 --}         "-0,500000"
check "-comma"      {,5 1e-2 +}      "0,510000"
check "-comma"      {5,5ft}          "1,676400"
check "-comma"      {98,6°F}         "37"
check "-comma"      {72 in}          "1,828800"
check {-comma -c}   {(1,5;2) 2 *}    "3+4i"
check {-comma -c}   {(1;90)p}        "1∠90"
check {-comma -c}   {(pi;e)}         "3,141593+2,718282i"
check "-comma" {{ 1,5 2,5 } ux} "2"
check "-comma" {{ 1,5;2 3;4 } cov} "1,500000"
check "-comma" {{ 1,5;2 3;4 }} " n = 2                          x          y
 mean            ux uy   2,250000          3
 s.d.            sx sy   1,060660   1,414214
 pop s.d.        px py   0,750000          1
 sum         sumx sumy   4,500000          6
 sum sq    sumx2 sumy2  11,250000         20
 min         minx miny   1,500000          2
 lower q       lqx lqy   2,250000          3
 median          mx my   2,250000          3
 upper q       uqx uqy   2,250000          3
 max         maxx maxy          3          4

 y = a x + b
 a      1,333333
 b             0
 corr          1
 r2            1
 cov    1,500000
 sumxy        15"
# strict: the other mode's mark is an error, never a different number
check "-comma"      {7 2.5}          "2.5 ???\n7"
check "-comma"      {7 1,5,5}        "1,5,5 ???\n7"
check "-comma"      {7 5.5ft}        "5.5ft ???\n7"
check ""            {7 5,5ft}        "5,5ft ???\n7"
check {-comma -c}   {(1,2)}          "(1,2) ???\n0"
check "-comma"      {{ 1,5;2;3 }}    "1,5;2;3 ???\nempty set { } -- no statistics"
check "-comma"      {5ft3lb}         "5ft3lb ??? mixed units\n0"
# the mode is a command too, so it can change mid-expression
check ""            {comma 2,5 point 2 *}  "5"
check ""            {comma 2,5 2 *}        "5"
check "-comma"      {point 2.5 2 *}        "5"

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

# S and undo say what the count and the running total now are
check_lines {} {{1 S} {2 S} undo {3 4 +} undo cls undo} "0
n = 1  sumx = 1
0
n = 2  sumx = 3
0
n = 1  sumx = 1
2
7
4
4
n = 1  sumx = 1
4"
check_lines {} {{5'11"}} "0
5'11\" = 1.803400 m
1.803400"
check_lines {} {{72 in}} "0
72 in = 1.828800 m
1.828800"
check_lines {} {fix2 {7st5lb} {98.6 °F}} "0
0.00
7st5lb = 46.72 kg
46.72
98.60 °F = 37.00 °C
37.00"
check_lines {} {{5ft3lb}} "0
5ft3lb ??? mixed units
0"
check_lines {} {{to mm} {9.4"} {72 incm} to} "0
0
9.4\" = 238.760000 mm
238.760000
72 incm = 182.880000 cm
182.880000
to mm kg L
182.880000"
check_lines {} {{to q}} "0
to m kg L"
# an expression argument stays quiet; later interactive lines confirm
check_lines {1gal} {{1 pt}} "4.546090
1 pt = 0.568261 L
0.568261"
# comma mode: the confirmation follows the mode, and 'comma' works on a line
check_lines {-comma} {{5,5ft} {3 ft}} "0
5,5ft = 1,676400 m
1,676400
3 ft = 0,914400 m
0,914400"
check_lines {} {comma {2,5 2 *} point} "0
0
5
5"
# complex mode: a real value confirms, a complex one does not
check_lines {-c} {{(72,0) in} {(72,12) in}} "0
72 in = 1.828800 m
1.828800
1.828800+0.304800i"

# Logarithms: log is ln, log10 is base 10 (lg is gone)
check ""   {100 ln}         4.605170
check ""   {100 log}        2
check ""   {100 ln}         4.605170
check ""   {2 alog}         100
check ""   {1000 log10}     3
check ""   {8 log2}         3
check ""   {100 lg}         "lg ???\n100"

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
check ""   {fix0 0 ln}      "ln ??? out of range\n0"
check ""   {fix0 inf}       "inf ??? out of range\n0"
check ""   {fix0 nan}       "nan ??? out of range\n0"
check "-c" {fix0 (inf,nan)} "(inf,nan) ??? out of range\n0"
check "-c" {fix0 (1e20,3)}  "100E+18"
# BUGS.md 39: a degrees complex angle round-trips
check ""   {2 asin sin}     "2"
# BUGS.md 34: a complex result from real values is shown, in real mode too
check_lines {} {{-4 sqrt} {4 sqrt} {sq}} "0
2i
2
4"
check ""   {-4 sqrt}        "2i"
check ""   {-4 sqrt sq}     "-4"
# ... and a negative real has a real odd root in real mode
check ""   {-8 3 ^/x}       "-2"
check ""   {-32 5 ^/x}      "-2"
check "-c" {-8 3 ^/x}       "1+1.732051i"
# BUGS.md 35: division by zero is an error, the stack unchanged
check ""   {1 0 /}          "/ ??? division by zero\n0"
check ""   {0 1/}           "1/ ??? division by zero\n0"
check "-c" {(1,1) (0,0) /}  "/ ??? division by zero\n0"
check "-c" {(1,1) (0,90)p /} "/ ??? division by zero\n0∠90"
# BUGS.md 36: a whole exponent multiplies, exactly
check "-c" {(1,1) sq ri}    "2"
check "-c" {(1,1) 2 ^x ri}  "2"
check "-c" {(1,1) cb}       "-2+2i"
# BUGS.md 38/10: two-pass statistics; constant x has no regression
check "" {{ 100000001 100000002 100000003 } sx} "1"
check "" {{ 100000001 100000002 100000003 } px} "0.816497"
check "" {{ 1,2 1,3 }} " n = 2                         x         y
 mean            ux uy         1  2.500000
 s.d.            sx sy         0  0.707107
 pop s.d.        px py         0  0.500000
 sum         sumx sumy         2         5
 sum sq    sumx2 sumy2         2        13
 min         minx miny         1         2
 lower q       lqx lqy         1  2.500000
 median          mx my         1  2.500000
 upper q       uqx uqy         1  2.500000
 max         maxx maxy         1         3

 no line: x is constant
 cov    0
 sumxy  5"
check "" {{ 1,2 2,2 3,2 }} " n = 3                         x         y
 mean            ux uy         2         2
 s.d.            sx sy         1         0
 pop s.d.        px py  0.816497         0
 sum         sumx sumy         6         6
 sum sq    sumx2 sumy2        14        12
 min         minx miny         1         2
 lower q       lqx lqy  1.500000         2
 median          mx my         2         2
 upper q       uqx uqy  2.500000         2
 max         maxx maxy         3         2

 y = a x + b
 a       0
 b       2
 corr   undefined, y is constant
 cov     0
 sumxy  12"
check "" {{ 1,2 2,2 3,2 } a} "0"

# --- Programs ---------------------------------------------------------------
# Recorded between 'prgm' and 'prgm'; a label's name runs it
check ""   "prgm lbl .hyp sq xy sq + sqrt rtn prgm 3 4 .hyp"   "5"
check ""   "prgm lbl .hyp sq xy sq + sqrt rtn prgm 3 4 gsb .hyp" "5"
# A loop with a test: the sum 1..n
set sum "prgm lbl .sum st0 0 lbl .top rc0 x=0 gto .done + 1 m0- drop gto .top lbl .done drop rtn prgm"
check ""   "$sum 10 .sum"    "55"
check ""   "$sum 100 .sum"   "5050"
# A label used as a command inside a program is a call
check ""   "prgm lbl .abs x<0 -- rtn lbl .f .abs 1 + rtn prgm -5 .f 7 .f +"   "14"
# The end of the program is a return; a label is no barrier
check ""   "prgm lbl .a 1 + lbl .b 2 * prgm 3 .a"   "8"
check ""   "prgm lbl .a 1 + lbl .b 2 * prgm 3 .b"   "6"
# A label has its dot, so it can share a name with a command or a statistic
check ""   "prgm lbl .sq 7 rtn prgm 3 .sq"       "7"
check ""   "prgm lbl .sq 7 rtn prgm 3 sq"        "9"
check ""   "prgm lbl a"                          "lbl a ??? a label starts with .\nprgm 000"
check ""   "gsb f"                               "gsb f ??? a label starts with .\n0"
check ""   "0 !"                                 "1"
check ""   "5 0 ncr"                             "1"
check ""   "5 0 npr"                             "1"
check ""   "-1 !"                                "! ??? needs a real number, 0 or more\n-1"
check ""   "prgm lbl .sq 7 rtn prgm 3 gsb .sq"   "7"
# Units and 'to' work in a program as they do when typed
check ""   "prgm lbl .conv to mm 1 in rtn prgm .conv"  "25.400000"

# The tests: the next step runs when the test is true, is skipped when false
foreach {y x op expected} {
    1 0 x=0  1    1 2 x=0  0    1 2 x!=0 1    1 0 x!=0 0    1 0 x≠0 0
    1 -2 x<0 1    1 0 x<0  0    1 2 x>0  1    1 0 x>0  0
    1 0 x<=0 1    1 2 x<=0 0    1 0 x≤0  1    1 0 x>=0 1    1 -2 x>=0 0   1 -2 x≥0 0
    2 2 x=y  1    2 3 x=y  0    2 3 x!=y 1    2 2 x!=y 0    2 2 x≠y 0
    3 2 x<y  1    2 2 x<y  0    2 3 x>y  1    2 2 x>y  0
    2 2 x<=y 1    2 3 x<=y 0    2 2 x≤y  1    2 2 x>=y 1    3 2 x>=y 0    3 2 x≥y 0
} {
    check "" "prgm lbl .t $op gto .yes 0 rtn lbl .yes 1 rtn prgm $y $x .t" "$expected"
}
# Real mode compares what it shows, the real parts; complex mode whole values
check ""   "prgm lbl .t x=0 gto .yes 0 rtn lbl .yes 1 rtn prgm -4 sqrt .t"            "1"
check "-c" "prgm lbl .t x=0 gto .yes 0 rtn lbl .yes 1 rtn prgm -4 sqrt .t"            "0"
check "-c" "prgm lbl .t x=y gto .yes 0 rtn lbl .yes 1 rtn prgm (1,2) (1,3) .t"        "0"
check "-c" "prgm lbl .t x=y gto .yes 0 rtn lbl .yes 1 rtn prgm (2,0) (2,0)p .t"   "1"
check "-c" "prgm lbl .t x<y gto .yes 0 rtn lbl .yes 1 rtn prgm (2,5) (1,9) .t"        "1"
# Typed, a test changes nothing
check ""   "1 x=0 5"        "5"
check ""   "x=y"            "x=y ??? needs 2 operands
0"

# stop and cont; gto and rtn from the keyboard
check ""   "prgm lbl .a 1 + stop 10 * rtn prgm 1 .a"          "2"
check ""   "prgm lbl .a 1 + stop 10 * rtn prgm 1 .a cont"     "20"
check ""   "prgm lbl .a 1 + lbl .b 10 * prgm 1 gto .b cont"    "10"
check ""   "prgm lbl .a 1 + lbl .b 10 * prgm 1 gto .b rtn cont" "20"
check ""   "cont"           "cont ??? no program
0"

# Errors stop the program at the step that failed; cont tries it again
check ""   "prgm lbl .a + 2 * rtn prgm 5 .a"   "+ ??? needs 2 operands
stopped at step 002 +
5"
check ""   "prgm lbl .a + 2 * rtn prgm 5 .a 1 cont"   "+ ??? needs 2 operands
stopped at step 002 +
12"
check ""   "prgm lbl .a 1 frog rtn prgm .a"    "frog ???
stopped at step 003 frog
1"
check ""   "prgm lbl .a gto .nowhere prgm .a"   "gto .nowhere ??? no such label
stopped at step 002 gto .nowhere
0"
check ""   "prgm lbl .a .a prgm .a"             ".a ??? too many calls pending
stopped at step 002 .a
0"
check ""   "prgm lbl .a gto .a prgm .a"         "run ??? step limit
stopped at step 001 lbl .a
0"
check ""   "gto .zz"         "gto .zz ??? no such label
0"
check ""   "gsb .zz"         "gsb .zz ??? no such label
0"
check ""   "lbl .a"          "lbl .a ??? only when recording
0"
check ""   "3 gsb"          "gsb ??? needs a label
3"
check ""   "prgm lbl .a lbl .a prgm 2"   "lbl .a ??? label exists
2"

# list and clp act in either mode and are never recorded
check ""   "list"           "no program
0"
check ""   "prgm lbl .a 2 * gto .a gsb .a stop rtn list prgm 4"   " 001 lbl .a
 002 2
 003 *
 004 gto .a
 005 gsb .a
 006 stop
>007 rtn
4"
check ""   "prgm lbl .a 2 * prgm clp list 3 .a"   "no program
.a ???
3"

# Recording line by line: the last step stands in for the stack
check_lines {} {prgm {lbl .a} sq prgm {3 .a}} "0
prgm 000
prgm 001 lbl .a
prgm 002 sq
0
9"
# q quits while recording
check_lines {} {prgm {lbl .a}} "0
prgm 000
prgm 001 lbl .a"

# --- Programs, slice 2: flags, counters, pse, stepping and editing -----------
# Flags: fs? runs the next step when set, fc? when clear
set fl "prgm lbl .f fs?1 10 fc?1 20 rtn prgm"
check ""   "$fl .f"              "20"
check ""   "$fl sf1 .f"          "10"
check ""   "$fl sf1 cf1 .f"      "20"
check ""   "$fl sf2 .f"          "20"
check ""   "$fl sf1 cla .f"      "20"
foreach n {0 9} {
    check "" "prgm lbl .f fs?$n 1 rtn prgm sf$n .f"   "1"
    check "" "prgm lbl .f fc?$n 1 rtn prgm sf$n 7 .f" "7"
}
# Typed, a flag test changes nothing
check ""   "fs?1 5"         "5"
check ""   "sfa"            "sfa ???
0"

# Counters. dse: 5 times round; isg from 1 to 3
check ""   "5 st0 prgm lbl .f 0 lbl .t 1 + dse0 gto .t rtn prgm .f"   "5"
check ""   "1.003 st1 prgm lbl .f 0 lbl .t rc1 int + isg1 gto .t rtn prgm .f"   "6"
check ""   "1.003 st1 prgm lbl .f 0 lbl .t rc1 int + isg1 gto .t rtn prgm .f rc1"   "4.003000"
# a step other than 1; dse stops at the limit
check ""   "fix5 0.01002 st2 prgm lbl .f 0 lbl .t 1 + isg2 gto .t rtn prgm .f rc2"   "12.01002"
check ""   "fix5 10.00203 st2 prgm lbl .f 0 lbl .t 1 + dse2 gto .t rtn prgm .f rc2"  "1.00203"
check ""   "fix5 10.00203 st2 prgm lbl .f 0 lbl .t 1 + dse2 gto .t rtn prgm .f"      "3.00000"
# the fraction is read to the nearest fifth place: 1.01 is a limit of 10
check ""   "1.01 st3 prgm lbl .f 0 lbl .t 1 + isg3 gto .t rtn prgm .f"   "10"
# typed, the memory changes and nothing is skipped
check ""   "fix3 5 st0 dse0 7 rc0"      "4.000"
check ""   "fix3 5 st0 isg0 rc0"        "6.000"
# a negative count, through zero
check ""   "fix3 -2.005 st3 isg3 rc3 isg3 rc3 isg3 rc3"   "1.005"
check ""   "fix3 -2.005 st3 isg3 isg3 rc3"                "0.005"
check ""   "fix3 0.005 st3 dse3 rc3"                      "-1.005"
# complex: the real part is the counter, the imaginary part is kept
check "-c" "fix3 (2.005,7) st0 isg0 rc0"   "3.005+7.000i"
check ""   "1e11 st4 isg4 cl"   "isg4 ??? not a counter
0"

# pse shows the stack as the program runs
check ""   "prgm lbl .f 1 pse 2 pse + rtn prgm .f"   "1
2
3"
check ""   "4 pse"          "4
4"

# sst applies one step and bst goes back one; both show the step
check ""   "prgm lbl .f 1 2 + rtn prgm gto .f sst sst sst sst"   "step 001 lbl .f
step 002 1
step 003 2
step 004 +
3"
check ""   "prgm lbl .f 1 2 + rtn prgm sst sst bst sst sst sst"   "step 001 lbl .f
step 002 1
step 002 1
step 002 1
step 003 2
step 004 +
3"
# past the last step is the program's end, then round to the top
check ""   "prgm 1 2 prgm sst sst sst sst +"   "step 001 1
step 002 2
step 003 rtn
step 001 1
3"
check ""   "prgm 1 prgm bst"    "step 000
0"
# sst into a test honours it
check ""   "prgm x=0 5 6 prgm 1 sst sst"   "step 001 x=0
step 003 6
6"
check ""   "sst"            "sst ??? no program
0"
check ""   "bst"            "bst ??? no program
0"

# Editing: steps go in after the pointer, which 'at' moves
check ""   "prgm lbl .a 1 + rtn at 1 2 * list prgm 3 .a"   " 001 lbl .a
 002 2
>003 *
 004 1
 005 +
 006 rtn
7"
check ""   "prgm lbl .a 1 + rtn at 0 9 list prgm"   ">001 9
 002 lbl .a
 003 1
 004 +
 005 rtn
0"
check ""   "prgm lbl .a 1 + rtn at 0 list prgm"   " 001 lbl .a
 002 1
 003 +
 004 rtn
0"
# at a label; a number comes before a label of the same name
check ""   "prgm lbl .a 1 + lbl .b 2 * at .a 10 * prgm 3 .a"   "62"
check ""   "prgm 5 lbl .1 6 at 1 del list prgm"   " 001 lbl .1
 002 6
0"
# del takes the step at the pointer; the pointer moves back
check ""   "prgm lbl .a 1 + 5 * rtn at 3 del del list prgm 3 .a"   ">001 lbl .a
 002 5
 003 *
 004 rtn
15"
check ""   "prgm lbl .a 1 + frog rtn at 4 del prgm 3 .a"   "4"
# a deleted label's name is free again
check ""   "prgm lbl .a 1 at .a del lbl .a 2 prgm .a"   "1"
# sst and bst move the pointer when recording, and stop at the ends
check ""   "prgm 1 2 3 bst bst 9 sst sst sst 8 bst bst bst bst bst bst 7 list prgm"   ">001 7
 002 1
 003 9
 004 2
 005 3
 006 8
0"
# prgm always starts at the end
check ""   "prgm 1 2 at 0 prgm prgm 3 list prgm"   " 001 1
 002 2
>003 3
0"
# changing the program ends a stopped run: cont starts from the top
check ""   "prgm lbl .a 1 stop 2 rtn prgm .a prgm 9 prgm cont +"   "2"
check ""   "prgm lbl .a 1 stop 2 rtn prgm .a prgm list prgm cont" " 001 lbl .a
 002 1
 003 stop
 004 2
>005 rtn
2"
# errors
check ""   "prgm 1 at 5 at zz at 0 del prgm"   "at 5 ??? no such step
at zz ??? no such label
del ??? no step
0"
check ""   "del at 3"       "del ??? only when recording
at 3 ??? only when recording
0"
check ""   "prgm 1 at"      "at ??? needs a step or a label
prgm 001 1"
# while recording, the step at the pointer stands in for the stack
check_lines {} {prgm {lbl .a 1 +} {at 1} {2 *} bst del prgm {3 4 .a}} "0
prgm 000
prgm 003 +
prgm 001 lbl .a
prgm 003 *
prgm 002 2
prgm 001 lbl .a
0
13"

# --- Programs, slice 3: a live session, and the listing for the window -------

# Lines from a pipe are all waiting from the start, so without -w they must
# not stop a program: this one runs 20000 steps with a line still to come
check_lines {} {{5000 st0 prgm lbl .f 0 lbl .t 1 + dse0 gto .t rtn prgm} .f {2 *}} "0
5000
5000
10000"

# -w: the listing is sent when the program, the edit pointer or the stopped
# step has changed, and not otherwise
check_lines {-w} {{prgm lbl .a 1 +} {at 1} 5 prgm 7 {clp}} "0
@begin rec
@ 001 lbl .a
@ 002 1
@>003 +
@end
prgm 003 +
@begin rec
@>001 lbl .a
@ 002 1
@ 003 +
@end
prgm 001 lbl .a
@begin rec
@ 001 lbl .a
@>002 5
@ 003 1
@ 004 +
@end
prgm 002 5
@begin run
@ 001 lbl .a
@ 002 5
@ 003 1
@ 004 +
@end
0
7
@begin run
@end
7"
check_lines {-w} {{prgm lbl .a 1 + stop 2 + rtn prgm} {1 .a} cont} "0
@begin run
@ 001 lbl .a
@ 002 1
@ 003 +
@ 004 stop
@ 005 2
@ 006 +
@ 007 rtn
@end
0
@begin run
@ 001 lbl .a
@ 002 1
@ 003 +
@ 004 stop
@>005 2
@ 006 +
@ 007 rtn
@end
2
@begin run
@ 001 lbl .a
@ 002 1
@ 003 +
@ 004 stop
@ 005 2
@ 006 +
@ 007 rtn
@end
4"

# `make wintest` runs hp.exe through podman and wine, where its standard input
# is not a Windows pipe and cannot be looked into: the checks that depend on
# a line being seen while a program runs are skipped there, and say so.
set sees_input [expr {[llength $hp_cmd] == 1}]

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
lassign [live {0 {prgm lbl .a 1 m0+ gto .a prgm} 0 .a 500 rc0 200 cont 500 rc0 200 {}} 1] out ms
set xs [regexp -all -inline -line {^\d+$} $out]
check_live "a line stops a running program" {[regexp -all {stopped at step 00[1-4] } $out] == 2} 1
check_live "and not by the step limit" {![string match *limit* $out]} 1
check_live "cont carries on from where it stopped" {[lindex $xs 5] > [lindex $xs 3] && [lindex $xs 3] > 0} 1
check_live "the stopped step is marked in the listing" {[regexp -all -line {^@>00[1-4] } $out] == 2} 1

# The line that stopped the program is then obeyed as usual
lassign [live {0 {prgm lbl .a gto .a prgm} 0 .a 500 {3 4 +}} 1] out ms
check_live "the line that stops a program is obeyed" \
    {[string match "*stopped at step 00*" $out] && [string match "*\n7\n" $out]} 1

# pse waits a second in a live session, unless a line arrives first
lassign [live {0 {prgm lbl .p 1 pse 2 pse + rtn prgm} 0 .p 2500 {}}] out ms
check_live "pse pauses and the program finishes" \
    {[string match "*\n1\n2\n3\n" $out] && $ms >= 2500}
lassign [live {0 {prgm lbl .p 1 pse 2 pse + rtn prgm} 0 .p 300 5}] out ms
check_live "a line during a pause stops the program" \
    {[string match "*\n1\nstopped at step 004 2\n*" $out] && [string match "*\n5\n" $out] && $ms < 1500} 1
lassign [live {0 {prgm lbl .p 1 pse 2 + rtn prgm} 0 sst 0 sst 0 sst 0 sst 0 sst 0 sst}] out ms
check_live "pse does not pause under sst" {[string match "*\n3\n" $out] && $ms < 900}

# --- Programs, slice 4a: the index memory and the indirect forms -------------

# i is a memory like the others
check {} "3 sti rci" "3"
check {} "3 sti 2 mi+ rci" "5"
check {} "3 sti 2 mi- rci" "1"
check {} "3 sti 2 mi* rci" "6"
check {} "3 sti 2 mi/ rci" "1.500000"
check {} "3 sti 8 swi rci" "8"
check {} "3 sti 8 swi" "3"
check {} "3 sti cli rci" "0"
check {} "3 sti cla rci" "0"
check {} "complex (1,2) sti rci" "1+2i"
check {} "1.5 sti 2 st1 msh" "  0: 0
  1: 2
  2: 0
  3: 0
  4: 0
  5: 0
  6: 0
  7: 0
  8: 0
  9: 0
  i: 1.500000
2"

# (i) is the memory whose number is in i
check {} "5 sti 7 st(i) rc5" "7"
check {} "9 st4 4 sti rc(i)" "9"
check {} "2 sti 10 st2 4 m(i)+ rc2" "14"
check {} "2 sti 10 st2 4 m(i)- rc2" "6"
check {} "2 sti 10 st2 4 m(i)* rc2" "40"
check {} "2 sti 10 st2 4 m(i)/ rc2" "2.500000"
check {} "0 sti 6 st0 1 sw(i) rc0" "1"
check {} "9 sti 6 st9 cl(i) rc9" "0"
check {} "2.9 sti 6 st2 rc(i)" "6"
check {} "complex (3,8) sti 6 st3 rc(i)" "6"
check {} "2 sti 3.005 st2 isg(i) rc2" "4.005000"
check {} "2 sti 3 st2 dse(i) rc2" "2"
check {} "4 sti isgi rci" "5"
check {} "12 sti rc(i)" "rc(i) ??? no memory 12
12"
check {} "10 sti 1 st(i)" "st(i) ??? no memory 10
1"
check {} "-1 sti cl(i)" "cl(i) ??? no memory -1
-1"
check {} "1e20 sti rc(i) fix0" "rc(i) ??? no memory ?
100E+18"
check {} "cla st(i)" "st(i) ??? needs 1 operand
0"

# Counting in i and working through the memories with (i)
check {} "10 st1 20 st2 30 st3 prgm lbl .sum 0 lbl .t rc(i) + dsei gto .t rtn prgm 3 sti .sum" "60"

# gto (i) and gsb (i) go to the label named by the number in i
check {} "prgm lbl .pick sti gsb (i) rtn lbl .1 10 rtn lbl .2 20 rtn lbl .3 30 rtn prgm 2 .pick" "20"
check {} "prgm lbl .a gto (i) lbl .1 10 rtn lbl .2 20 rtn prgm 1 sti .a" "10"
check {} "prgm lbl .3 100 rtn prgm 3.7 sti gsb (i)" "100"
check {} "prgm lbl .3 100 rtn prgm 3 sti gto (i) cont" "100"
check {} "prgm lbl .a gto (i) prgm 7 sti .a" "gto (i) ??? no such label .7
stopped at step 002 gto (i)
7"
check {} "4 sti gsb (i)" "gsb (i) ??? no such label .4
4"
check {} "prgm lbl .a gsb (i) lbl .2 42 prgm list" "001 lbl .a
002 gsb (i)
003 lbl .2
004 42
0"
check {} "prgm lbl (i) prgm list" "lbl (i) ??? not a label name
no program
0"

# --- Programs, slice 4b: solve and integ --------------------------------------

# solve: the guesses in y and x are a bracket; the root is left in x, the
# estimate before it in y and the function there in z
check {} "prgm lbl .f sq 2 - rtn prgm 1 2 solve .f" "1.414214"
check {} "prgm lbl .f sq 2 - rtn prgm 2 1 solve .f" "1.414214"
check {} "prgm lbl .f sq 2 - rtn prgm -2 -1 solve .f" "-1.414214"
check {} "prgm lbl .f sq 2 - rtn prgm 1 2 solve .f r" "1.414214"
check {} "prgm lbl .f 3 - rtn prgm 3 5 solve .f r r" "0"
check {} "prgm lbl .f sq 1 - * 1 - rtn prgm 1 2 solve .f" "1.324718"
check {} "radians prgm lbl .f cos rtn prgm 1 2 solve .f 2 *" "3.141593"
# no change of sign between the guesses: the search goes outward
check {} "prgm lbl .f sq 2 - rtn prgm 3 4 solve .f" "1.414214"
check {} "prgm lbl .f exp 5 - rtn prgm 0 0 solve .f exp" "5"
# a root of high order takes longer than the search may
check {} "prgm lbl .f cb rtn prgm -1 2 solve .f 1e9 * nint" "0"
# what was under the guesses is kept
check {-v} "prgm lbl .f 3 - rtn prgm 8 9 3 5 solve .f" "t: 8
s: 9
z: 0
y: 5
x: 3"
# failures leave the stack as it was
check {} "prgm lbl .f sq 1 + rtn prgm 1 2 solve .f +" "solve .f ??? no root
3"
check {} "1 2 solve .nope" "solve .nope ??? no such label
2"
check {} "prgm lbl .f sq rtn prgm cla 1 solve .f" "solve .f ??? needs 2 operands
1"
check {} "solve" "solve ??? needs a label
0"
check {} "prgm lbl .f ln rtn prgm -3 -2 solve .f +" "solve .f ??? needs a real value
-5"
check {} "prgm lbl .f drop drop drop drop drop rtn prgm 1 2 solve .f +" "solve .f ??? needs a real value
3"
check {} "prgm lbl .f 1 0 / rtn prgm 1 2 solve .f +" "/ ??? division by zero
3"
check {} "prgm lbl .f sq 2 - stop rtn prgm 1 2 solve .f +" "stop ??? inside solve or integ
3"
check {} "prgm lbl .f gsb .f rtn prgm 1 2 solve .f +" ".f ??? too many calls pending
3"
# by the label whose number is in i
check {} "prgm lbl .3 sq 2 - rtn prgm 3 sti 1 2 solve (i)" "1.414214"
check {} "3 sti 1 2 solve (i)" "solve (i) ??? no such label .3
2"

# solve as a step: the program carries on after it, and stops at it when
# it fails
check {} "prgm lbl .f sq 2 - rtn lbl .go 1 2 solve .f 10 * rtn prgm .go" "14.142136"
check {} "prgm lbl .f sq rc0 - rtn lbl .root st0 drop 0 rc0 1 + solve .f rtn prgm 9 .root" "3"
check {} "prgm lbl .f sq 1 + rtn lbl .go 1 2 solve .f 5 rtn prgm .go" "solve .f ??? no root
stopped at step 009 solve .f
2"
check {} "prgm lbl .f 0 / rtn lbl .go 1 2 solve .f 5 rtn prgm .go +" "/ ??? division by zero
stopped at step 008 solve .f
3"
check {} "prgm lbl .f sq 2 - rtn lbl .go 1 2 solve .f 10 * rtn prgm list" "001 lbl .f
002 sq
003 2
004 -
005 rtn
006 lbl .go
007 1
008 2
009 solve .f
010 10
011 *
012 rtn
0"
# one step under sst; a stopped program is not disturbed by a solve typed
check_lines {} {{prgm lbl .f sq 2 - rtn lbl .go 1 2 solve .f 10 * rtn prgm} {gto .go} sst sst sst sst sst} "0
0
0
step 006 lbl .go
0
step 007 1
1
step 008 2
2
step 009 solve .f
1.414214
step 010 10
10"
check_lines {} {{prgm lbl .f sq 2 - rtn lbl .go 7 stop 1 + rtn prgm} .go {cl 1 2 solve .f} {cl 7 cont}} "0
0
7
1.414214
8"

# integ: lower limit in y, upper in x; the integral in x, its error in y
check {} "radians prgm lbl .f sin rtn prgm 0 pi integ .f" "2"
check {} "radians prgm lbl .f sin rtn prgm pi 0 integ .f" "-2"
check {} "prgm lbl .f 1/ rtn prgm 1 e integ .f fix9" "1.000000000"
check {} "prgm lbl .f sq 1 + 1/ 4 * rtn prgm 0 1 integ .f fix9" "3.141592654"
check {} "prgm lbl .f sqrt rtn prgm 0 1 integ .f" "0.666667"
check {} "prgm lbl .f sq rtn prgm 0 3 integ .f r 1e-9 - x<0 drop" "9"
check {} "prgm lbl .f sq rtn prgm 2 2 integ .f" "0"
check {-v} "prgm lbl .f drop 1 rtn prgm 8 9 2 7 integ .f" "s: 8
z: 9
y: 0
x: 5"
check {} "prgm lbl .f 1/ rtn prgm 0 1 integ .f +" "integ .f ??? did not converge
1"
check {} "prgm lbl .f ln rtn prgm -2 -1 integ .f +" "integ .f ??? needs a real value
-3"
check {} "0 1 integ .nope" "integ .nope ??? no such label
1"
check {} "prgm lbl .f sq rtn lbl .go 0 3 integ .f 1 + rtn prgm .go" "10"
# one inside another: the double integral of sin(xy) over the unit square,
# and a root of an integral
check {} "radians prgm lbl .in rc0 * sin rtn lbl .out st0 drop 0 1 integ .in rtn prgm 0 1 integ .out" "0.239812"
check {} "prgm lbl .f 2 * rtn lbl .area st1 drop 0 rc1 integ .f 9 - rtn prgm 1 5 solve .area" "3"

# In a live session a line stops a solve or an integ like any program; it
# is abandoned, with the stack as it was. The function is slow (a million
# turns of a loop) but well inside the step limit, and has no root.
set slow {lbl .f sq 1 + st1 drop 1e6 st0 lbl .t dse0 gto .t rc1 rtn}
lassign [live [list 0 "prgm $slow prgm" 0 {2 5 integ .f} 500 + 200 {}] 1] out ms
check_live "a line stops an integ typed" {[string match "*\nstopped in integ .f\n*" $out]} 1
check_live "and the stack is as it was" {[string match "*\n7\n" $out]} 1
lassign [live [list 0 "prgm $slow lbl .go 2 5 solve .f 1 rtn prgm" 0 .go 500 + 200 {}] 1] out ms
check_live "a line stops a solve step" {[string match "*\nstopped at step 017 solve .f\n*" $out]} 1
check_live "the program stands at the step, the stack as it was" \
    {[regexp -line {^@>017 solve .f$} $out] && [string match "*\n7\n" $out]} 1

# --- Matrices, slice 1: a matrix as a value -----------------------------------

# entry: brackets are tokens wherever they stand; shown on one line as typed
check {} "\[ \[1 2] \[3 4] ]" "\[ \[1 2] \[3 4] ]"
check {} "\[\[1 2]\[3 4]]" "\[ \[1 2] \[3 4] ]"
check {} "fix0 \[\[1]]" "\[ \[1] ]"
check {} "fix0 \[\[1 2 3]]" "\[ \[1 2 3] ]"
check {} "fix0 \[\[1]\[2]\[3]]" "\[ \[1] \[2] \[3] ]"
check {} "fix2 \[\[1 pi]\[e -2.5]]" "\[ \[1.00 3.14] \[2.72 -2.50] ]"
check {-c} "\[\[1 (0,1)]\[(2,-3) 4]]" "\[ \[1 i] \[2-3i 4] ]"
check {-comma} "\[\[1,5 2]]" "\[ \[1,500000 2] ]"
check {-c -comma} "\[\[(1,5;2) 2]]" "\[ \[1,500000+2i 2] ]"
check {-v} "7 \[\[1 2]] 8" "z: 7
y: \[ \[1 2] ]
x: 8"
# a flat list is still statistics, and a matrix leaves the statistics alone
check {} "{ 1 2 3 } \[\[9 9]] drop ux" "2"
# a long line
check {} "fix0 \[\[1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32]] dim" "32"

# mistakes give the matrix up, and the rest of it is passed over
check {} "\[\[1 2]\[3]] 7" "] ??? ragged matrix
7"
check {} "\[\[1 2]\[3 x]\[5 6]] 7" "x ??? not a number
7"
check {} "\[\[1 \[2]]\[3 4]] 7" "\[ ??? inside a row
7"
check {} "\[\[1 2] 5 \[3 4]] 7" "5 ??? outside a row
7"
check {} "\[\[]] 7" "] ??? empty row
7"
check {} "\[\[1 2]" "= ??? matrix not closed
0"

# a single row needs no brackets of its own
check {} "fix0 \[1 2 3]" "\[ \[1 2 3] ]"
check {} "fix0 \[ 1 2 3 ] T" "\[ \[1] \[2] \[3] ]"
check {-c} "fix0 \[(1,2) 3]" "\[ \[1+2i 3] ]"
check {} "fix0 \[\[1 2]\[3 4]] \[5 6] T *" "\[ \[17] \[39] ]"
check {} "\[ ] 7" "] ??? empty matrix
7"
check {} "\[1 \[2] 3] 7" "\[ ??? inside a row
7"
check {} "\[1 x 3] 7" "x ??? not a number
7"
check {} "\[x 3] 7" "x ??? not a number
7"
check {} "\[1 2" "= ??? matrix not closed
0"
check_lines {} [list "fix0 \[1 2" "3]"] "0
2
\[ \[1 2 3] ]"
# braces are for statistics: a matrix in them is refused and passed over
check {} "{{1 2}{3 4}} 7" "{ ??? a matrix is entered as \[ \[1 2] \[3 4] ]
7"
check {} "\[ { 1 } ] 7" "{ ??? not a number
7"
check_lines {} [list "{{1 2}" "5"] "0
{ ??? a matrix is entered as \[ \[1 2] \[3 4] ]
0
5"

# over several lines: the rows so far are counted; a mistake is not carried
# to the next line
check_lines {} [list "\[\[1 2]" "\[3 4]" "]" "\[\[1 2]\[3 x]" "5 ]"] "0
1
2
\[ \[1 2] \[3 4] ]
x ??? not a number
\[ \[1 2] \[3 4] ]
] ???
5"

# building
check {} "fix0 3 idn" "\[ \[1 0 0] \[0 1 0] \[0 0 1] ]"
check {} "fix0 2 3 zero" "\[ \[0 0 0] \[0 0 0] ]"
check {} "fix0 7 2 3 zero drop" "7"
check {} "0 idn" "idn ??? needs a whole size from 1 to 32
0"
check {} "2.5 idn" "idn ??? needs a whole size from 1 to 32
2.500000"
check {} "2 33 zero" "zero ??? needs a whole size from 1 to 32
33"
check {} "cla 3 zero" "zero ??? needs 2 operands
3"
check {} "\[\[1]] idn drop" "idn ??? not for a matrix
0"

# T and dim
check {} "fix0 \[\[1 2 3]\[4 5 6]] T" "\[ \[1 4] \[2 5] \[3 6] ]"
check {} "fix0 \[\[1 2 3]\[4 5 6]] T T" "\[ \[1 2 3] \[4 5 6] ]"
check {-c} "fix0 \[\[(1,2) 3]] T" "\[ \[1+2i] \[3] ]"
check {-v} "\[\[1 2 3]\[4 5 6]] fix0 dim" "z: \[ \[1 2 3] \[4 5 6] ]
y: 2
x: 3"
check {} "5 T" "T ??? needs a matrix
5"
check {} "cla dim" "dim ??? needs 1 operand
0"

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
check {} "fix0 \[\[1 2]] split" "split ??? not for a matrix
\[ \[1 2] ]"
check {-c} "fix0 \[\[1 2]] to_pol" "to_pol ??? not for a matrix
\[ \[1 2] ]"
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
check {} "prgm lbl .f drop \[\[1]] rtn prgm 1 2 solve .f +" "solve .f ??? needs a real value
3"
check {} "prgm lbl .f rtn prgm \[\[1]] 2 solve .f drop" "solve .f ??? not for a matrix
\[ \[1] ]"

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
check {-c} "fix0 \[\[1 (0,1)]] (0,1) *" "\[ \[i -1] ]"
check {-c} "fix0 (2,0) to_pol \[\[1 2]] *" "\[ \[2 4] ]"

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
check {-c} "fix0 \[\[1 (0,1)]] _" "\[ \[1 -i] ]"
check {-c} "fix0 \[\[1 (0,1)]] T _" "\[ \[1] \[-i] ]"
check {} "fix0 \[\[1 -2]] _" "\[ \[1 -2] ]"

# the Hermitian conjugate, typed as the dagger or H: T _ in one step; a
# number is conjugated
check {-c} "fix0 \[\[1 (0,1)]] \u2020" "\[ \[1] \[-i] ]"
check {-c} "fix0 \[\[1 (0,1)]] H" "\[ \[1] \[-i] ]"
check {-c} "fix0 \[\[(1,2) 3]\[4 (5,-6)]] H" "\[ \[1-2i 4] \[3 5+6i] ]"
check {} "fix0 \[\[1 2]\[3 4]] H" "\[ \[1 3] \[2 4] ]"
check {} "fix0 \[\[1 2 3]] \u2020" "\[ \[1] \[2] \[3] ]"
check {-c} "fix0 (3,4) H" "3-4i"
check {-c} "fix0 (3,4) \u2020" "3-4i"
check {} "fix0 5 H" "5"
check {} "prgm lbl .a H rtn prgm fix0 \[\[1 2]] gsb .a" "\[ \[1] \[2] ]"
check {-v} "fix0 7 \[\[1 2]] --" "y: 7
x: \[ \[-1 -2] ]"

# from memories, and in a program
check {} "fix0 \[\[1 2]\[3 4]] st1 \[\[0 1]\[1 0]] st2 rc1 rc2 * rc2 rc1 * -" "\[ \[-1 -3] \[3 1] ]"
check {} "fix0 prgm lbl .a ^ * rtn prgm \[\[1 2]\[3 4]] .a" "\[ \[7 10] \[15 22] ]"

# --- Matrices, slice 3: inverse, solution, determinant ------------------------

# 1/ is the inverse
check {} "fix2 \[\[1 2]\[3 4]] 1/" "\[ \[-2.00 1.00] \[1.50 -0.50] ]"
check {} "fix0 \[\[0 1]\[1 0]] 1/" "\[ \[0 1] \[1 0] ]"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] 1/" "\[ \[0 0 1] \[-2 1 3] \[3 -1 -5] ]"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] ^ 1/ *" "\[ \[1 0 0] \[0 1 0] \[0 0 1] ]"
check {-c} "fix2 \[\[(0,1) 0]\[0 2]] 1/" "\[ \[-i 0.00] \[0.00 0.50] ]"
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
check {-c} "fix4 \[\[(0,2)]\[(0,4)]] \[\[1]\[2]] /" "\[ \[2.0000i] ]"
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
check {} "\[\[1 2]\[3 4]] det 2 + 1e300 *" "0"
check {} "fix0 \[\[7]] det" "7"
check {} "fix0 \[\[2 1 1]\[1 3 2]\[1 0 0]] det" "-1"
check {} "\[\[1 2 3 4]\[5 6 7 8]\[2 6 4 8]\[3 1 1 2]] det 72 - 1e300 *" "0"
check {} "fix6 \[\[2 1 0 0 1]\[1 3 1 0 0]\[0 1 4 1 0]\[0 0 1 5 1]\[1 0 0 1 6]] det" "442.000000"
check {} "fix0 \[\[1 2]\[2 4]] det" "0"
check {} "fix0 \[\[1 2 3 4 5]\[2 4 6 8 10]\[0 1 2 1 0]\[0 0 1 2 1]\[0 0 0 1 2]] det" "0"
check {-c} "fix0 \[\[(0,1) 0]\[0 (0,1)]] det" "-1"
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
check {-c} "fix0 \[\[(0,3) 4]] norm" "5"
check {} "fix4 \[\[1 2]\[3 4]] norm" "5.4772"
check {} "fix0 5 norm" "norm ??? needs a matrix
5"
check {} "fix0 tr" "tr ??? needs 1 operand
0"

# in a program
check {} "fix0 prgm lbl .a ^ det xy 1/ rtn prgm \[\[1 2]\[3 4]] .a drop" "-2"

# --- Matrices, slice 4: elements ----------------------------------------------

# A row col get: the element in x, the matrix kept in y
check {} "fix0 \[\[1 2 3]\[4 5 6]] 2 3 get" "6"
check {} "fix0 \[\[1 2 3]\[4 5 6]] 1 1 get" "1"
check {} "fix0 \[\[1 2 3]\[4 5 6]] 2 3 get drop" "\[ \[1 2 3] \[4 5 6] ]"
check {-v} "fix0 8 \[\[1 2]\[3 4]] 2 1 get" "z: 8
y: \[ \[1 2] \[3 4] ]
x: 3"
check {-c} "fix0 \[\[1 (2,3)]] 1 2 get" "2+3i"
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
check {-c} "fix0 \[\[1 2]\[3 4]] (0,1) 1 2 put" "\[ \[1 i] \[3 4] ]"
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
check {} "fix0 prgm lbl .d 1 1 get xy 2 2 get xy drop + rtn prgm \[\[1 2]\[3 4]] .d" "5"

# --- Matrices, slice 5: singular values ---------------------------------------

# sv: the singular values as a column, largest first
check {} "fix4 \[\[3 0]\[0 4]] sv" "\[ \[4.0000] \[3.0000] ]"
check {} "fix4 \[\[3 4]] sv" "\[ \[5.0000] ]"
check {} "fix4 \[\[3]\[4]] sv" "\[ \[5.0000] ]"
check {} "fix4 \[\[1 1]\[1 1]] sv" "\[ \[2.0000] \[0.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]\[5 6]] sv" "\[ \[9.5255] \[0.5143] ]"
check {-c} "fix4 \[\[(0,1) 0]\[0 2]] sv" "\[ \[2.0000] \[1.0000] ]"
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
check {-c} "fix4 \[\[(1,1) 2]\[3 (0,4)]] svd _ T * * \[\[(1,1) 2]\[3 (0,4)]] - norm 1 +" "1.0000"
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
check {-c} "fix4 \[\[1 (0,1)]\[(0,1) -1]] null" "\[ \[0.7071] \[0.7071i] ]"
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
check {-c} "fix4 \[\[(0,2)]] pinv" "\[ \[-0.5000i] ]"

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
check {} "fix4 prgm lbl .fit pinv xy * rtn prgm \[\[1]\[3]\[2]\[5]] \[\[1 0]\[1 1]\[1 2]\[1 3]] .fit" "\[ \[1.1000] \[1.1000] ]"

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
check {-c} "fix4 \[\[0 1]\[-1 0]] ev" "\[ \[1.0000i] \[-1.0000i] ]"
check {-c} "fix4 \[\[1 -2]\[2 1]] ev" "\[ \[1.0000+2.0000i] \[1.0000-2.0000i] ]"
check {-c} "fix4 \[\[0 0 1]\[1 0 0]\[0 1 0]] ev" "\[ \[1.0000] \[-0.5000+0.8660i] \[-0.5000-0.8660i] ]"
check {-c} "fix4 \[\[(0,1) 1]\[0 2]] ev" "\[ \[2.0000] \[i] ]"
check {-c} "fix4 \[\[2 (0,1)]\[(0,-1) 2]] ev" "\[ \[3.0000] \[1.0000] ]"

# eig: V and D, with A V = V D
check {} "fix4 \[\[2 0]\[0 3]] eig" "\[ \[3.0000 0.0000] \[0.0000 2.0000] ]"
check {} "fix4 \[\[2 0]\[0 3]] eig drop" "\[ \[0.0000 1.0000] \[1.0000 0.0000] ]"
check {} "fix4 \[\[2 1]\[1 2]] eig drop" "\[ \[0.7071 0.7071] \[0.7071 -0.7071] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig" "\[ \[5.0000 0.0000] \[0.0000 2.0000] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig drop" "\[ \[0.7071 -0.4472] \[0.7071 0.8944] ]"
check {} "fix4 \[\[4 1]\[2 3]] eig xy st1 xy * rc1 1/ *" "\[ \[4.0000 1.0000] \[2.0000 3.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {} "fix4 \[\[0 1 0]\[0 0 1]\[6 -11 6]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {-c} "fix4 \[\[2 0 1]\[1 3 0]\[0 1 4]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {-c} "fix4 \[\[1 -2]\[2 1]] eig drop" "\[ \[0.7071 0.7071] \[-0.7071i 0.7071i] ]"
check {-c} "fix4 \[\[1 -2]\[2 1]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {-c} "fix4 \[\[(0,1) 1]\[0 2]] st0 eig st1 drop st2 rc0 rc2 * rc2 rc1 * - norm 1 +" "1.0000"
check {} "fix4 3 idn eig" "\[ \[1.0000 0.0000 0.0000] \[0.0000 1.0000 0.0000] \[0.0000 0.0000 1.0000] ]"
check {} "fix4 \[\[1 1]\[0 1]] eig" "\[ \[1.0000 0.0000] \[0.0000 1.0000] ]"
check {-v} "fix0 9 \[\[2]] eig" "z: 9
y: \[ \[1] ]
x: \[ \[2] ]"

# refusals: the matrix stays
check {} "rres fix0 \[\[0 1]\[-1 0]] ev" "ev ??? complex result
\[ \[0 1] \[-1 0] ]"
check {} "rres fix0 \[\[1 2]\[-2 1]] eig" "eig ??? complex result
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
check {} "fix4 prgm lbl .big ev 1 1 get xy drop rtn prgm \[\[2 1]\[1 2]] .big" "3.0000"

# in a program: recorded as typed, a step each; sst steps through it
check {} "fix0 prgm lbl .a \[\[1 2]\[3 4]] T rtn prgm .a" "\[ \[1 3] \[2 4] ]"
check {} "prgm lbl .a \[\[1 2]] rtn prgm list" "001 lbl .a
002 \[
003 \[
004 1
005 2
006 ]
007 ]
008 rtn
0"
check_lines {} [list "prgm lbl .a \[\[1 2]] T rtn prgm" "fix0 gto .a" sst sst sst sst sst sst sst sst] "0
0
0
step 001 lbl .a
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

# a negative eigenvalue makes the root complex: refused under rres
check {} "rres fix0 \[\[1 2]\[3 4]] sqrt" "sqrt ??? complex result
\[ \[1 2] \[3 4] ]"
check {-c} "fix4 \[\[1 2]\[3 4]] sqrt" "\[ \[0.5537+0.4644i 0.8070-0.2124i] \[1.2104-0.3186i 1.7641+0.1458i] ]"
check {-c} "fix4 \[\[0 1]\[1 0]] ln" "\[ \[1.5708i -1.5708i] \[-1.5708i 1.5708i] ]"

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
check {} "rres fix1 \[\[1 2]\[3 4]] 0.5 ^x" "^x ??? complex result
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
check {} "rres fix0 -2 \[\[1 2]\[3 4]] ^x" "^x ??? complex result
\[ \[1 2] \[3 4] ]"
check {} "fix0 2 \[\[1 2 3]] ^x" "^x ??? needs a square matrix
\[ \[1 2 3] ]"

# in a program
check {} "prgm lbl .a exp rtn prgm fix4 \[\[0 1]\[0 0]] gsb .a" "\[ \[1.0000 1.0000] \[0.0000 1.0000] ]"

# --- Matrices, slice 9: trigonometric and hyperbolic functions ---------------

# the angle mode is honoured, as for a number
check {} "fix4 \[\[30 0]\[0 90]] sin" "\[ \[0.5000 0.0000] \[0.0000 1.0000] ]"
check {} "fix4 \[\[0.5 0]\[0 1]] asin" "\[ \[30.0000 0.0000] \[0.0000 90.0000] ]"
check {} "fix4 \[\[1 2]\[3 4]] sin" "\[ \[0.0174 0.0349] \[0.0523 0.0697] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] sin" "\[ \[-0.4656 -0.1484] \[-0.2226 -0.6882] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] cos" "\[ \[0.8554 -0.1109] \[-0.1663 0.6891] ]"
check {} "radians fix4 \[\[1 2]\[3 4]] tan" "\[ \[-0.6051 -0.3127] \[-0.4691 -1.0742] ]"
# complex mode is radians
check {-c} "fix4 \[\[30 0]\[0 90]] sin" "\[ \[-0.9880 0.0000] \[0.0000 0.8940] ]"

# the inverses undo them
check {} "fix4 \[\[0.1 0.2]\[0.3 0.4]] asin sin" "\[ \[0.1000 0.2000] \[0.3000 0.4000] ]"
check {} "fix4 \[\[0.2 0.1]\[0.1 0.2]] acos cos" "\[ \[0.2000 0.1000] \[0.1000 0.2000] ]"
check {} "fix4 \[\[1 2]\[3 4]] atan tan" "\[ \[1.0000 2.0000] \[3.0000 4.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] asec sec" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[3 1]\[1 3]] acsc csc" "\[ \[3.0000 1.0000] \[1.0000 3.0000] ]"
check {} "fix4 \[\[2 1]\[1 2]] acot cot" "\[ \[2.0000 1.0000] \[1.0000 2.0000] ]"
# to nine places: the off-diagonal elements are rounding residue (e-17), an
# exact 0 only by the luck of the build
check {} "fix4 \[\[3 1]\[1 3]] csc \[\[3 1]\[1 3]] sin * 1e9 * nint 1e9 /" "\[ \[1.0000 0.0000] \[0.0000 1.0000] ]"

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
check {} "rres fix0 \[\[1 2]\[3 4]] asin" "asin ??? complex result
\[ \[1 2] \[3 4] ]"
check {} "fix0 \[\[0 0]\[0 90]] cot" "cot ??? not finite at an eigenvalue
\[ \[0 0] \[0 90] ]"
check {} "fix0 \[\[1 0]\[0 1]] atanh" "atanh ??? not finite at an eigenvalue
\[ \[1 0] \[0 1] ]"
check {-c} "fix4 \[\[1 2]\[3 4]] asin" "\[ \[0.0849+0.5651i 0.6797+0.8236i] \[1.0195+1.2354i 1.1044+1.8005i] ]"

# The display rounds on the decimal digits, ties away from zero, whatever
# the compiler's runtime does with the binary value
check {} "fix2 1.005"                "1.01"
check {} "fix2 2.675"                "2.68"
check {} "fix2 0.125"                "0.13"
check {} "fix2 -0.125"               "-0.13"
check {} "fix2 9.995"                "10.00"
check {} "fix0 0.5"                  "1"
check {} "fix0 -2.5"                 "-3"
check {} "fix2 0.001005"             "1.01E-03"
check {} "fix2 999.995e9"            "1.00E+12"
check {} "fix2 0.009999999999999998" "0.01"
check {-comma} "fix2 1,005"          "1,01"
check {-c} "fix2 1.005+2.675i"      "1.01+2.68i"
check {} "fix2 \[1.005 2.675]"       "\[ \[1.01 2.68] ]"

# ...but the value is untouched: science keeps every bit
check {} "0.1 0.2 + 0.3 -"           "55.511151E-18"
check {} "0.29 100 * int"            "28"
check {} "fix2 1.005 100 * fix6"     "100.500000"
check {} "fix2 19.99 17.5 % 3 * fix6" "10.494750"

# rnd: x becomes what the decimal places show
check {} "fix2 19.99 17.5 % rnd 3 * fix6" "10.500000"
check {} "fix2 1.005 rnd fix6"       "1.010000"
check {} "fix0 2.5 rnd fix6"         "3.000000"
check {} "fix2 0.004 rnd fix6"       "0.000000"
check {} "fix2 -2.675 rnd fix6"      "-2.680000"
check {} "fix2 \[\[1.005 2.675]\[0.125 -0.125]] rnd fix4" "\[ \[1.0100 2.6800] \[0.1300 -0.1300] ]"
check {-c} "fix2 1.005+2.675i rnd fix4" "1.0100+2.6800i"
check {} "fix2 1.2345678 rnd undo fix6" "1.234568"
check {} "rnd"                       "rnd ??? needs 1 operand\n0"

# Finance mode: + - * / keep 15 decimal digits, so decimal sums are exact
check {} "fin 0.1 0.2 + 0.3 -"       "0.000000"
check {-fin} "0.1 0.2 + 0.3 -"       "0.000000"
check {} "fin 0.29 100 * int"        "29.000000"
check {} "fin 1.1 1.1 * 1.21 -"      "0.000000"
check {} "fin 0.3 0.1 / 3 -"         "0.000000"
check {} "fin 0.3 0.1 mod"             "0.000000"
check {} "fin 1 0.1 mod"               "0.000000"
check {} "fin 0.35 0.1 mod 0.05 -"      "0.000000"
check {} "fin 7 3 mod"                 "1.000000"
check {} "fin -7 3 mod"                "2.000000"
check {} "fin 7 -3 mod"                "-2.000000"
check {} "fin -0.3 0.1 mod"            "0.000000"
check {} "0.3 0.1 mod"                 "0.100000"
check {} "fin nofin 0.1 0.2 + 0.3 -" "55.511151E-18"
check {} "fin \[\[0.1 0.2]] \[\[0.2 0.1]] + \[\[0.3 0.3]] -" "\[ \[0.000000 0.000000] ]"
check {-c} "fin 0.1+0.2i 0.2+0.1i + 0.3+0.3i -" "0.000000"
check {} "fin 0 st0 0.1 m0+ 0.2 m0+ rc0 0.3 -" "0.000000"
# a rate is not an amount: * and / are not rounded to the places
check {} "fin fix2 4.5 12 / fix6"    "0.375000"
check {} "fin fix2 100 3 / fix6"     "33.333333"
check {} "fin fix2 100 3 / rnd fix6" "33.330000"
# a percentage is: % gives whole display units
check {} "fin fix2 19.99 17.5 % fix6"     "3.500000"
check {} "fin fix2 19.99 17.5 % 3 * fix6" "10.500000"
check {} "fix2 19.99 17.5 % fix6"         "3.498250"
# and so is what S adds to the total
check {} "fin fix2 1.005 S 2.675 S fix6 sumx" "3.690000"
check {} "fix2 1.005 S 2.675 S fix6 sumx"     "3.680000"
check {} "fin 0.1 S 0.2 S sumx 0.3 -"         "0.000000"
check {} "fin fix2 { 1,2 } 2.675 1.005 S fix6 sumy" "4.680000"
check {} "fin fix2 { 1,2 } 2.675 1.005 S fix6 sumx" "2.010000"
# errors leave x alone, and the status says the mode is on
check {} "fin 1 0 /"                 "/ ??? division by zero\n0.000000"
check {} "fin +"                     "+ ??? needs 2 operands\n0.000000"
check_lines {} {fin ?} "0
0.000000
Status: degrees ; dp = 6 ; mode = real ; decimal = point ; finance ; units = m kg L ; stack size = 0

0.000000"
check_lines {-fin} {fix2 {3.49825 S} {3.49825 S} {3.49825 S}} "0.000000
0.00
n = 1  sumx = 3.50
0.00
n = 2  sumx = 7.00
0.00
n = 3  sumx = 10.50
0.00"

# abs, floor, ceil, mod
check "" "-5 abs"        "5"
check "" "5 abs"         "5"
check "" "0 abs"         "0"
check "-c" "(3,4) abs"   "5"
check "-c" "(3,4) to_pol abs" "5"
check "" "-1 sqrt abs"   "1"
check "" "\[\[-1 2.5\]\[-3.5 4\]\] abs" "\[ \[1 2.500000\] \[3.500000 4\] \]"
check "-c" "\[\[(3,4) -1\]\] abs" "\[ \[5 1\] \]"
check "" "-5 abs undo"   "-5"
check "" "2.5 floor"     "2"
check "" "-2.5 floor"    "-3"
check "" "-2 floor"      "-2"
check "" "2.5 ceil"      "3"
check "" "-2.5 ceil"     "-2"
check "" "3 ceil"        "3"
check "" "1e300 floor"   "1.000000E+300"
check "" "-1e300 ceil"   "-1.000000E+300"
check "" "\[\[-1.5 2.5\]\[0.5 -0.5\]\] floor" "\[ \[-2 2\] \[0 -1\] \]"
check "" "\[\[-1.5 2.5\]\[0.5 1.5\]\] ceil" "\[ \[-1 3\] \[1 2\] \]"
check "-c" "(3,0) floor" "3"
check "" "abs"           "abs ??? needs 1 operand\n0"
check "" "3 2 mod"       "1"
check "" "7 3 mod"       "1"
check "" "-7 3 mod"      "2"
check "" "7 -3 mod"      "-2"
check "" "-7 -3 mod"     "-1"
check "" "7.5 2 mod"     "1.500000"
check "" "-30 360 mod"   "330"
check "" "6 3 mod"       "0"
check "" "1 2 7 3 mod +" "3"
check "" "7 0 mod"       "mod ??? division by zero\n0"
check "" "7 mod"         "mod ??? needs 2 operands\n7"
check "-c" "(3,4) 2 mod" "mod ??? needs two real values\n2"
check "" "\[\[1 2\]\] 2 mod" "mod ??? not for a matrix\n2"

# The rounding commands take both parts of a complex value and every
# element of a matrix; split needs a real value
check "-c" "3.7-4.2i int"   "3-4i"
check "-c" "3.7-4.2i rem"   "0.700000-0.200000i"
check "-c" "2.5+3.5i nint"   "2+4i"
check "-c" "3.7-4.2i floor" "3-5i"
check "-c" "3.7-4.2i ceil"  "4-4i"
check "-c" "(3.5,0) int"      "3"
check "-c" "(3,4) to_pol int" "5∠53.130102"
check "-c" "3.6+4.7i to_pol floor to_cart" "3+4i"
check ""   "-1 sqrt int complex"    "i"
check ""   "-2.25 sqrt rem complex" "0.500000i"
check ""   "1e300 nint"       "1.000000E+300"
check ""   "-7.25 rem"        "-0.250000"
check ""   "\[\[1.5 -2.5\]\[3.7 -0.2\]\] int"  "\[ \[1 -2\] \[3 0\] \]"
check ""   "\[\[1.5 -2.5\]\[3.5 -0.2\]\] nint" "\[ \[2 -2\] \[4 0\] \]"
check ""   "\[\[1.25 -2.5\]\] rem"             "\[ \[0.250000 -0.500000\] \]"
check "-c" "\[\[1.5+2.5i 3.7\]\] floor"       "\[ \[1+2i 3\] \]"
check ""   "-7.5 split +"     "-7.500000"
check "-c" "(7.5,0) split"    "7"
check "-c" "(7.5,1) split"    "split ??? needs a real value\n7.500000+i"
check ""   "-1 sqrt split"    "split ??? needs a real value\ni"

# re, im, arg: the parts of a number, in either mode
check ""   {fix2 -5 re}                  "-5.00"
check ""   {fix2 -5 im}                  "0.00"
check ""   {fix2 -5 arg}                 "180.00"
check ""   {fix2 5 arg}                  "0.00"
check ""   {fix2 0 arg}                  "0.00"
check ""   {fix2 -1 sqrt im}             "1.00"
check ""   {fix2 -1 sqrt arg}            "90.00"
check ""   {fix4 radians -1 arg}         "3.1416"
check "-c" {fix2 (3,4) re}               "3.00"
check "-c" {fix2 (3,4) im}               "4.00"
check "-c" {fix2 (3,-4) arg}             "-53.13"
check "-c" {fix2 (5,90)p re}             "0.00"
check "-c" {fix2 (5,90)p im}             "5.00"
check "-c" {fix2 (2,270)p arg}           "-90.00"
check "-c" {fix0 [[(1,2) 3]] re}         "\[ \[1 3\] \]"
check "-c" {fix0 [[(1,2) 3]] im}         "\[ \[2 0\] \]"
check ""   {fix0 [[1 -2]] arg}           "\[ \[0 180\] \]"
check ""   {re}                          "re ??? needs 1 operand\n0"

# No Infinity and no NaN: the command is refused, the stack as it was
check ""   {fix0 1e308 10 *}             "* ??? out of range\n10"
check ""   {fix0 7 1e308 10 * drop drop} "* ??? out of range\n7"
check ""   {fix0 710 exp}                "exp ??? out of range\n710"
check ""   {fix0 171 !}                  "! ??? out of range\n171"
check ""   {fix0 170 ! 1e306 /}          "7"
check ""   {fix0 1e200 sq}               "sq ??? out of range\n100E+198"
check ""   {fix0 0 log}                  "log ??? out of range\n0"
check ""   {fix0 1 0 /}                  "/ ??? division by zero\n0"
check "-c" {fix0 (1e308,1) 10 *}         "* ??? out of range\n10"
check ""   {fix0 [[1e308 1]] 10 *}       "* ??? out of range\n10"
check ""   {fix0 1e308 10 * undo}        "* ??? out of range\n100E+306"

# Display: a complex number as a+bi and r∠θ, in either mode
check ""   {3+4i 2 *}        "6+8i"
check "-c" {3+4i 2 *}        "6+8i"
check ""   {1.5-2.5i}        "1.500000-2.500000i"
check ""   {-4 sqrt}         "2i"
check ""   {-1 sqrt}         "i"
check ""   {-i}              "-i"
check ""   {1+i}             "1+i"
check ""   {1-i}             "1-i"
check ""   {0.5i}            "0.500000i"
check ""   {1+i 1-i *}       "2"
check "-c" {1+2i 2i -}       "1"
check "-c" {2<30}            "2∠30"
check "-c" {2<0}             "2∠0"
check "-c" {1.5<-30}         "1.500000∠-30"
check "-c" {3+4i to_pol}     "5∠53.130102"
check ""   {1e10+2e10i}      "10.000000E+09+20.000000E+09i"
check ""   {1+1e-9i}         "1+1.000000E-09i"
check "-comma" {1,5+2,5i}    "1,500000+2,500000i"
check {-comma -c} {1,5<30}   "1,500000∠30"
# what is shown reads back as the same value
foreach v {6+8i 2i -i 1-i 1.500000-2.500000i 10.000000E+09+20.000000E+09i 1+1.000000E-09i} {
    check "" $v $v
}
check "-c" {2∠30}            "2∠30"
# a part too small to matter beside the other, or beside 1, is left out;
# verbose and ss leave out only a part that is exactly zero
check ""   {2+1e-15i}        "2"
check ""   {1e-15+2i}        "2i"
check ""   {1e20+3i}         "100.000000E+18"
check ""   {1e-20i}          "0"
check ""   {i pi * exp 1 +}  "0"
check "-v" {fix2 i pi * exp 1 +}  "x: 122.46E-18i"
check "-v" {2+1e-15i}        "x: 2+1.000000E-15i"
check "-v" {1e20+3i}         "x: 100.000000E+18+3i"
check "-v" {1e-20i}          "x: 10.000000E-21i"
check "-v" {2 3+0i i}        "z: 2\ny: 3\nx: i"
check ""   {2+1e-15i ss}     "x: 2+1.000000E-15i\n2"
# matrix elements each on their own
check "-c" {[[1 0.5][2i 1.5-i]]}  {[ [1 0.500000] [2i 1.500000-i] ]}
check "-c" {fix2 [[1 0.5][2i 1.5-i]]}  {[ [1.00 0.50] [2.00i 1.50-i] ]}

# Whole numbers without decimal places: on at the start, off after any fix
# and in finance mode; ints and noints set it and leave the places alone
check ""   {2 3 +}           "5"
check ""   {2 3 /}           "0.666667"
check ""   {0.1 0.2 + 10 *}  "3"
check ""   {3 1e-15 +}       "3"
check ""   {2.0000001}       "2.000000"
check ""   {-9999999}        "-9999999"
check ""   {1e7 1 -}         "9999999"
check ""   {1e7}             "10.000000E+06"
check ""   {0.1 0.2 + 0.3 -} "55.511151E-18"
check ""   {fix2 2 3 +}      "5.00"
check ""   {fix6 2 3 +}      "5.000000"
check ""   {fix2 ints 2 3 +} "5"
check ""   {fix2 ints 2 3 /} "0.67"
check ""   {fix3 ints 1.5+2i} "1.500+2i"
check ""   {noints 2 3 +}    "5.000000"
check ""   {noints fix2 ints noints 2 3 +} "5.00"
check ""   {noints 1+2i}     "1.000000+2.000000i"
check ""   {noints 2i}       "2.000000i"
check ""   {fin 5}           "5.000000"
check "-fin" {5}             "5.000000"
check ""   {fin ints 5}      "5"
check ""   {fin nofin 5}     "5.000000"
check ""   {72 in}           "1.828800"
check ""   {? drop} "Status: degrees ; dp = 6 ; ints ; mode = real ; decimal = point ; units = m kg L ; stack size = 0\n\ndrop ??? needs 1 operand\n0"
check ""   {fix2 ?} "Status: degrees ; dp = 2 ; mode = real ; decimal = point ; units = m kg L ; stack size = 0\n\n0.00"


# --- complex rework slice 3: cres / rres ---------------------------------
# cres (the default): real values may give a complex result
check ""   {-4 sqrt}                 "2i"
check ""   {rres cres -4 sqrt}       "2i"
check ""   {-1 ln}                   "3.141593i"
# rres: refused, the stack unchanged
check ""   {rres -4 sqrt}            "sqrt ??? complex result\n-4"
check ""   {rres -1 ln}              "ln ??? complex result\n-1"
check ""   {rres 2 asin}             "asin ??? complex result\n2"
check ""   {rres 0.5 acosh}          "acosh ??? complex result\n0.500000"
check ""   {rres -1 0.5 ^x}          "^x ??? complex result\n0.500000"
check "-v" {rres 1 2 3 4 5 -1 0.5 ^x} "^x ??? complex result\nt: 3\ns: 4\nz: 5\ny: -1\nx: 0.500000"
check "-v" {rres 7 -4 sqrt}          "sqrt ??? complex result\ny: 7\nx: -4"
# real results are untouched
check ""   {rres 4 sqrt}             "2"
check ""   {rres -8 cbrt}            "-2"
check ""   {rres -2 3 ^x}            "-8"
check ""   {rres -1 2 ^x}            "1"
check ""   {rres 0.5 asin}           "30"
# a complex operand may give a complex result, and may be typed
check ""   {rres i 2 *}              "2i"
check ""   {rres 3+4i sqrt}          "2+i"
check ""   {rres 1+i 1-i *}          "2"
check ""   {rres 2i sq}              "-4"
# no effect in complex mode
check "-c" {rres -4 sqrt}            "2i"
# status line
check ""   {rres ? drop} "Status: degrees ; dp = 6 ; ints ; mode = real ; rres ; decimal = point ; units = m kg L ; stack size = 0\n\ndrop ??? needs 1 operand\n0"
# matrices in real mode: complex elements may be typed
check ""   {[[i 1][1 i]]}            {[ [i 1] [1 i] ]}
check ""   {[[1 (1,2)]]}             {[ [1 1+2i] ]}
check ""   {rres [1+i 2]}            {[ [1+i 2] ]}
# complex eigenvalues: a harmonic system
check ""   {[[0 1][-1 0]] ev}        {[ [i] [-i] ]}
check ""   {[[0 1][-4 0]] ev}        {[ [2i] [-2i] ]}
check ""   {[[1 2][-2 1]] eig}       {[ [1+2i 0] [0 1-2i] ]}
check ""   {rres [[0 1][-1 0]] ev}   "ev ??? complex result\n\[ \[0 1] \[-1 0] ]"
check ""   {rres [[2 1][1 2]] ev}    {[ [3] [1] ]}
check ""   {rres [[i 1][1 i]] ev}    {[ [1+i] [-1+i] ]}
# matrix functions
check ""   {[[-4 0][0 9]] sqrt}      {[ [2i 0] [0 3] ]}
check ""   {rres [[-4 0][0 9]] sqrt} "sqrt ??? complex result\n\[ \[-4 0] \[0 9] ]"
check ""   {rres [[4 0][0 9]] sqrt}  {[ [2 0] [0 3] ]}
check ""   {fix4 [[1 2][3 4]] sqrt}  {[ [0.5537+0.4644i 0.8070-0.2124i] [1.2104-0.3186i 1.7641+0.1458i] ]}
check ""   {fix1 [[1 2][3 4]] 0.5 ^x} {[ [0.6+0.5i 0.8-0.2i] [1.2-0.3i 1.8+0.1i] ]}
check ""   {fix2 -2 [[1 2][3 4]] ^x} {[ [-3.63-9.65i -5.74-13.03i] [-8.61-19.54i -12.24-29.19i] ]}
# a complex power of a matrix of real numbers keeps its imaginary part
check "-c" {fix4 [[0 1][-1 0]] i ^x} {[ [2.5092 2.3013i] [-2.3013i 2.5092] ]}


# --- the complex commands in real mode -------------------------------------
check ""   {3+4i _}                  "3-4i"
check ""   {3 _}                     "3"
check ""   {3+4i H}                  "3-4i"
check ""   {3+4i ri}                 "4+3i"
check ""   {3 ri}                    "3i"
check ""   {3+4i to_pol}             "5∠53.130102"
check ""   {3+4i to_pol to_cart}     "3+4i"
check ""   {1 to_pol}                "1∠0"
check ""   {to_pol}                  "to_pol ??? needs 1 operand\n0"
# a polar value is worked on in real mode as in complex mode
check ""   {3+4i to_pol 2 *}         "10∠53.130102"
check ""   {3+4i to_pol sq}          "25∠106.260205"
check ""   {3+4i to_pol sqrt}        "2.236068∠26.565051"
check ""   {3+4i to_pol 1 +}         "5.656854∠45"
check ""   {3+4i to_pol _}           "5∠-53.130102"
check ""   {3+4i to_pol radians}     "5∠0.927295"
check ""   {complex 2<30 real sqrt}  "1.414214∠15"
check ""   {complex 2<30 real 2<30 *} "4∠60"
# typed in real mode it is still converted at once
check ""   {2<30 sqrt}               "1.366025+0.366025i"
# rres looks at the value, not its form
check ""   {rres 4 to_pol sqrt}      "2∠0"
check ""   {rres -4 to_pol sqrt}     "sqrt ??? complex result\n4∠180"
check ""   {rres 3+4i to_pol sqrt}   "2.236068∠26.565051"
# the hypotenuse is still the real-mode meaning of ||
check ""   {3 4 ||}                  "5"
check "-c" {3+4i ||}                 "5"


# --- from the review of the manual, 2026-12-10 ------------------------------
# a zero part is +0: negating or conjugating a real number does not move it
# across a branch cut
check ""   {4 -- sqrt}               "2i"
check "-c" {4 -- sqrt}               "2i"
check ""   {-4 _ sqrt}               "2i"
check ""   {1 -- ln}                 "3.141593i"
check ""   {0 4 - sqrt}              "2i"
check ""   {0 --}                    "0"
check "-v" {4 -- 0 *}                "x: 0"
# gamma of a complex number
check ""   {1+i gamma}               "0.498016-0.154950i"
check ""   {2+i gamma}               "0.652965+0.343066i"
check ""   {-1.5+2i gamma}           "-0.001884+0.020933i"
check ""   {5 gamma}                 "24"
check ""   {-1 gamma}                "gamma ??? out of range\n-1"
check "-c" {fix4 i gamma}            "-0.1549-0.4980i"
# atan2 and W are of real numbers; the hypotenuse takes the moduli
check ""   {1+i 1 atan2}             "atan2 ??? needs real numbers\n1"
check ""   {1 1+i atan2}             "atan2 ??? needs real numbers\n1+i"
check ""   {1 1 atan2}               "45"
check ""   {3+4i 1+i ||}             "5.196152"
check ""   {1+i W}                   "W ??? needs a real number\n1+i"
check ""   {-1 W}                    "W ??? out of range, needs -1/e or more\n-1"
check ""   {1 W}                     "0.567143"
check "-c" {1 W}                     "0.567143"
check "-c" {i W}                     "W ??? needs a real number\ni"
# a matrix has at most 32 rows and 32 columns
check ""   {32 idn tr}               "32"
check ""   {33 idn}                  "idn ??? needs a whole size from 1 to 32\n33"
check ""   {33 2 zero}               "zero ??? needs a whole size from 1 to 32\n2"
check ""   "\[ 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 ] 7"               "33 ??? more than 32 columns\n7"
check ""   "\[ \[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2]\[1 2] ] 7"               "\[ ??? more than 32 rows\n7"
check ""   "\[ 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 ] \[1 2] 7"       "33 ??? more than 32 columns\n7"

# the window (-w) stays verbose: terse has no effect there
check "-v -w" {1 2 + terse 3 +}    "x: 6"
check "-v -w" {1 mT 2}             "y: 1\nx: 2"
check "-v"    {1 terse 2}          "2"

# --- review of 2026-12-12 ---------------------------------------------------
# log and alog are exact at the powers of ten
check ""   {1000 log int}            "3"
check ""   {1e15 log int}            "15"
check ""   {1e22 log}                "22"
check ""   {1e-3 log}                "-3"
check ""   {3 alog 1000 -}           "0"
check ""   {-3 alog}                 "0.001000"
check "-c" {1000 log int}            "3"
# the largest double is a number like any other
check ""   {1.7976931348623157e308}  "179.769313E+306"
# a small value is not zero: parts are negligible beside the modulus, not beside 1
check ""   {1e-45 3 ^/x}             "1.000000E-15"
check ""   {1e-30 2 ^/x}             "1.000000E-15"
check ""   {1e-20 to_pol to_cart}    "10.000000E-21"
check "-c" {(1e-15,90)p 2 *}         "2.000000E-15∠90"
check "-c" {(1e-15,90)p abs}         "1.000000E-15"
check "-c" {(1e-15,90)p sqrt}        "31.622777E-09∠45"
check "-c" {(1,90)p to_cart}         "i"
check "-c" {(1e10,90)p to_cart}      "10.000000E+09i"
# ncr and npr: more taken than there are is 0, and a count beyond the
# integers is out of range at once, not a wrong 1
check ""   {200 300 npr}             "0"
check ""   {200 300 ncr}             "0"
check ""   {1e12 3e9 npr}            "npr ??? out of range\n3.000000E+09"
check ""   {1e12 3e9 ncr}            "ncr ??? out of range\n3.000000E+09"
check ""   {1e9 4e8 ncr}             "ncr ??? out of range\n400.000000E+06"
check ""   {52 5 ncr}                "2598960"
check ""   {5 2 npr}                 "20"
check ""   {5 0 npr}                 "1"
check ""   {5 5 npr}                 "120"
check ""   {4 2.5 ncr}               "5.432489"
# a whole root of any size: its roots are worked out as they are asked for
check ""   {2 1e9 ^/x}               "1.000000"
check ""   {2 3e9 ^/x}               "1.000000"
check "-c" {1 3 ^/x >}               "-0.500000+0.866025i"
check "-c" {1 3 ^/x <}               "-0.500000-0.866025i"
check "-c" {1 3 ^/x > > >}           "1"
check ""   {-8 3 ^/x}                "-2"
check ""   {-1 3 ^/x <}              "0.500000+0.866025i"
check ""   {-1 3 ^/x < >}            "-1"
# undo after a change of angle unit: the last calculation, in the new unit
check "-c" {(1,90)p 2 * rad undo}    "2"
check "-c" {(1,90)p 2 * rad undo xy} "1∠1.570796"
check "-c" {(1,90)p rad deg}         "1∠90"
# a memory never holds an Infinity or a NaN
check ""   {5 st1 0 m1/ rc1}         "m1/ ??? division by zero\n5"
check ""   {1e308 st1 10 m1* rc1}    "m1* ??? out of range\n100.000000E+306"
check ""   {5 st1 2 m1+ 3 m1* 5 m1- 4 m1/ rc1}  "4"
check "-c" {(1,90)p st1 (1,0) m1+ rc1}    "1.414214∠45"
check "-c" {(2,90)p st1 (2,0)p m1* rc1}   "4∠90"
check "-c" {(2,90)p st1 (2,0)p m1/ rc1}   "1∠90"
check "-c" {(1,90)p st1 (1,0)p m1- rc1}   "1.414214∠135"
# mod in finance mode with a quotient beyond the default integer
check "-fin" {30000000000 7 mod}     "5.000000"
check "-fin" {3000000000 1 mod}      "0.000000"
check "-fin" {0.3 0.1 mod}           "0.000000"
check "-fin" {-7 3 mod}              "2.000000"
# points all at one x have no fitted line, and a constant has no spread
check ""   {{ 0.1,1 0.1,2 0.1,3 } a}     "a ???\n0"
check ""   {{ 0.1,1 0.1,2 0.1,3 } sx}    "0"
check ""   {{ 0.1,1 0.1,2 0.1,3 } ux 0.1 -}  "0"
check ""   {{ 0.1 0.1 0.1 } sx}          "0"
# the modulus of a large value
check "-c" {1e200 len}               "100.000000E+198"
check "-c" {1e200 to_pol}            "100.000000E+198∠0"
# a name in a list is never a label; = and q end an open list
check ""   {prgm lbl .f 2 * rtn prgm { 1 .f 3 } n}   ".f ???\n2"
check ""   "{ 1 2"                   "= ??? list not closed\n0"
# a list that outgrows its first allocation
check ""   {{ 1 2 3 4 5 6 7 8 9 10 11 12 } sumx}   "78"
# a tab separates as a space does
check ""   "1\t2 +"                  "3"
# an argument and a typed line of any length (a 16 by 16 matrix is 1800 characters)
set big "\[ [join [lrepeat 16 "\[[join [lrepeat 16 1.2345] { }]\]"] { }] \] tr"
check ""   $big                      "19.752000"
check_lines {} [list $big]           "0\n19.752000"
# input that cannot be read ends the session (it used to loop for ever).
# Only where hp is run directly: the directory is the host's.
if {[llength $hp_cmd] == 1} {
    set status [catch {exec -ignorestderr -- {*}$hp_cmd -np < /} out]
    if {[llength [split $out \n]] < 6} {
        pass "a read error ends the session"
    } else {
        fail "a read error => '[string range $out 0 200]'"
    }
}
# Lambert W over its whole range (it used to give up above about 1e20, and
# to call anything within 1e-9 of 0, or 1e-8 of -1/e, the limit itself)
check ""   {1e30 W}                  "64.904634"
check ""   {1e100 W}                 "224.843106"
check ""   {1e300 W}                 "684.247209"
check ""   {1.7976931348623157e308 W}  "703.227033"
check ""   {1e-10 W}                 "100.000000E-12"
check ""   {1e-300 W}                "1.000000E-300"
check ""   {0 W}                     "0"
check ""   {-1e-9 W}                 "-23.897020"
check ""   {-1e-9 W xy}              "-1.000000E-09"
check ""   {-1e-300 W}               "-697.322776"
check ""   {-0.36787944 W}           "-1.000080"
check ""   {-0.36787944 W xy}        "-0.999920"
check ""   {-1 exp -- W}             "-1"
check ""   {-0.2 W 1 + exp}          "0.213816"
check ""   {5 W ^ exp *}             "5"
check ""   {-0.3 W ^ exp *}          "-0.300000"
check ""   {-0.3 W xy ^ exp *}       "-0.300000"
check ""   {2 3 -0.2 W + +}          "0.198188"
# In degrees the circular functions are exact at the quarter turns
check ""   {90 cos}                  "0"
check ""   {180 sin}                 "0"
check ""   {270 cos}                 "0"
check ""   {360 sin}                 "0"
check ""   {-90 sin}                 "-1"
check ""   {-180 cos}                "-1"
check ""   {450 sin}                 "1"
check ""   {180 tan}                 "0"
check ""   {90 cot}                  "0"
check ""   {180 sec}                 "-1"
check ""   {270 csc}                 "-1"
check ""   {1e15 90 * cos}           "1"
check ""   {1e15 sin}                "-0.984808"
# where there is no finite value the result is still a (large) number, so
# that the tangent of a sum goes through it
check ""   {90 tan 1e16 / int}       "1"
check ""   {90 tan 1 tan + 1 90 tan 1 tan * - /}   "-57.289962"
check ""   {0 cot}                   "cot ??? out of range\n0"
# radians are as they were, and so is complex mode
check ""   {radians pi 2 / cos 1e17 * int}  "6"
check "-c" {(90,0) cos}              "-0.448074"
# a complex exponent
check "-c" {i i ^x}                  "0.207880"
check "-c" {2 i ^x}                  "0.769239+0.638961i"
check ""   {2 i ^x}                  "0.769239+0.638961i"
check "-c" {e i pi * ^x}             "-1"
check "-c" {1+i 2+3i ^x}             "-0.163451+0.096005i"
check "-c" {(1,90)p (0,1) ^x}        "0.207880∠0"
check "-c" {0 1+i ^x}                "0"
check "-c" {0 i ^x}                  "^x ??? out of range\ni"
check "-c" {2 3 ^x}                  "8"
check "-c" {i 2 ^x}                  "-1"
# a list longer than ten values, and of points
check ""   {{ 1 2 3 4 5 6 7 8 9 10 11 12 13 } ux}      "7"
check ""   {{ 1 2 3 4 5 6 7 8 9 10 11 12 13 } n}       "13"
check ""   {{ 1,2 2,4 3,6 4,8 5,10 6,12 7,14 8,16 9,18 10,20 11,22 12,24 } a}   "2"
check ""   {{ 1,2 2,4 3,6 4,8 5,10 6,12 7,14 8,16 9,18 10,20 11,22 12,24 } maxy}   "24"
# a total kept a value at a time: the results are worked out when asked for
check ""   {1 S 2 S 3 S 4 S ux}              "2.500000"
check ""   {1 S 2 S 3 S 4 S sumx2}           "30"
check ""   {1 S n 2 S n +}                   "3"
check ""   {1 S 2 S undo sumx}               "1"
check ""   {5 S 7 S cls 3 S ux}              "3"
check ""   {{ 1,2 3,4 } 5 6 S 3 fit}         "3.473684"
check ""   {{ 1,2 3,4 } 5 6 S corr}          "0.953821"
check ""   {{ 5 6 } 1 S 2 S { 3 } ux}        "3"
check ""   {1 S 2 S 3 S stat}  " n = 3                   x\n mean         ux         2\n s.d.         sx         1\n pop s.d.     px  0.816497\n sum        sumx         6\n sum sq    sumx2        14\n min        minx         1\n lower q     lqx  1.500000\n median       mx         2\n upper q     uqx  2.500000\n max        maxx         3\n0"
# every result has a value by name after a list of points
foreach name {n ux px sx sumx sumx2 minx lqx mx uqx maxx uy py sy sumy sumy2
              miny lqy my uqy maxy sumxy cov a b corr r2} {
    check "" "{ 1,2 2,3 4,9 } $name 0 *" "0"
}
check ""   {{ 1 2 } uy}                      "uy ???\n0"
# the roots, round both ways
check ""   {8 3 ^/x < <}                     "-1+1.732051i"
check ""   {16 4 ^/x < < < <}                "2"
check ""   {16 4 ^/x > <}                    "2"
check ""   {2 < >}                           "2"

# --- the crash hunt of 2026-12-12 ----------------------------------------------
# a function that solves or integrates itself
check ""   {prgm lbl .f solve .f rtn prgm 1 2 solve .f}   "solve .f ??? nested too deep\n2"
check ""   {prgm lbl .f 0 1 integ .f rtn prgm 1 2 integ .f}   "integ .f ??? nested too deep\n2"
check ""   {prgm lbl .h sq 2 - rtn lbl .k 0 1 integ .h rtn prgm 0 1 integ .k}   "-1.666667"
# a number too long to be one (768 digits stopped flang and aof)
check ""   "[string repeat 7 800] 2 3 +"     "[string repeat 7 800] ???\n5"
check ""   "[string repeat 7 800]mm 2 3 +"   "[string repeat 7 800]mm ???\n5"
check ""   "[string repeat 7 300] 1e290 / int 1e9 /"   "7.777778"
# a result asked for after the old form of a matrix
check ""   {5 S { {1 2} {3 4} } mx}          "{ ??? a matrix is entered as \[ \[1 2\] \[3 4\] \]\nmx ???\n0"
check ""   {1 S 2 S { {1 2} {3 4} } sumx}    "{ ??? a matrix is entered as \[ \[1 2\] \[3 4\] \]\nsumx ???\n0"
check ""   {{ 1 2 } { {1 2} {3 4} } n}       "{ ??? a matrix is entered as \[ \[1 2\] \[3 4\] \]\nn ???\n0"
# the exponential of a matrix whose norm overflows: at once, not after 2**31 squarings
check ""   {[[1e308 1e308][0 1e308]] exp 0 *}   "exp ??? overflow\n\[ \[0 0\] \[0 0\] \]"
# an integral that overflows is not a result
check ""   {prgm lbl .f 1e307 rtn prgm 2 10 integ .f}        "integ .f ??? did not converge\n10"
check ""   {prgm lbl .f 1e307 rtn prgm 2 10 integ .f drop 1 +}   "integ .f ??? did not converge\n3"
# mod of a large y (ifx's modulo lost it)
check ""   {1e16 3 mod}                      "1"
check ""   {1e17 360 mod}                    "280"
check ""   {1 0.1 mod}                       "0.100000"
check ""   {-7 3 mod}                        "2"
check ""   {7 -3 mod}                        "-2"
check ""   {-7 -3 mod}                       "-1"
check ""   {6 3 mod}                         "0"
check ""   {-6 3 mod}                        "0"
# reciprocal functions where the function itself is 0 or overflows
check ""   {0 acot}                          "90"
check ""   {radians 0 acot 2 *}              "3.141593"
check ""   {1000 sech}                       "0"
check ""   {800 csch}                        "0"
check ""   {-800 csch}                       "0"
check "-c" {1000i sec}                       "0"
check "-c" {1000i csc}                       "0"
check ""   {0 csch}                          "csch ??? out of range\n0"
# per cent of a number near the top of the range
check ""   {1e308 10 %}                      "10.000000E+306"
check ""   {200 15 %}                        "30"
# the eigenvalues of a badly scaled matrix (were 1 and 1, 0 and 0, +-5.3e7 and 0.56, +-4e7 and -1.7)
check ""   {[[1 1e16][1e-16 1]] ev}                    "\[ \[2\] \[0\] \]"
check "-c" {[[0 1e16][-1e-16 0]] ev}                   "\[ \[i\] \[-i\] \]"
check ""   {[[1 0 0][1e16 2 0][1e16 1e16 3]] ev}       "\[ \[3\] \[2\] \[1\] \]"
check ""   {[[0 0 0][1e16 0 0][1e16 1e16 0]] ev}       "\[ \[0\] \[0\] \[0\] \]"
check ""   {[[1 1e12][1e-30 1]] ev 1 1 get 1 - 1e9 *}  "1.000000"
check ""   {[[1 1e16][1e-16 1]] eig}                   "\[ \[2 0\] \[0 0\] \]"
# the exponential of a badly scaled matrix (was right to 8 digits, wrong in every entry, 2.4 2 5.3 in the corner, 0.54 off by 4e-9)
check "" {fix4 [[1 1e16][1e-16 1]] exp 1 1 get 1 exp 1 cosh * / 1 - 1e9 * 1 +}  "1.0000"
check "" {[[1 0][1e16 2]] exp}                      "\[ \[2.718282 0\] \[46.707743E+15 7.389056\] \]"
check "" {[[0 0 0][1e16 0 0][1e16 1e16 0]] exp}     "\[ \[1 0 0\] \[10.000000E+15 1 0\] \[50.000000E+30 10.000000E+15 1\] \]"
check "" {fix4 radians [[0 1e16][-1e-16 0]] exp 1 1 get 1 cos / 1 - 1e7 * 1 +}  "1.0000"
check "-c" {fix4 [[0.3i 1e16][1e-16 0.3i]] exp 1 1 get abs 1 cosh / 1 - 1e7 * 1 +}  "1.0000"
check "-c" {[[0.3i 1e16][1e-16 0.3i]] exp 2 1 get im 1e16 *}                    "0.347296"
# what no chain of entries leads to is zero, not rounding (was -1.05e-13)
check "" {[[4 0 0][1 6 0][5 4 2]] exp 1 2 get}      "0"
check "" {[[1 1e308][0 2]] exp 0 *}                 "exp ??? overflow\n\[ \[0 0\] \[0 0\] \]"
# a program of more than 999 steps
set result [exec -ignorestderr -- {*}$hp_cmd "prgm [string repeat {1 } 1000] prgm list ="]
if {[lrange [split $result \n] end-2 end-1] eq {{999 1} {1000 1}}} {
    pass "step 1000 is numbered 1000"
} else {
    fail "step 1000 => '[string range $result end-30 end]'"
}
# a conversion out of range shows no result
check ""   {1.7e308 mi}                      "mi ??? out of range\n170.000000E+306"
# inf and nan are not data
check ""   {{ 1 nan 3 } ux}                  "nan ???\n2"
check ""   {{ 1 inf 3 } ux}                  "inf ???\n2"
check ""   {{ 1,inf 3,4 } n}                 "1,inf ???\n1"
# a list is sorted for its median and quartiles
check ""   {{ 5 3 9 1 7 2 8 } mx}            "5"
check ""   {{ 5 3 9 1 7 2 8 } lqx}           "2.500000"
check ""   {{ 5 3 9 1 7 2 8 } uqx}           "7.500000"
check ""   {{ 2 2 1 1 3 3 } mx}              "2"
check ""   {{ -1 -5 0 4 } minx}              "-5"
# sums past the top of the range are shown as overflow, and are no result
check_lines {} {{1e308 S} {1e308 S}} "0\nn = 1  sumx = 100.000000E+306\n0\nn = 2  sumx = overflow\n0"
check ""   {1e308 S 1e308 S sumx}            "sumx ??? out of range\n0"
check ""   {{ 1e308 1e308 } mx}              "100.000000E+306"
check ""   {{ 1e308 1e308 } sumx2 1}         "sumx2 ??? out of range\n1"
# a long line: 250,000 additions
# (a million characters: aof and flang stopped at 65,000, ifx at 840,000)
if {[catch {exec -ignorestderr -- {*}$hp_cmd -np << "0 [string repeat {1 + } 250000]\nq\n"} result]} {
    fail "a line of a million characters => hp failed: [lindex [split $result \n] end]"
} elseif {[lindex [split $result \n] end] eq "250000"} {
    pass "a line of a million characters"
} else {
    fail "a line of a million characters => '[string range $result end-40 end]'"
}
# the options most people try first
foreach {long short} {--help -h --version -V} {
    set a [exec -ignorestderr -- {*}$hp_cmd $long]
    set b [exec -ignorestderr -- {*}$hp_cmd $short]
    if {$a eq $b && $a ne ""} {pass "$long is $short"} else {fail "$long => '$a', $short => '$b'"}
}

# Summary
puts "\nPassed: $n_passed  Failed: $n_failed"
exit [expr {$n_failed > 0 ? 1 : 0}]
