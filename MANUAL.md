# The hp calculator manual

hp is an RPN (reverse Polish) calculator. It works on real or complex
numbers, in degrees or radians, and converts between imperial and metric
units. It runs in a terminal, as a one-line expression evaluator, or behind
a small window on the desktop and on Android.

`help` (or `hp -h`) prints a one-screen summary of every command. This manual
explains them. In the windowed version type `??` for these contents, `?` and
a command or a section name to open its section (`?sin`, `?units`), or `??`
and some words to search; see [This manual](#this-manual).

## Introduction
<!-- topics: intro introduction rpn -->

In RPN you enter the numbers first and then say what to do with them. There
are no brackets and no `=` key for working out a result: `2 3 +` adds 2 and 3,
and `2 3 + 4 *` is (2 + 3) × 4.

Numbers go onto a **stack**. A command takes what it needs from the bottom of
the stack and puts its result back there. The bottom entry is called `x`, the
one above it `y`. `+` adds `y` and `x`; `sqrt` replaces `x` by its square root.

```
hp "2 3 + 4 * =" -> 20
hp "2 sqrt =" -> 1.414214
```

The quickest way to use hp is to give it the whole calculation as an
argument; the `=` at the end prints the result and stops. Run `hp` on its
own to type one line at a time instead. See [Running hp](#running-hp).

```
$ hp
0
:: 2 3 +
5
:: 4 *
20
:: q
```

## Syntax
<!-- topics: syntax input tokens -->

A line is a list of **tokens** separated by spaces. Each token is a number, a
constant, a quantity with a unit, or a command, and they are applied from
left to right. Case matters: `W` is the Lambert W function, `w` is unknown.
The braces `{` and `}` of a statistics sample and the brackets `[` and `]`
of a matrix are tokens wherever they stand, with or without spaces round
them.

### Numbers
<!-- topics: numbers number literals -->

A number is an optional sign, digits with at most one decimal point, and an
optional exponent written with `e`, `E`, `d` or `D`:

```
hp "1.5e3 =" -> 1500
hp "1d3 =" -> 1000
hp "-.5 =" -> -0.500000
hp "+5 =" -> 5
```

The exponent needs its letter: `1+2` is not 100, it is an error. A sign goes
with a number only: `-pi` is an error, so type `pi --`. `inf`, `infinity`
and `nan` are refused, as a number too large to hold is. In decimal-comma
mode the decimal mark is `,` instead of `.`; see
[Decimal comma](#decimal-comma).

### Errors
<!-- topics: errors error unknown -->

A token hp cannot use is echoed with `???`, and the stack is left as it was.
A reason follows where there is one:

```
$ hp
0
:: 2 frog
frog ???
2
:: +
+ ??? needs 2 operands
2
:: q
```

The rest of the line is still applied after an error.

### Ending
<!-- topics: ending quit end -->
<!-- commands: = q quit -->

`=`, `q` or `quit` ends hp. In an expression given as an argument, `=` is how
the result is printed and the program stopped; without it hp goes on to read
lines from the keyboard. Typed at the prompt, or in the window, `=` is the
same as `q`: hp stops there and then, and the window closes. The result is
already on show after each line, so nothing is needed to see it. End of
input (Ctrl-D) also quits.

## The stack
<!-- topics: stack registers -->

The stack holds five values, called `x` (the bottom, where results appear),
`y`, `z`, `s` and `t`. Pushing a sixth value loses `t`. Normally hp shows only
`x`; in verbose mode (`verbose`, or `-v`) it shows every value on the stack.

```
hp -v "1 2 3 =" -> x: 3
```

```
$ hp -v
:: 1 2 3
z: 1
y: 2
x: 3
:: q
```

### Stack commands
<!-- topics: commands cmds -->
<!-- commands: xy XY ^ ↑ R r drop clx CLX cl CL cla CLA ss -->

| Command | Effect |
|---|---|
| `^` or `↑` | duplicate: push a copy of `x` |
| `xy` | swap `x` and `y` |
| `drop` | remove `x` |
| `R` | roll down: the top value moves to `x`, the rest move up |
| `r` | roll up: `x` moves to the top, the rest move down |
| `clx` | set `x` to 0 |
| `cl` | clear the stack |
| `cla` | clear the stack, the memories and the statistics |
| `undo` | put the stack back as it was before the last change (see [Undo](#undo)) |
| `ss` | show the whole stack once, whatever the mode |

```
hp "5 ^ * =" -> 25
hp "5 ↑ * =" -> 25
hp "1 2 xy =" -> 1
hp "1 2 drop =" -> 1
hp "1 2 3 R =" -> 1
hp "1 2 3 r =" -> 2
```

`CLX`, `CL`, `CLA` and `XY` are accepted as well.

### Undo
<!-- topics: undo back mistake -->
<!-- commands: undo ← -->

`undo` (or `←`) puts the stack back as it was before the last token that
changed it, so a wrong operator does not lose its operands:

```
hp "3 4 + undo - =" -> -1
hp "1 2 3 cl undo + =" -> 5
```

It also puts back the data of the [statistics](#statistics), so a value
added by mistake with `S` returns to x, and at the prompt `undo` then shows
the count and the total as they are again. Memories, modes and the program are
left as they are. `undo` goes back one step only: a second one says
`undo ??? nothing to undo`. A program run from the keyboard is one step, and
so is a whole list or matrix. `undo` is for the keyboard: it is not a step
of a program.

## Operators
<!-- topics: operators ops arithmetic -->

The operators take `y` and `x` (or just `x`) and leave one result in `x`.
Each works on complex values too, in either mode.

### Add
<!-- topics: add plus -->
<!-- commands: + -->

`+` gives y + x.

```
hp "2 3 + =" -> 5
```

### Subtract
<!-- topics: subtract minus -->
<!-- commands: - − -->

`-` gives y − x. The Unicode minus `−` is accepted too.

```
hp "2 3 - =" -> -1
```

### Multiply
<!-- topics: multiply times -->
<!-- commands: * × -->

`*` gives y × x. `×` is accepted too.

```
hp "6 3 * =" -> 18
```

### Divide
<!-- topics: divide -->
<!-- commands: / ÷ ∕ -->

`/` gives y ÷ x. `÷` and `∕` are accepted too.

```
hp "6 4 / =" -> 1.500000
```

Dividing by zero is an error, and the stack is left as it was:

```
hp "1 0 / =" -> 0
```

The line before that last one is `/ ??? division by zero`.

### Percent
<!-- topics: percent -->
<!-- commands: % -->

`%` gives x per cent of y: y × x / 100.

```
hp "200 15 % =" -> 30
```

In [finance mode](#finance) the result is rounded to the decimal places.

### Power
<!-- topics: power pow -->
<!-- commands: ^x -->

`^x` raises y to the power x.

```
hp "2 10 ^x =" -> 1024
hp "2 0.5 ^x =" -> 1.414214
```

The exponent may be complex: y to the power x is then e to the power
x·ln y, the principal value.

```
hp -c "i i ^x =" -> 0.207880
hp -c "e i pi * ^x =" -> -1
```

A whole-number exponent is worked out by multiplying, so it is
exact where the multiplication is.

### Root
<!-- topics: root -->
<!-- commands: ^/x > < -->

`^/x` takes the x-th root of y. x must be real.

```
hp "8 3 ^/x =" -> 2
```

A number has x different x-th roots in the complex plane. `^/x` gives the
principal one; `>` steps on to the next and `<` back to the previous, round
and round. This is most use in complex mode:

```
hp -c "8 3 ^/x > =" -> -1+1.732051i
```

For a negative y the principal root is complex. In real mode an odd root
of a negative number is the real one, as with `cbrt`; complex mode gives the
principal root:

```
hp "-8 3 ^/x =" -> -2
hp -c "-8 3 ^/x =" -> 1+1.732051i
```

### Reciprocal
<!-- topics: reciprocal inverse -->
<!-- commands: 1/ -->

`1/` gives 1 ÷ x.

```
hp "4 1/ =" -> 0.250000
```

The reciprocal of zero is an error (`1/ ??? division by zero`), as for `/`.

### Change sign
<!-- topics: negate chs sign -->
<!-- commands: -- -->

`--` changes the sign of x. (A single `-` subtracts.)

```
hp "3 -- =" -> -3
```

### Hypotenuse
<!-- topics: hypot hypotenuse length -->
<!-- commands: || len -->

In real mode `||` (or `len`) gives the hypotenuse √(y² + x²). In complex mode
it takes one value and gives its modulus |x|, as a real number.

The hypotenuse of two complex values is taken from their moduli. `abs` gives
the modulus of one value in either mode.

```
hp "3 4 || =" -> 5
hp -c "(3,4) || =" -> 5
```

### Absolute value
<!-- topics: abs absolute modulus magnitude -->

`abs` takes one value and gives its size without the sign. For a complex
number that is the modulus, and on a matrix it is done to every element.
(`||` is different in real mode: it takes two values.)

```
hp "-5 abs =" -> 5
hp -c "(3,4) abs =" -> 5
hp "[[-1 2.5][-3.5 4]] abs =" -> [ [1 2.500000] [3.500000 4] ]
```

### Remainder
<!-- topics: mod modulo remainder -->

`mod` gives what is left of y after whole multiples of x are taken away. The
result has the sign of x, so an angle or a time of day wraps the way you
expect. Both values must be real, and x must not be zero.
In [finance mode](#finance) a remainder that should be nothing is nothing.

```
hp "7 3 mod =" -> 1
hp "7.5 2 mod =" -> 1.500000
hp "-7 3 mod =" -> 2
hp "7 -3 mod =" -> -2
hp "-30 360 mod =" -> 330
```

## Functions
<!-- topics: functions func -->

Functions replace `x` by a function of it, except where an entry says
otherwise. All of them accept complex values, in either mode.

### Powers and roots
<!-- topics: powers roots -->

#### sq
<!-- topics: sq square -->
<!-- commands: ^2 -->

`sq` (or `^2`) squares x.

```
hp "4 sq =" -> 16
```

#### sqrt
<!-- topics: sqrt -->
<!-- commands: ^/2 √ -->

`sqrt` (or `^/2`, `√`) gives the square root. The root of a negative number
is imaginary: `-4 sqrt` is `2i`. See [Complex numbers](#complex-numbers).

```
hp "2 sqrt =" -> 1.414214
hp -c "-4 sqrt =" -> 2i
```

#### cb
<!-- topics: cb cube -->
<!-- commands: ^3 -->

`cb` (or `^3`) cubes x.

```
hp "2 cb =" -> 8
```

#### cbrt
<!-- topics: cbrt -->
<!-- commands: ^/3 -->

`cbrt` (or `^/3`) gives the cube root. A real number has a real cube root,
negative numbers included.

```
hp "27 cbrt =" -> 3
hp "-8 cbrt =" -> -2
```

### Exponentials and logarithms
<!-- topics: logs log exp -->

#### ln
<!-- topics: ln -->

`ln` is the natural logarithm, base e.

```
hp "100 ln =" -> 4.605170
```

The logarithm of a negative number is complex: `-1 ln` is `3.141593i`. See
[Complex numbers](#complex-numbers).

#### log10
<!-- topics: log log10 -->
<!-- commands: log log10 -->

`log` (or `log10`) is the logarithm to base 10.

```
hp "100 log =" -> 2
hp "1000 log10 =" -> 3
```

#### log2
<!-- topics: log2 -->

`log2` is the logarithm to base 2.

```
hp "8 log2 =" -> 3
```

#### exp
<!-- topics: exp -->
<!-- commands: exp -->

`exp` gives eˣ.

```
hp "2 exp =" -> 7.389056
```

#### alog10
<!-- topics: alog alog10 ten -->
<!-- commands: ^*10 -->

`alog` (or `alog10`, or `^*10`) gives 10ˣ.

```
hp "3 alog =" -> 1000
hp "3 alog10 =" -> 1000
```

#### alog2
<!-- topics: alog2 two -->
<!-- commands: ^*2 -->

`alog2` (or `^*2`) gives 2ˣ.

```
hp "3 alog2 =" -> 8
```

### Trigonometric
<!-- topics: trig trigonometric -->

In real mode angles are in degrees unless `radians` is set; see
[Angles](#angles). In complex mode the trigonometric functions always work in
radians.

In degrees the functions are exact at the quarter turns, where the answer
is 0, 1 or −1: the angle is first reduced to less than a turn, which loses
nothing.

```
hp "90 cos =" -> 0
hp "180 sin =" -> 0
hp "1e15 90 * cos =" -> 1
```

In radians π is not exact, and neither is the result: `radians pi 2 / cos`
gives about 6 × 10⁻¹⁷, not 0.

#### sin
<!-- topics: sin sine -->

```
hp "30 sin =" -> 0.500000
hp "radians pi 6 / sin =" -> 0.500000
```

#### cos
<!-- topics: cos cosine -->

```
hp "60 cos =" -> 0.500000
```

#### tan
<!-- topics: tan tangent -->

```
hp "45 tan =" -> 1
```

At 90° the tangent is infinite. hp gives a very large number instead
(about 1.6 × 10¹⁶), as it does for `sec`, `csc` and `cot` where they are
infinite, so that an expression which passes through such a value still
comes out, here the tangent of 90° + 1° from the tangents of each:

```
hp "90 tan 1 tan + 1 90 tan 1 tan * - / =" -> -57.289962
```

#### sec
<!-- topics: sec secant -->

The secant, 1/cos x.

```
hp "60 sec =" -> 2
```

#### csc
<!-- topics: csc cosec cosecant -->

The cosecant, 1/sin x. `cosec` is the same.

```
hp "30 csc =" -> 2
```

#### cot
<!-- topics: cot cotangent -->

The cotangent, 1/tan x.

```
hp "45 cot =" -> 1
```

#### asin
<!-- topics: asin arcsin -->

The inverse sine, giving an angle from −90° to 90°.

```
hp "0.5 asin =" -> 30
```

Outside −1…1 the result is complex (see [Real results only](#real-results-only)
to have it refused instead): `2 asin` is `90+75.456129i`, a complex angle in
degrees; see [Angles](#angles).

#### acos
<!-- topics: acos arccos -->

The inverse cosine, giving an angle from 0° to 180°.

```
hp "0.5 acos =" -> 60
```

#### atan
<!-- topics: atan arctan -->

The inverse tangent, giving an angle from −90° to 90°.

```
hp "1 atan =" -> 45
```

#### atan2
<!-- topics: atan2 -->

`atan2` takes two values and gives the angle of the point (x, y) from the
x axis, with y entered first: `y x atan2`. Unlike `atan`, it uses the signs
of both to give the full range of angles.
Both must be real numbers: a complex one is refused, `atan2 ??? needs real
numbers`.

```
hp "1 1 atan2 =" -> 45
hp "1 -1 atan2 =" -> 135
```

#### asec
<!-- topics: asec -->

The inverse secant, acos(1/x).

```
hp "2 asec =" -> 60
```

#### acsc
<!-- topics: acsc acosec -->

The inverse cosecant, asin(1/x). `acosec` is the same.

```
hp "2 acsc =" -> 30
```

#### acot
<!-- topics: acot -->

The inverse cotangent, atan(1/x); of 0 it is a right angle.

```
hp "1 acot =" -> 45
hp "0 acot =" -> 90
```

### Hyperbolic
<!-- topics: hyperbolic hyp -->

The hyperbolic functions take and give plain numbers; the angle mode does not
apply.

#### sinh
<!-- topics: sinh -->

```
hp "1 sinh =" -> 1.175201
```

#### cosh
<!-- topics: cosh -->

```
hp "1 cosh =" -> 1.543081
```

#### tanh
<!-- topics: tanh -->

```
hp "1 tanh =" -> 0.761594
```

#### sech
<!-- topics: sech -->

1/cosh x.

```
hp "1 sech =" -> 0.648054
```

#### csch
<!-- topics: csch cosech -->

1/sinh x. `cosech` is the same.

```
hp "1 csch =" -> 0.850918
```

#### coth
<!-- topics: coth -->

1/tanh x.

```
hp "1 coth =" -> 1.313035
```

#### asinh
<!-- topics: asinh -->

```
hp "1 asinh =" -> 0.881374
```

#### acosh
<!-- topics: acosh -->

Real for x ≥ 1; below that the result is complex.

```
hp "2 acosh =" -> 1.316958
```

#### atanh
<!-- topics: atanh -->

Real for −1 < x < 1; outside that the result is complex.

```
hp "0.5 atanh =" -> 0.549306
```

#### asech
<!-- topics: asech -->

acosh(1/x): real for 0 < x ≤ 1, complex otherwise.

```
hp "0.5 asech =" -> 1.316958
```

#### acsch
<!-- topics: acsch acosech -->

asinh(1/x). `acosech` is the same.

```
hp "1 acsch =" -> 0.881374
```

#### acoth
<!-- topics: acoth -->

atanh(1/x): real for |x| > 1, complex inside that.

```
hp "2 acoth =" -> 0.549306
```

### Special functions
<!-- topics: special -->

#### gamma
<!-- topics: gamma -->

The gamma function Γ(x), of a real or a complex number. For a whole number
n, Γ(n) = (n − 1)!. It has no value at 0 or at a negative whole number:
`gamma ??? out of range`.

```
hp "5 gamma =" -> 24
hp "0.5 gamma =" -> 1.772454
hp "1+i gamma =" -> 0.498016-0.154950i
```

#### Factorial
<!-- topics: factorial fact -->
<!-- commands: ! -->

`!` gives x! for x of 0 or more. A fraction is allowed: x! is Γ(x + 1).

```
hp "5 ! =" -> 120
hp "0.5 ! =" -> 0.886227
hp "0 ! =" -> 1
```

The largest factorial that fits is 170!; beyond it `!` is refused as out of
range (see [Overflow and division by zero](#overflow-and-division-by-zero)).

#### ncr
<!-- topics: ncr combinations -->

`y x ncr` is the number of ways to choose x things from y, ignoring order.
Neither may be negative. It is 0 when x > y.

```
hp "10 3 ncr =" -> 120
```

#### npr
<!-- topics: npr permutations -->

`y x npr` is the number of ordered choices of x things from y. Neither
may be negative. It is 0 when x > y.

```
hp "10 3 npr =" -> 720
```

#### Lambert W
<!-- topics: lambertw w -->
<!-- commands: W -->

`W` solves w·eʷ = x for w, x a real number. It is defined for x ≥ −1/e.

For x ≥ 0 there is one answer. For −1/e < x < 0 there are two, and both are
put on the stack: the lower one (the W₋₁ branch, below −1) in `x` and the
upper one (W₀) in `y`.

```
hp "1 W =" -> 0.567143
hp -v "-0.2 W =" -> x: -2.542641
```

```
$ hp -v
:: -0.2 W
y: -0.259171
x: -2.542641
:: q
```

Below −1/e there is no real answer, `W ??? out of range, needs -1/e or more`,
and a complex x is refused, `W ??? needs a real number`. Either way x is
left alone.

### Rounding
<!-- topics: rounding round -->

These work on one value. On a complex number they round the real and the
imaginary part alike, and on a matrix every element, so a real number and a
complex number with no imaginary part give the same answer.

```
hp -c "3.7-4.2i int =" -> 3-4i
hp "[[1.5 -2.5]] nint =" -> [ [2 -2] ]
```

#### int
<!-- topics: int integer -->

The integer part, rounding towards zero.

```
hp "7.5 int =" -> 7
hp "-7.5 int =" -> -7
```

#### rem
<!-- topics: rem fraction -->

The fractional part, x − int(x), with the sign of x.

```
hp "7.25 rem =" -> 0.250000
```

#### nint
<!-- topics: nint nearest -->

The nearest whole number. A value exactly halfway goes to the even
neighbour, so that rounding many values is not biased upwards.

```
hp "2.5 nint =" -> 2
hp "3.5 nint =" -> 4
```

#### rnd
<!-- topics: rnd round rounding -->

Rounds x to the decimal places set by `fix`, so that the value is what the
display shows. A value exactly halfway goes away from zero. On a complex
number it rounds both parts, and on a matrix every element.

```
hp "fix2 3.49825 rnd fix6 =" -> 3.500000
hp "fix2 1.005 rnd fix6 =" -> 1.010000
hp "fix0 -2.5 rnd fix6 =" -> -3.000000
hp "fix1 [1.25 2.34] rnd fix3 =" -> [ [1.300 2.300] ]
```

#### floor
<!-- topics: floor -->

The whole number at or below x.

```
hp "2.5 floor =" -> 2
hp "-2.5 floor =" -> -3
hp "[[-1.5 2.5]] floor =" -> [ [-2 2] ]
```

#### ceil
<!-- topics: ceil ceiling -->

The whole number at or above x.

```
hp "2.5 ceil =" -> 3
hp "-2.5 ceil =" -> -2
```

#### split
<!-- topics: split -->

Splits x into its integer part (in `x`) and its fractional part (in `y`). It
needs a real value.

```
$ hp -v
:: 7.5 split
y: 0.500000
x: 7
:: q
```

## Constants
<!-- topics: constants const -->
<!-- commands: pi π e g G c two_pi pi_over_2 i -->

A constant's name pushes its value.

| Name | Value |
|---|---|
| `pi` or `π` | π = 3.14159… |
| `two_pi` | 2π |
| `pi_over_2` | π/2 |
| `e` | e = 2.71828… |
| `i` | the square root of −1 (see [Entering complex numbers](#entering-complex-numbers)) |
| `g` | standard gravity, 9.80665 m/s² |
| `G` | the gravitational constant, 6.67430 × 10⁻¹¹ m³/(kg·s²) |
| `c` | the speed of light, 299 792 458 m/s |

```
hp "pi =" -> 3.141593
hp "2 π * =" -> 6.283185
hp "2 g * =" -> 19.613300
```

A constant can also stand for either part of a complex
number: `pi+i`, `(pi,1)`.

## Display
<!-- topics: display format fix -->

### Decimal places
<!-- topics: places decimals dp -->
<!-- commands: fix# -->

`fix0` … `fix9` set the number of decimal places shown; the default is 6. The
value kept is not rounded, only the display. A value exactly halfway goes
away from zero, and it is the decimal digits that are rounded, so 1.005 shows
as 1.01 although the binary number behind it is a little less. `rnd` rounds
the value itself: see [rnd](#rnd). Until a `fix` is given a whole number is shown
without decimal places: see [Whole numbers](#whole-numbers).

```
hp "fix2 2 3 / =" -> 0.67
hp "fix9 2 3 / =" -> 0.666666667
hp "fix0 2.5 =" -> 3
hp "fix2 1.005 =" -> 1.01
```

At `fix0` numbers below 10⁷ are rounded to whole numbers, so 0.3 shows as 0;
larger ones are shown in engineering notation without a decimal point.

```
hp "fix0 1e20 =" -> 100E+18
```

### Whole numbers
<!-- topics: ints noints integers whole -->

A whole number is shown without decimal places, so 2 3 + is `5` and not
`5.000000`. Other values have the decimal places:

```
hp "2 3 + =" -> 5
hp "2 3 / =" -> 0.666667
hp "0.1 0.2 + 10 * =" -> 3
```

A number counts as whole when it differs from one by no more than rounding
could account for (1 part in 10¹⁴), and it is below 10⁷, where engineering
notation takes over. Each part of a complex number and each element of a
matrix is looked at on its own: `2.500000+3i`, `[ [1 0.500000] ]`.

Asking for decimal places turns this off: after any `fix` every number
shows that many places. `ints` turns it on again and `noints` off, neither
changing the places. [Finance mode](#finance) turns it off too, since an
amount is written 5.00; `nofin` does not turn it back on, so type `ints`
after it if you want whole numbers again.

```
hp "fix2 2 3 + =" -> 5.00
hp "fix2 ints 2 3 + =" -> 5
hp "fix2 ints 2 3 / =" -> 0.67
hp "noints 2 3 + =" -> 5.000000
```

### Large and small numbers
<!-- topics: large small engineering -->

Numbers below 10⁷ in size are shown in plain decimal form, as long as the
decimal places can show a significant digit: down to 10⁻⁶ at the default
six places, 0.01 at `fix2`. Others are shown in engineering notation: an
exponent that is a multiple of 3, so that it reads as a unit prefix (E+06
mega, E-09 nano). Beyond 10⁹⁹ the exponent has three digits.

```
hp "1234567 =" -> 1234567
hp "123456789 =" -> 123.456789E+06
hp "2e-7 =" -> 200.000000E-09
hp "fix2 0.001 =" -> 1.00E-03
hp "170 ! =" -> 7.257416E+306
```

### Verbose and terse
<!-- topics: verbose terse -->
<!-- commands: mV mT -->

`terse` (or `mT`, the default) shows only `x` after each line; `verbose` (or
`mV`) shows the
whole stack. `ss` shows the whole stack once. The `-v` option starts hp in
verbose mode. Both show every part of a complex number that is not exactly
zero, where terse leaves out a part too small to matter (see
[How complex numbers are shown](#how-complex-numbers-are-shown)).

## Memories
<!-- topics: memories memory mem index indirect -->
<!-- commands: st# sw# rc# cl# m#+ m#- m#* m#/ msh -->

There are ten memories, `0` to `9`, each holding one value (real or
complex), and an eleventh, the index memory `i`. In the commands, n is the
memory's digit, or `i`, or `(i)` (see [The index memory](#the-index-memory)).

| Command | Effect |
|---|---|
| `st`n | store x in memory n |
| `rc`n | recall: push memory n |
| `sw`n | swap x with memory n |
| `cl`n | clear memory n |
| `m`n`+` | add x to memory n |
| `m`n`-` | subtract x from memory n |
| `m`n`*` | multiply memory n by x |
| `m`n`/` | divide memory n by x |
| `msh` | show all the memories |

```
hp "12 st0 rc0 rc0 + =" -> 24
hp "10 st2 4 m2+ rc2 =" -> 14
```

`cla` clears the memories along with the stack.

### The index memory
<!-- topics: index indirect sti rci i -->
<!-- commands: swi cli mi+ mi- mi* mi/ st(i) rc(i) sw(i) cl(i) m(i)+ m(i)- m(i)* m(i)/ -->

The index memory `i` is used like any other, with `i` in place of the
digit: `sti`, `rci`, `swi`, `cli`, `mi+`, `mi-`, `mi*`, `mi/`.

```
hp "3 sti 2 mi+ rci =" -> 5
```

Its purpose is to choose another memory by number. With `(i)` in place of
the digit a command works on the memory whose number is in `i`: `st(i)`,
`rc(i)`, `sw(i)`, `cl(i)`, `m(i)+`, `m(i)-`, `m(i)*`, `m(i)/`.

```
hp "5 sti 7 st(i) rc5 =" -> 7
hp "2 sti 10 st2 4 m(i)+ rc(i) =" -> 14
```

The number is the whole part of `i` (of its real part), so `2.9` chooses
memory 2. It has to be 0 to 9:

```
$ hp
0
:: 12 sti rc(i)
rc(i) ??? no memory 12
12
:: q
```

`(i)` does not choose the index memory itself. In a program, `gto (i)` and
`gsb (i)` choose a label the same way (see
[Branches and calls](#branches-and-calls)), and `isgi`, `dsei`, `isg(i)`
and `dse(i)` count in these memories (see [Counters](#counters)).

## Complex numbers
<!-- topics: complex cmplx -->

### Complex mode
<!-- topics: mode -->
<!-- commands: complex real mC mR -->

hp does its arithmetic on complex numbers in both modes, and shows a complex
value in both: the square root of −4 is `2i` whichever mode is on.

```
hp "-4 sqrt =" -> 2i
hp -c "-4 sqrt =" -> 2i
```

`complex` (or `mC`) switches to complex mode and `real` (or `mR`) back (the
`-c` option starts in
complex mode). The mode changes how some commands behave, not what is shown.
In complex mode:

- the trigonometric functions work in radians;
- a number entered in [polar form](#polar-form) stays in polar form;
- a root taken with `^/x` is the principal one, so `-8 3 ^/x` is
  `1+1.732051i` where real mode gives −2 (`cbrt` gives −2 in both modes);
- `||` takes one value and gives its modulus (in real mode it is the
  [hypotenuse](#hypotenuse) of y and x).

Whether a complex result is allowed at all is a separate choice: see
[Real results only](#real-results-only).

### How complex numbers are shown
<!-- topics: shown display -->

A complex number is shown as it is typed, `a+bi` with no spaces, so a result
can be typed back in. Only what is needed is shown:

- a part too small to matter beside the other is left out, so a real result
  is a plain number and a purely imaginary one is `2i`;
- a 1 in front of `i` is left out: `i`, `-i`, `1+i`.

```
hp "3+4i 2 * =" -> 6+8i
hp "1+i 1-i * =" -> 2
hp "i 3 * =" -> 3i
```

A part is too small to matter when adding it to the other would not change
it (it is below 10⁻¹⁴ of the other), or when it is below 10⁻¹⁴ itself. Such a
part is the residue of rounding far more often than it is meant. `verbose`
leaves out only a part that is exactly zero, so it shows what is there:

```
hp "1+1e-17i =" -> 1
hp -v "1+1e-17i =" -> x: 1+10.000000E-18i
```

Each part is shown as any number is: see [Display](#display).

### Real results only
<!-- topics: cres rres results -->

A function of real numbers can have a complex result: the square root of
−4, the logarithm of −1, `asin` of 2. hp gives it. `rres` makes hp refuse
it instead, as a calculator that knows only real numbers would, and `cres`
allows it again:

```
hp "-4 sqrt =" -> 2i
hp "rres 4 sqrt =" -> 2
hp "rres cres -4 sqrt =" -> 2i
```

Under `rres` the answer to `-4 sqrt` is `sqrt ??? complex result`, and −4
stays in x. Only a complex result from real values is refused. A complex
number can still be typed, and a calculation that starts from one goes on
as usual:

```
hp "rres 3+4i sqrt =" -> 2+i
hp "rres 2i sq =" -> -4
```

`rres` covers matrices as it does numbers: see
[Eigenvalues](#eigenvalues) and [Functions of a matrix](#functions-of-a-matrix).
It has no effect in complex mode. In real mode [`?`](#status-and-help) shows
`rres` while it is on.

### Entering complex numbers
<!-- topics: entering literals input -->

Write a complex number as `a+bi`, with no spaces: `1+2i`, `3-4i`, `2i`. On
its own `i` is the square root of −1, so `1+i` and `-i` need no figure 1.
Either part may be a constant. A plain number is a complex number with no
imaginary part.

```
hp -c "1+2i 3+4i * =" -> -5+10i
hp -c "i sq =" -> -1
hp -c "pi+i =" -> 3.141593+i
```

A sign that follows the `e` of an exponent belongs to the exponent: `1e+2i`
is 100i, and 1 + 2i with an exponent on the real part is `1e0+2i`.

The pair `(re,im)` means the same and is still read:

```
hp -c "(1,2) (3,4) * =" -> -5+10i
hp -c "(pi,1) =" -> 3.141593+i
```

In decimal-comma mode write `1,5+2i`; in a pair the separator is `;`
instead: `(1,5;2)`.

Complex numbers can be entered in real mode too:

```
hp "1+i 1-i * =" -> 2
hp "3+4i abs =" -> 5
```

### Polar form
<!-- topics: polar -->

`r∠θ` enters a number in polar form, modulus r and angle θ, with θ in the
current angle unit; `(r,θ)p` means the same. Where `∠` is awkward to type,
`<` stands for it: `2<30`. A value entered in polar form is shown in polar
form, as `r∠θ` with both parts always, and a result is polar if either operand
was. In real mode a number typed in polar form is converted to cartesian at
once, but `to_pol` makes a polar value there as well, and it is then worked
on just as in complex mode.

```
hp -c "1∠90 =" -> 1∠90
hp -c "1<90 =" -> 1∠90
hp -c "(1,90)p =" -> 1∠90
hp -c "(1,90)p 1 + =" -> 1.414214∠45
hp "2∠90 im =" -> 2
```

`to_pol` converts x to polar form and `to_cart` back to cartesian. Changing
between degrees and radians converts the angles of polar values on the stack
and in the memories.

```
hp -c "(3,4) to_pol =" -> 5∠53.130102
hp "3+4i to_pol =" -> 5∠53.130102
hp "3+4i to_pol 2 * =" -> 10∠53.130102
hp "3+4i to_pol to_cart =" -> 3+4i
hp -c "radians (1,pi_over_2)p ^ * degrees =" -> 1∠180
```

### Complex commands
<!-- topics: commands cmds -->
<!-- commands: ri _ re im arg to_pol to_cart -->

These work on x in either mode.

| Command | Effect |
|---|---|
| `_` | complex conjugate: a+bi becomes a−bi |
| `ri` | swap the real and imaginary parts |
| `to_pol` | to polar form |
| `to_cart` | to cartesian form |

`abs` gives the modulus in either mode, and so does `||` in complex mode; see
[Hypotenuse](#hypotenuse).

```
hp -c "(3,4) _ =" -> 3-4i
hp -c "(3,4) ri =" -> 4+3i
hp "3+4i _ =" -> 3-4i
hp "3 ri =" -> 3i
```

`re`, `im` and `arg` take a number apart:

| Command | Effect |
|---|---|
| `re` | the real part |
| `im` | the imaginary part |
| `arg` | the angle, in the current angle unit, from −180 to 180 degrees (−π to π) |

The result is a real number; on a matrix they act on every element. In real
mode `arg` of a negative
number is 180 degrees. `arg` of 0 is 0.

```
hp -c "(3,4) re =" -> 3
hp -c "(3,4) im =" -> 4
hp -c "(3,4) arg =" -> 53.130102
hp "-1 sqrt im =" -> 1
hp "-5 arg =" -> 180
```

## Angles
<!-- topics: angles angle degrees radians -->
<!-- commands: deg rad -->

`degrees` (the default) and `radians` set the angle unit for the
trigonometric functions in real mode and for polar complex numbers. `deg`,
`rad`, `DEG` and `RAD` are accepted too.
An angle can be typed in the other unit, or in degrees, minutes and
seconds: see [angle units](#angle-units).

```
hp "90 sin =" -> 1
hp "radians pi_over_2 sin =" -> 1
```

In complex mode `sin`, `cos` and the rest always take and give radians;
the angle unit then applies only to polar numbers.

In real mode with `degrees`, a complex result of an inverse function is a
complex angle in degrees in both parts: `2 asin` is `90+75.456129i`, which is
asin 2 = `1.570796+1.316958i` radians. `sin` converts both parts back, so
`2 asin sin` gives 2.

## Statistics
<!-- topics: stats statistics -->

### Entering data
<!-- topics: entering data input -->
<!-- commands: { } -->

`{` starts a list of data and `}` ends it. In between, each token is either a
number (a list of x values) or a pair `x,y` (a list of points, for
regression); a list must be all one or the other. When the list ends hp
shows a table of results: what each is, the name to type for it, and its
value. Only plain numbers go in a list: a constant such as `pi`, or `inf` or
`nan`, is an error there, and the list carries on without it. A list with
nothing in it gives `empty set { } -- no statistics`.

```
$ hp
0
:: { 1 2 3 4 }
 n = 4                   x
 mean         ux  2.500000
 s.d.         sx  1.290994
 pop s.d.     px  1.118034
 sum        sumx        10
 sum sq    sumx2        30
 min        minx         1
 lower q     lqx  1.500000
 median       mx  2.500000
 upper q     uqx  3.500000
 max        maxx         4
:: ux
2.500000
:: q
```

A list can be spread over several lines; until the `}`, hp prints the
number of values so far after each line. In decimal-comma mode a pair is
written `x;y`.

In an expression the table is shown only when nothing follows the list. With
something after the `}` hp shows just the answer, as for any expression:

```
hp "{ 1 2 3 4 } sx =" -> 1.290994
hp "{ 1 2 3 4 } sumx 4 / =" -> 2.500000
```

A [matrix](#matrices) is entered with square brackets, as `[ [1 2] [3 4] ]`.

### Results
<!-- topics: results names -->
<!-- commands: n ux sx px sumx sumx2 minx lqx mx uqx maxx uy sy py sumy sumy2 miny lqy my uqy maxy -->

The results are kept under these names until the next list, and typing a
name pushes its value (in real mode). For a list of points each has an x and
a y form: `ux` and `uy`, `sumx2` and `sumy2`.

| Name | Meaning |
|---|---|
| `n` | the number of values |
| `ux` | the mean |
| `sx` | the standard deviation as an estimate from a sample: divided by n - 1 |
| `px` | the standard deviation of a whole population: divided by n |
| `sumx` | the sum |
| `sumx2` | the sum of the squares |
| `minx`, `maxx` | the smallest and the largest |
| `lqx`, `mx`, `uqx` | the lower quartile, the median and the upper quartile |

The quartiles are the medians of the lower and upper halves of the sorted
values. One value has no estimate of its spread: the table shows `-` for
`sx` and the name is not set.

```
hp "{ 2 4 4 4 5 5 7 9 } px =" -> 2
hp "{ 2 4 4 4 5 5 7 9 } sx =" -> 2.138090
hp "{ 2 4 4 4 5 5 7 9 } sumx2 =" -> 232
```

### A running total
<!-- topics: total totals running sum adding bill cls stat -->
<!-- commands: S Σ -->

`S` (or `Σ`) takes x off the stack and adds it to the data, as if it had
been one more value in the list. At the prompt hp answers with the count and
the total so far, which makes it the way to add up a long list such as a
bill:

```
$ hp
0
:: cls
0
:: 2.49 S
n = 1  sumx = 2.490000
0
:: 12.0 S
n = 2  sumx = 14.490000
0
:: undo
n = 1  sumx = 2.490000
12
:: drop 1.20 S
n = 2  sumx = 3.690000
0
:: 0.85 S
n = 3  sumx = 4.540000
0
:: sumx
4.540000
:: q
```

Every result is kept up to date, so `ux` is the average so far and `n` the
count. In an expression nothing is shown until the end:

```
hp "2.49 S 1.20 S 0.85 S sumx =" -> 4.540000
hp "{ 1 2 3 } 4 S ux =" -> 2.500000
```

| Command | Effect |
|---|---|
| `S` | add x to the data and drop it (rounded first in [finance mode](#finance)) |
| `undo` | take back the last value added, and show the count and total (see [Undo](#undo)) |
| `cls` | clear the data, to start a new total |
| `stat` | show the table of results for the data as they are |

When the data are a list of points, `S` adds the point whose x is in x and
whose y is in y.

### Regression
<!-- topics: regression pairs fit -->
<!-- commands: fit a b corr r2 cov sumxy -->

A list of points also gets the least-squares line y = ax + b:

```
$ hp
0
:: { 1,2 2,4 3,6.5 }
 n = 3                          x          y
 mean            ux uy          2   4.166667
 s.d.            sx sy          1   2.254625
 pop s.d.        px py   0.816497   1.840894
 sum         sumx sumy          6  12.500000
 sum sq    sumx2 sumy2         14  62.250000
 min         minx miny          1          2
 lower q       lqx lqy   1.500000          3
 median          mx my          2          4
 upper q       uqx uqy   2.500000   5.250000
 max         maxx maxy          3   6.500000

 y = a x + b
 a       2.250000
 b      -0.333333
 corr    0.997949
 r2      0.995902
 cov     2.250000
 sumxy  29.500000
:: a
2.250000
:: q
```

| Name | Meaning |
|---|---|
| `a`, `b` | the line y = ax + b |
| `corr` | the correlation coefficient |
| `r2` | its square |
| `cov` | the covariance, divided by n - 1 as `sx` is |
| `sumxy` | the sum of the products xy |

`fit` takes x and gives the y on the line, ax + b:

```
hp "{ 1,2 2,4 3,6.5 } 4 fit =" -> 8.666667
```

When every x is the same there is no line, and the table says `no line: x is
constant`. When every y is the same the line is flat (a = 0) and the
correlation is undefined, so `corr` and `r2` are not set.

## Matrices
<!-- topics: matrices matrix vectors vector -->

A matrix is one value, like a number: it takes one level of the stack, and
one memory holds it.

A matrix can be entered, shown, moved about, stored, transposed, added,
subtracted, multiplied and inverted; equations can be solved with one, and
its determinant found. The powers, roots, exponentials, logarithms and the
trigonometric and hyperbolic functions work on a square matrix too: see
[Functions of a matrix](#functions-of-a-matrix). The [rounding](#rounding)
commands, `abs`, `re`, `im` and `arg` work on every element. The other
functions of a number (`gamma`, `!`, `%`, `mod`, `atan2` and the rest)
refuse a matrix, with `gamma ??? not for a matrix`, and so does arithmetic
on a memory (`m1+`).

### Entering a matrix
<!-- topics: entering matrix brackets rows -->
<!-- commands: [ ] -->

A matrix is typed row by row, each row in square brackets and the whole in
square brackets:

```
hp "[ [1 2] [3 4] ] =" -> [ [1 2] [3 4] ]
hp "[[1 2][3 4]] =" -> [ [1 2] [3 4] ]
```

That is the matrix with rows 1 2 and 3 4. hp shows a matrix on one line, in
the form in which it is typed, with its numbers in the current display
setting. An element is a number or a constant:

```
hp "fix2 [[1 pi][e 2]] =" -> [ [1.00 3.14] [2.72 2.00] ]
```

An element can also be a complex number, `a+bi` or `(re,im)`. Each element
is shown as a number on its own would be:

```
hp "[[1 i]] =" -> [ [1 i] ]
```

A vector is a matrix of one row or of one column. A single row needs no
brackets of its own, and `T` turns it into a column:

```
hp "fix0 [1 2 3] =" -> [ [1 2 3] ]
hp "fix0 [1 2 3] T =" -> [ [1] [2] [3] ]
```

Braces are kept for a [statistics](#statistics) sample, `{ 1 2 3 }`; a
matrix typed in them is refused, with
`{ ??? a matrix is entered as [ [1 2] [3 4] ]`.

The rows must be the same length. After a mistake the matrix is given up,
and the rest of it on the line is passed over:

```
$ hp
0
:: [[1 2][3]] 7
] ??? ragged matrix
7
:: [[1 2][3 x]]
x ??? not a number
7
:: q
```

The other mistakes in the brackets are reported the same way:
`] ??? empty row`, `] ??? empty matrix`, `3 ??? outside a row` (a number
between two rows) and `[ ??? inside a row`.

A matrix can be spread over several lines; until it is closed, hp prints
the number of rows so far after each line (for a single row, the number of
its elements).

### Building a matrix
<!-- topics: building idn zero identity -->

| Command | Effect |
|---|---|
| `idn` | the identity matrix of the size in x |
| `zero` | a matrix of zeros, with its rows in y and its columns in x |

```
hp "2 idn =" -> [ [1 0] [0 1] ]
hp "fix0 2 3 zero =" -> [ [0 0 0] [0 0 0] ]
```

A size is a whole number from 1 to 32. That is the most rows or columns any
matrix can have: one typed with more is refused, `33 ??? more than 32
columns` or `[ ??? more than 32 rows`.

### Matrix commands
<!-- topics: transpose dim -->
<!-- commands: T H † -->

| Command | Effect |
|---|---|
| `T` | transpose: rows become columns |
| `†` or `H` | the Hermitian conjugate: the transpose with every element conjugated |
| `dim` | push the number of rows, then the number of columns; the matrix stays |

```
hp "fix0 [[1 2 3][4 5 6]] T =" -> [ [1 4] [2 5] [3 6] ]
hp "fix0 [[1 2 3]] T =" -> [ [1] [2] [3] ]
hp "[[1 2 3][4 5 6]] dim =" -> 3
hp "[[1 2 3][4 5 6]] dim drop =" -> 2
```

The second example is how a column vector is typed. `T` and `dim` need a
matrix in x (`T ??? needs a matrix`).

The commands that move values work on a matrix as on a number: `^`
(duplicate), `xy`, `R`, `r`, `drop`, `clx`, and the memory commands `st`n,
`rc`n, `sw`n and `cl`n. `msh` shows a matrix in its memory.

```
hp "fix0 [[1 2][3 4]] st3 cl rc3 T =" -> [ [1 3] [2 4] ]
```

In a program a matrix is recorded as it is typed, a step for each bracket
and each element.

### Matrix arithmetic
<!-- topics: arithmetic product scaling power conjugate -->

| Command | Effect |
|---|---|
| `+` `-` | add or subtract two matrices of the same shape, element by element |
| `*` | the matrix product of y and x; or a number times a matrix |
| `/` | a matrix in y divided by a number in x |
| `^x` | a square matrix in y to the power in x; a negative whole power is of the [inverse](#inverse-and-solving-equations) |
| `--` | negate every element |
| `_` | the complex conjugate of every element |

```
hp "fix0 [[1 2][3 4]] [[5 6][7 8]] + =" -> [ [6 8] [10 12] ]
hp "fix0 [[1 2][3 4]] [[5 6][7 8]] * =" -> [ [19 22] [43 50] ]
hp "fix0 [[1 2 3]] [[4][5][6]] * =" -> [ [32] ]
hp "fix0 [[1 2][3 4]] 3 * =" -> [ [3 6] [9 12] ]
hp "fix2 [[1 2][3 4]] 4 / =" -> [ [0.25 0.50] [0.75 1.00] ]
hp "fix0 [[1 2][3 4]] 3 ^x =" -> [ [37 54] [81 118] ]
```

The product is in the order typed: `A B *` is A times B, so the columns of
A must be as many as the rows of B. The third example is the dot product of
two vectors, as a matrix of one element.

A number multiplies a matrix from either side, but is not added to one:
`+` and `-` need two matrices.

A whole power is a repeated product, and the power 0 gives the identity
matrix. Other powers are a [function of the matrix](#functions-of-a-matrix).

`†`, which can also be typed `H`, is the Hermitian conjugate: `T _` in one
step. For a matrix of real numbers it is the transpose; a number in x is
conjugated, as by `_`.

```
hp -c "fix0 [[1 (0,1)]] † =" -> [ [1] [-i] ]
hp -c "fix0 [[1 (0,1)]] H =" -> [ [1] [-i] ]
hp "fix0 [[1 2][3 4]] H =" -> [ [1 3] [2 4] ]
hp -c "fix0 (3,4) † =" -> 3-4i
```

What cannot be done is refused, and the stack is left as it was:

```
$ hp
0
:: fix0 [[1 2]] [[1 2 3]] +
+ ??? matrices differ in shape
[ [1 2 3] ]
:: *
* ??? columns of y differ from rows of x
[ [1 2 3] ]
:: 2 ^x
^x ??? needs a square matrix
2
:: q
```

### Inverse and solving equations
<!-- topics: inverse solving equations linear singular fit leastsquares -->

| Command | Effect |
|---|---|
| `1/` | the inverse of a matrix |
| `/` | with a matrix B in y and a matrix A in x: the X for which A X = B |

```
hp "fix2 [[1 2][3 4]] 1/ =" -> [ [-2.00 1.00] [1.50 -0.50] ]
hp "fix2 [[1 2][3 4]] -1 ^x =" -> [ [-2.00 1.00] [1.50 -0.50] ]
```

To solve the equations

    2x +  y +  z = 4
     x + 3y + 2z = 5
     x           = 6

enter the right-hand sides as a column, then the matrix of coefficients,
and divide:

```
hp "fix0 [[4][5][6]] [[2 1 1][1 3 2][1 0 0]] / =" -> [ [6] [15] [-23] ]
```

So x = 6, y = 15 and z = -23. B can have several columns, each a set of
right-hand sides: the answer has a column for each. `B A /` is the inverse
of A times B, but it is found without forming the inverse, which is quicker
and more accurate. A number in y in place of B gives that number times the
inverse.

The work is done by Gaussian elimination with partial pivoting.

Not every matrix has an inverse, and not every set of equations has just
one solution. A square matrix can be singular, as `[[1 2][2 4]]` is, whose
second row is twice its first; and a matrix that is not square stands for
more equations than unknowns, or fewer. hp does not refuse these. `/`
gives the X that brings A X as near to B as it can be brought, and where
several do equally well, the smallest of them.

With more equations than unknowns that is a least-squares fit. Here it
fits the line a + b t through the points (0,1), (1,3), (2,2) and (3,5):

```
hp "fix4 [[1][3][2][5]] [[1 0][1 1][1 2][1 3]] / =" -> [ [1.1000] [1.1000] ]
```

With fewer it is the shortest solution. Of all the x, y, z with
x + 2y + 3z = 14:

```
hp "fix4 [[14]] [[1 2 3]] / =" -> [ [1.0000] [2.0000] [3.0000] ]
```

For a singular matrix the equations may agree with one another or not.
The first pair below agree (the second is twice the first) and are
solved; the second pair cannot both hold, and the answer is the nearest:

```
hp "fix4 [[5][10]] [[1 2][2 4]] / =" -> [ [1.0000] [2.0000] ]
hp "fix4 [[5][6]] [[1 2][2 4]] / =" -> [ [0.6800] [1.3600] ]
```

`1/` of such a matrix, and a negative power of a singular one, is the
[pseudo-inverse](#singular-values), which is what `/` works by in these
cases:

```
hp "fix4 [[1 2][2 4]] 1/ =" -> [ [0.0400 0.0800] [0.0800 0.1600] ]
```

Since nothing is refused, an answer does not show that the equations had
an exact solution. `det` (zero for a singular matrix), `rank` and `cond`
tell: see [Singular values](#singular-values). A matrix counts as
singular when a pivot of the elimination is negligible against the size
of its elements, so a matrix of small numbers is not singular for being
small. B must have as many rows as A.

### Determinant, trace and norm
<!-- topics: determinant det trace tr norm -->

| Command | Effect |
|---|---|
| `det` | the determinant of a square matrix |
| `tr` | the trace of a square matrix: the sum of its diagonal |
| `norm` | the root of the sum of the squares of the elements' magnitudes |

Each takes the matrix from x and leaves a number.

```
hp "fix0 [[1 2][3 4]] det =" -> -2
hp "fix0 [[2 1 1][1 3 2][1 0 0]] det =" -> -1
hp "fix0 [[1 2][3 4]] tr =" -> 5
hp "fix0 [[3 4]] norm =" -> 5
```

The determinant of a matrix up to 4 by 4 is found by the direct formula, so
that of a matrix of whole numbers is exact. A larger one is found by
elimination and can be out in its last places. A singular matrix has the
determinant 0, or a number very close to it.

`norm` of a vector is its length.

### Elements
<!-- topics: get put element -->

| Command | Effect |
|---|---|
| `get` | *matrix row column* `get`: the element; the matrix stays, in y |
| `put` | *matrix value row column* `put`: the matrix with that element set |

Rows and columns are counted from 1, and the row comes first.

```
hp "fix0 [[1 2 3][4 5 6]] 2 3 get =" -> 6
hp "fix0 [[1 2 3][4 5 6]] 2 3 get drop =" -> [ [1 2 3] [4 5 6] ]
hp "fix0 [[1 2][3 4]] 9 2 1 put =" -> [ [1 2] [9 4] ]
hp "fix0 2 2 zero 5 1 1 put 6 2 2 put =" -> [ [5 0] [0 6] ]
```

`get` keeps the matrix so that one element after another can be taken:
`xy` brings the matrix back to x, and `drop` removes it when it is no
longer wanted. `put` takes the value, the row and the column and leaves
the changed matrix in x.

A vector is a matrix of one row or one column, so its elements take both
numbers: the third element of a row vector is `1 3 get`.

A row or column that the matrix does not have, or one that is not a whole
number, is refused with `??? no such element` and the stack is unchanged.
The value given to `put` must be a number (`put ??? not for a matrix`).

### Singular values
<!-- topics: sv svd rank nullity null kernel cond condition pinv pseudoinverse -->

| Command | Effect |
|---|---|
| `sv` | the singular values, as a column with the largest first |
| `svd` | the decomposition: `U` in z, `S` in y and `V` in x |
| `rank` | the rank: how many singular values count as not zero |
| `nullity` | the nullity: the number of columns less the rank |
| `null` | the null space: the vectors the matrix takes to zero, as columns |
| `cond` | the condition number: the largest singular value over the smallest |
| `pinv` | the pseudo-inverse |

Each takes the matrix from x, which can be of any shape.

```
hp "fix4 [[3 0][0 4]] sv =" -> [ [4.0000] [3.0000] ]
hp "fix4 [[1 2][3 4][5 6]] sv =" -> [ [9.5255] [0.5143] ]
hp "fix0 [[1 2][2 4]] rank =" -> 1
hp "fix4 [[1 2][3 4]] cond =" -> 14.9330
```

`svd` leaves three matrices, with `S` diagonal and the columns of `U` and
of `V` at right angles to one another and of length 1. The matrix is their
product, `U` times `S` times the transpose of `V`, so `T * *` after `svd`
gives it back:

```
hp "fix4 [[1 2][3 4]] svd drop =" -> [ [5.4650 0.0000] [0.0000 0.3660] ]
hp "fix4 [[1 2 3][4 5 6]] svd T * * =" -> [ [1.0000 2.0000 3.0000] [4.0000 5.0000 6.0000] ]
```

For a matrix of complex numbers it is the conjugate of the transpose of
`V`: `_ T * *`. `S` is square, with as many rows as the matrix has rows or
columns, whichever is fewer, and `U` and `V` have that many columns.

`nullity` counts the independent vectors that the matrix takes to zero,
and `null` gives that many, as the columns of a matrix. They are of length
1 and at right angles to one another, and each is given the sign that
makes its largest element positive. The matrix times `null` is all zeros:

```
hp "fix0 [[1 2 3][4 5 6][7 8 9]] nullity =" -> 1
hp "fix4 [[1 2 3][4 5 6][7 8 9]] null =" -> [ [-0.4082] [0.8165] [-0.4082] ]
hp "fix4 [[1 2][2 4]] null =" -> [ [0.8944] [-0.4472] ]
```

A matrix of nullity 0 takes only the zero vector to zero, and `null`
refuses it: `null ??? no null space`. When the nullity is 2 or more the
columns are one choice among many.

A singular value counts as zero for `rank`, `nullity` and `null` when it
is smaller than the
largest by the rounding of the arithmetic. `cond` of a singular matrix is
a very large number: the larger `cond` is, the fewer places of `1/` and
`/` can be trusted, about one place lost for each power of ten.

`pinv` is the inverse of a square matrix that has one. For any other
matrix it gives the nearest thing: `B A pinv xy *` is the X for which
A X is as close to B as it can be.

```
hp "fix4 [[1 2][3 4]] pinv =" -> [ [-2.0000 1.0000] [1.5000 -0.5000] ]
hp "fix4 [[1][3][2][5]] [[1 0][1 1][1 2][1 3]] pinv xy * =" -> [ [1.1000] [1.1000] ]
```

`1/` and `/` turn to the pseudo-inverse by themselves when a matrix has
no inverse (see [Inverse and solving equations](#inverse-and-solving-equations)).
`pinv` always goes by the singular values, where `1/` of a matrix that
has an inverse goes by elimination, which is quicker.

### Eigenvalues
<!-- topics: ev eig eigenvalue eigenvalues eigenvector eigenvectors -->

| Command | Effect |
|---|---|
| `ev` | the eigenvalues, as a column |
| `eig` | the eigenvectors and eigenvalues: `V` in y and `D` in x |

Each takes the matrix from x, which must be square. The eigenvalues come
largest first: by real part, and where the real parts are equal by
imaginary part.

```
hp "fix4 [[2 1][1 2]] ev =" -> [ [3.0000] [1.0000] ]
hp "fix4 [[1 2][3 4]] ev =" -> [ [5.3723] [-0.3723] ]
hp "fix4 [[2 1][1 2]] ev 1 1 get =" -> 3.0000
```

`eig` leaves two matrices. `D` is diagonal and holds the eigenvalues; each
column of `V` is the eigenvector that goes with the eigenvalue in the same
column of `D`, so that the matrix times `V` is `V` times `D`. An
eigenvector has length 1, and its largest component is positive.

```
hp "fix4 [[2 1][1 2]] eig =" -> [ [3.0000 0.0000] [0.0000 1.0000] ]
hp "fix4 [[2 1][1 2]] eig drop =" -> [ [0.7071 0.7071] [0.7071 -0.7071] ]
hp "fix4 [[4 1][2 3]] eig xy st1 xy * rc1 1/ * =" -> [ [4.0000 1.0000] [2.0000 3.0000] ]
```

The last line puts the matrix back together as `V` times `D` times the
inverse of `V`.

A matrix of real numbers can have complex eigenvalues: a turn through a
right angle has `i` and `-i`, and a system that oscillates has an imaginary
pair whose size is its frequency. They are given with the positive
imaginary part first:

```
hp "[[0 1][-1 0]] ev =" -> [ [i] [-i] ]
hp "[[0 1][-4 0]] ev =" -> [ [2i] [-2i] ]
```

Under [`rres`](#real-results-only) the answer is `ev ??? complex result`,
and the matrix is left in x.

A symmetric matrix (equal to its transpose, or for complex numbers to the
conjugate of its transpose) always has real eigenvalues, and its
eigenvectors are at right angles to one another.

Some matrices have fewer eigenvectors than rows: `[[1 1][0 1]]` has the
eigenvalue 1 twice and only one direction that it leaves alone. `eig`
does not refuse such a matrix. The columns of `V` are then the same, or
nearly, `V` has no inverse, and repeated eigenvalues are found less
exactly than others: to about the square root of the usual precision for
a pair, fewer places still for three or more.

### Functions of a matrix
<!-- topics: functions exponential logarithm root roots expm trig -->

The powers, roots, exponentials and logarithms of a number, and its
trigonometric and hyperbolic functions, are also those of a square matrix. They are functions of the matrix as a whole, not of
its elements one by one: `sq` is the matrix times itself, and `sqrt` gives
the matrix whose square it is.

| Command | Effect |
|---|---|
| `sq` `cb` | the matrix times itself, once or twice |
| `exp` `alog2` `alog10` | e, 2 or 10 to the power of the matrix |
| `ln` `log2` `log10` | the logarithm: the matrix that `exp`, `alog2` or `alog10` turns back into this one |
| `sqrt` `cbrt` | the square or cube root |
| `^x` | a matrix in y to any power in x; or a number in y to the power of a matrix in x |
| `^/x` | the root of the matrix in y that x counts: `2 ^/x` is `sqrt` |
| `sin` `cos` `tan` `sec` `csc` `cot` | the trigonometric functions, and `asin` `acos` and the rest, their inverses |
| `sinh` `cosh` `tanh` `sech` `csch` `coth` | the hyperbolic functions, and `asinh` `acosh` and the rest, their inverses |

```
hp "fix4 [[1 2][3 4]] exp =" -> [ [51.9690 74.7366] [112.1048 164.0738] ]
hp "fix4 [[4 1][2 3]] sqrt =" -> [ [1.9621 0.2740] [0.5479 1.6882] ]
hp "fix4 [[4 1][2 3]] sqrt sq =" -> [ [4.0000 1.0000] [2.0000 3.0000] ]
hp "fix4 [[4 1][2 3]] ln =" -> [ [1.3040 0.3054] [0.6109 0.9986] ]
hp "fix4 [[4 1][2 3]] ln exp =" -> [ [4.0000 1.0000] [2.0000 3.0000] ]
hp "fix4 [[4 1][2 3]] 1.5 ^x =" -> [ [8.3964 2.7840] [5.5679 5.6124] ]
hp "fix4 2 [[1 2][3 4]] ^x =" -> [ [10.4827 14.1519] [21.2278 31.7106] ]
```

`exp` of `[[0 t][-t 0]]` is the turn through the angle t, in radians
whatever the angle mode. The first line below is the turn through 1
radian; the second takes the logarithm of a quarter turn, and finds its
angle, pi/2:

```
hp "fix4 [[0 1][-1 0]] exp =" -> [ [0.5403 0.8415] [-0.8415 0.5403] ]
hp "fix4 [[0 1][-1 0]] ln =" -> [ [0.0000 1.5708] [-1.5708 0.0000] ]
```

The trigonometric functions follow the angle mode as they do for a
number: with `degrees` the matrix is taken to be in degrees, and an
inverse gives one in degrees; in complex mode they work in radians. The
hyperbolic functions do not depend on it, and `sinh` and `cosh` add up
to `exp`:

```
hp "fix4 [[30 0][0 90]] sin =" -> [ [0.5000 0.0000] [0.0000 1.0000] ]
hp "radians fix4 [[1 2][3 4]] sin =" -> [ [-0.4656 -0.1484] [-0.2226 -0.6882] ]
hp "fix4 [[0.1 0.2][0.3 0.4]] asin sin =" -> [ [0.1000 0.2000] [0.3000 0.4000] ]
hp "fix4 [[1 2][3 4]] sinh [[1 2][3 4]] cosh + =" -> [ [51.9690 74.7366] [112.1048 164.0738] ]
```

Every square matrix has an exponential and whole powers. The roots, the
logarithms, the powers that are not whole and the trigonometric and
hyperbolic functions are found from the
[eigenvalues](#eigenvalues), the function being taken of each, and that
sets four limits:

- A matrix with too few eigenvectors (`[[1 1][0 1]]`), or one very near
  to it, is refused: `ln ??? defective matrix`.
- A logarithm, or a negative power, of a matrix with a zero eigenvalue is
  refused: `ln ??? singular matrix`. Such a matrix does have a square
  root.
- A matrix of real numbers with a negative eigenvalue has a complex root
  and logarithm, as -4 has. So has an inverse function outside its real
  range: `asin` with an eigenvalue over 1. Under
  [`rres`](#real-results-only) they are refused:
  `sqrt ??? complex result`.
- A function with no value at an eigenvalue is refused: `cot` with a zero
  eigenvalue gives `cot ??? not finite at an eigenvalue`.

```
hp "fix4 [[1 2][3 4]] sqrt =" -> [ [0.5537+0.4644i 0.8070-0.2124i] [1.2104-0.3186i 1.7641+0.1458i] ]
```

The root and the logarithm given are the principal ones, as for a number;
a matrix has others. An exponential too large to hold is refused with
`exp ??? overflow`. All of these need a square matrix
(`exp ??? needs a square matrix`), and the stack is left as it was after a
refusal.

## Units
<!-- topics: units unit imperial conversion -->

hp converts imperial units to metric. The stack holds plain numbers; a
conversion gives the metric value, and the unit is not kept with it. Lengths
go to metres, masses to kilograms and volumes to litres unless you
[choose another metric unit](#choosing-the-metric-unit). A single value can
also go [the other way](#metric-to-imperial), from metric to imperial.

### The units
<!-- topics: list table -->
<!-- commands: in ft yd mi oz lb st floz pt gal acre degF °F " ' '' -->

| Unit | Name | Converts to |
|---|---|---|
| inch | `in`, `"` or `''` | m |
| foot | `ft` or `'` | m |
| yard | `yd` | m |
| mile | `mi` | m |
| ounce | `oz` | kg |
| pound | `lb` | kg |
| stone | `st` | kg |
| fluid ounce | `floz` | L |
| pint | `pt` | L |
| gallon | `gal` | L |
| acre | `acre` | ha |
| degree Fahrenheit | `degF` or `°F` | °C |

Volumes are UK imperial measures. The conversion factors are exact, by
definition (an inch is 25.4 mm). The last column is the metric unit used
until you choose another.

### Converting a value
<!-- topics: converting command -->

A unit name on its own converts x, as if it were in that unit:

```
hp "72 in =" -> 1.828800
hp "100 degF =" -> 37.777778
```

The number is the real part of x; an imaginary part is left as it is.

### Quantities
<!-- topics: quantities quantity literal -->

A number written with its unit, with no space, is pushed as its metric value.
Several pairs of the same kind add up, so a height or a weight can be typed
the way it is usually written:

```
hp "5ft =" -> 1.524000
hp "5'11\" =" -> 1.803400
hp "7st5lb =" -> 46.720014
hp "98.6°F =" -> 37
```

A quantity mixes kinds or repeats a unit only by mistake, so those are
errors: `5ft3lb ??? mixed units`, `5ft2ft ??? repeated unit`. A sign applies
to the whole quantity: `-5ft6in` is −1.6764 m. Temperatures cannot be
combined with anything. The number is a plain decimal, with no exponent:
`1e3mm` is an error.

Two apostrophes are another way to type `"`, which saves escaping it on the
command line:

```
hp "5'11'' =" -> 1.803400
```

Typed on a line of its own, a conversion confirms itself:

```
$ hp
0
:: 5'11"
5'11" = 1.803400 m
1.803400
:: q
```

Body-mass index, weight in kg over height in metres squared:

```
hp "14st 5'10\" ^2 / =" -> 28.122783
```

### Choosing the metric unit
<!-- topics: to target metric mm cm -->
<!-- commands: → -> m km g kg mL ml L l ha °C -->

`to` followed by a metric unit makes that the unit its kind converts to,
for the rest of the session; `→` is the same as `to`, and so is `->`, which
can be typed on any keyboard and stands for `→` wherever it is used:

| Kind | Metric units |
|---|---|
| length | `mm`, `cm`, `m`, `km` |
| mass | `g`, `kg` |
| volume | `mL` (or `ml`), `L` (or `l`) |
| area | `ha` |
| temperature | `°C` |

```
hp "to mm 9.4\" =" -> 238.760000
hp "→ cm 5'11\" =" -> 180.340000
hp "to g 1lb =" -> 453.592370
```

Each kind keeps its own choice, so after `to mm` a mass still goes to kg.
Every length goes to the same unit, so lengths can still be added and
subtracted. `to` with nothing after it shows the current choices, and `?`
shows them too:

```
$ hp
0
:: to cm
0
:: 9.4"
9.4" = 23.876000 cm
23.876000
:: to
to cm kg L
23.876000
:: q
```

A metric unit written straight after a quantity or a unit name converts that
one value to it and leaves the choice alone; `→` may go between them:

```
hp "9.4\"mm =" -> 238.760000
hp "9.4\"→cm =" -> 23.876000
hp "5'11\"cm =" -> 180.340000
hp "72 incm =" -> 182.880000
hp "to mm 9.4\"m =" -> 0.238760
```

A metric unit of the wrong kind is an error: `9.4"kg ??? mixed units`, and
`to ft ??? unknown unit`, since `to` takes only metric units.

### Metric to imperial
<!-- topics: reverse feet stone fahrenheit -->

The unit written after a quantity can be any unit of the same kind, and the
quantity itself can be metric, so one value converts the other way:

```
hp "180cm→ft =" -> 5.905512
hp "180cm->ft =" -> 5.905512
hp "70kg→st =" -> 11.023113
hp "20°C→°F =" -> 68
hp "2ha→acre =" -> 4.942108
hp "1500mm→m =" -> 1.500000
```

The arrow may be left out, as `180cmft`; where that could be read two ways
the longer first unit is taken, so `5mmm` is 5 mm in metres. The result is a
plain number: 5.905512 feet, not feet and inches.

A metric quantity with no unit after it goes to the metric unit chosen for
its kind, so it can be mixed with imperial ones in a calculation:

```
hp "180cm =" -> 1.800000
hp "1m80cm 5'11\" - =" -> -0.003400
```

To convert x, write both units with the arrow between them. x is taken to be
in the first:

```
hp "1.8034 m→ft =" -> 5.916667
hp "37 °C→°F =" -> 98.600000
```

A metric unit on its own is not a command, because `g` and `m` already mean
other things, and `to` still takes only metric units, so a calculation such
as the body-mass index above always works in metric.

### Angle units
<!-- topics: dms arc minutes seconds -->
<!-- commands: ° -->

Angles convert in the same way. The units are `deg` (or `°`) and `rad`, with
`'` for minutes and `"` (or `''`) for seconds of arc:

```
hp "1deg→rad =" -> 0.017453
hp "1rad->deg =" -> 57.295780
hp "180 deg→rad =" -> 3.141593
hp "1deg→' =" -> 60
```

An angle in degrees, minutes and seconds is written as one quantity. The
result is a plain number of degrees, and a sign applies to the whole angle:

```
hp "12deg30'15'' =" -> 12.504167
hp "12°30'15\" =" -> 12.504167
hp "-12deg30' =" -> -12.500000
hp "30deg30' sin =" -> 0.507538
```

With no unit after it an angle is given in the current
[angle mode](#angles), so it can go straight into a trigonometric function
in either mode:

```
hp "90deg =" -> 90
hp "radians 90deg =" -> 1.570796
hp "radians 90deg sin =" -> 1
```

`'` and `"` are minutes and seconds only after an angle unit, or when the
unit after the arrow is an angle; otherwise they are feet and inches:

```
hp "30'→deg =" -> 0.500000
hp "30' =" -> 9.144000
```

`deg` and `rad` on their own still set the angle mode, so to convert x write
both units with the arrow, as for a metric unit. There is no `to rad`: the
angle mode is the choice of unit.

## Programs
<!-- topics: programs program prgm programming -->

A program is a list of tokens kept to be applied later, as often as wanted.
It is recorded by typing it, between `prgm` and `prgm`:

```
hp "prgm lbl .hyp sq xy sq + sqrt rtn prgm 3 4 .hyp =" -> 5
```

`lbl .hyp` names the place, the tokens after it are the program, and `rtn`
ends it. Typing `.hyp` then runs it, like any other command.

### Recording
<!-- topics: recording record -->
<!-- commands: list clp -->

`prgm` starts recording and `prgm` again ends it. While recording, tokens are
not applied: each becomes a numbered **step**, added at the end of the
program (or elsewhere: see [Editing](#editing)). Instead of the stack, hp
shows the step just recorded:

```
$ hp
0
:: prgm
prgm 000
:: lbl .double 2 *
prgm 003 *
:: rtn
prgm 004 rtn
:: prgm
0
:: 21 .double
42
:: q
```

There is one program, which can hold many labels. It is kept until hp ends.

| Command | Effect |
|---|---|
| `prgm` | start or end recording |
| `list` | show the steps with their numbers |
| `clp` | clear the program |

`list` and `clp` act at once even while recording, and so do the editing
commands, and `=`, `q` and `quit`, which end hp as usual. A token is not checked when it is recorded: a
mistake shows when the program runs.

### Labels
<!-- topics: labels label lbl -->

`lbl .name` marks a place in the program. A label is a dot and its name, so
it can never be mistaken for one of hp's own words: `.sq`, `.a` and `.n` are
all labels, whatever `sq`, `a` and `n` mean. A name without its dot is refused
(`lbl f ??? a label starts with .`). The name is any token but `(i)`,
and each name can be used once. A label is only a mark: a program that runs into one
carries on through it.

```
hp "prgm lbl .a 1 + lbl .b 2 * prgm 3 .a =" -> 8
hp "prgm lbl .a 1 + lbl .b 2 * prgm 3 .b =" -> 6
```

A label called `.1` or `.2` can only be reached with `gto` or `gsb`, since
typed alone `.1` is the number 0.1.

### Running
<!-- topics: running run gsb cont -->

| Command | Effect |
|---|---|
| `.name` | run the program from `lbl .name` |
| `gsb .name` | the same, whatever the name |
| `gto .name` | go to `lbl .name` without running |
| `cont` | carry on from the current step |
| `sst` | apply the current step only |
| `bst` | go back one step, applying nothing |
| `rtn` | go back to the start of the program |

The program runs until a `rtn` with nothing to return to, a `stop`, the end
of the program, or an error. Nothing is shown while it runs; the stack is
shown when the line is finished, as always.

`sst` goes through a program a step at a time, showing each step as it is
applied; from the start of the program it begins at step 1. `bst` shows the
step it goes back to.

```
$ hp
0
:: prgm lbl .f 1 2 + rtn prgm
0
:: gto .f sst sst
step 001 lbl .f
step 002 1
1
:: sst sst
step 003 2
step 004 +
3
:: q
```

### Branches and calls
<!-- topics: branches calls branch call gto rtn stop subroutines -->
<!-- commands: pse -->

Inside a program:

| Step | Effect |
|---|---|
| `gto .name` | carry on from `lbl .name` |
| `gsb .name` | call: run from `lbl .name`, and come back here at its `rtn` |
| `.name` | the same call, by the label's name |
| `solve .name` | a root of the function at `lbl .name` (see [Solving](#solving)) |
| `integ .name` | its integral (see [Integrating](#integrating)) |
| `rtn` | return from a call; with no call pending, end the program |
| `stop` | stop here; `cont` carries on |
| `pse` | show the stack, wait a second and carry on |

```
hp "prgm lbl .abs x<0 -- rtn lbl .dist - .abs rtn prgm 3 10 .dist =" -> 7
hp "prgm lbl .a 1 + stop 10 * rtn prgm 1 .a cont =" -> 20
```

The end of the program is a `rtn`. Calls can be nested 256 deep.

`pse` shows the values a program passes through:

```
$ hp
0
:: prgm lbl .f 1 pse 2 * pse 2 * rtn prgm
0
:: .f
1
2
4
:: q
```

The wait is only for someone watching: at a terminal or in the window `pse`
pauses for a second, and a line typed during the pause stops the program
there. In an expression, a script or a pipe there is no wait.

`gto (i)` and `gsb (i)` go to the label whose name is a dot and the whole number in
the [index memory](#the-index-memory), so a program can work out where to go
next. Here `.pick` calls label `.1`, `.2` or `.3` according to x:

```
hp "prgm lbl .pick sti gsb (i) rtn lbl .1 10 rtn lbl .2 20 rtn lbl .3 30 rtn prgm 2 .pick =" -> 20
```

If there is no such label the program stops there:

```
$ hp
0
:: prgm lbl .a gto (i) prgm
0
:: 7 sti .a
gto (i) ??? no such label .7
stopped at step 002 gto (i)
7
:: q
```

Both also work typed outside a program.

### Tests
<!-- topics: tests test conditions compare -->
<!-- commands: x=0 x!=0 x<0 x>0 x<=0 x>=0 x=y x!=y x<y x>y x<=y x>=y -->

A test compares `x` with zero or with `y`. When it is true the next step is
applied; when it is false the next step is skipped. The stack is not changed.

| Against zero | Against y | True when |
|---|---|---|
| `x=0` | `x=y` | equal |
| `x!=0` | `x!=y` | not equal |
| `x<0` | `x<y` | x is less |
| `x>0` | `x>y` | x is greater |
| `x<=0` | `x<=y` | x is less or equal |
| `x>=0` | `x>=y` | x is greater or equal |

`≠`, `≤` and `≥` can be written for `!=`, `<=` and `>=`. Usually the step
after a test is a `gto`. This program adds up the whole numbers from 1 to x,
counting down in memory 0:

```
hp "prgm lbl .sum st0 0 lbl .top rc0 x=0 gto .done + 1 m0- drop gto .top lbl .done drop rtn prgm 10 .sum =" -> 55
```

Values are compared exactly, with no allowance for rounding. Real mode
compares the real parts. Complex mode compares the
whole values for `=` and `!=`, and only the real parts for the others.
Typed outside a program, a test does nothing.

### Flags
<!-- topics: flags flag sf cf -->
<!-- commands: sf# cf# fs?# fc?# -->

There are ten flags, `0` to `9`, each set or clear. They are all clear when
hp starts, and `cla` clears them. A flag lets one part of a program leave a
yes or no for another.

| Command | Effect |
|---|---|
| `sf`n | set flag n |
| `cf`n | clear flag n |
| `fs?`n | test: true when flag n is set |
| `fc?`n | test: true when flag n is clear |

`fs?` and `fc?` are tests like the others: the next step is skipped when
the test is false.

```
hp "prgm lbl .f fs?1 10 fc?1 20 rtn prgm sf1 .f =" -> 10
hp "prgm lbl .f fs?1 10 fc?1 20 rtn prgm cf1 .f =" -> 20
```

### Counters
<!-- topics: counters counter loops loop isg dse -->
<!-- commands: isg# dse# isgi dsei isg(i) dse(i) -->

`isg`n and `dse`n count a loop in memory n, and test whether it has
finished. The memory holds the count, its limit and its step in one number,
`nnnnn.xxxii`: `nnnnn` is the count, the three digits `xxx` are the limit
and the two digits `ii` are the step. A step of `00`, or none, is 1.

| Command | Effect |
|---|---|
| `isg`n | add the step to the count; skip the next step if the count is now over the limit |
| `dse`n | take the step from the count; skip the next step if the count is now at or under the limit |

So the step after `isg` or `dse` is usually the `gto` that goes round
again. With `1.003` in memory 1 this program goes round with the count at
1, 2 and 3, and adds them up:

```
hp "1.003 st1 prgm lbl .f 0 lbl .t rc1 int + isg1 gto .t rtn prgm .f =" -> 6
```

A plain whole number counts down to zero with `dse`: this goes round five
times.

```
hp "5 st0 prgm lbl .f 0 lbl .t 1 + dse0 gto .t rtn prgm .f =" -> 5
```

`0.01002` counts 0, 2, 4, ... 10 with `isg`. The limit and step are read to
the fifth decimal place, so `1.01` has a limit of 10. The count can be
negative. Only the real part of the memory is the counter. Typed outside a
program, `isg` and `dse` change the memory and skip nothing.

The counter can be the [index memory](#the-index-memory), with `isgi` and
`dsei`, or the memory it chooses, with `isg(i)` and `dse(i)`. Counting in
`i` and using `(i)` in the loop works through the memories in turn: this
adds up memories 1 to 3.

```
hp "10 st1 20 st2 30 st3 prgm lbl .sum 0 lbl .t rc(i) + dsei gto .t rtn prgm 3 sti .sum =" -> 60
```

### Solving
<!-- topics: solving solve root roots -->

`solve .name` finds a root of a function: an x at which it is zero. The
function is the program from `lbl .name`. It is run with x in the stack and
must leave its value in x and return.

Two guesses are given first, in y and x, and they are taken as a bracket
round the root:

```
hp "prgm lbl .f sq 2 - rtn prgm 1 2 solve .f =" -> 1.414214
```

That is the root of x^2 - 2 between 1 and 2. `solve` takes the guesses away
and leaves three values: the root in x, the estimate before it in y and the
function at the root in z. A z far from zero means that what was found is
not a root, but a place where the function jumps across zero.

If the function has opposite signs at the two guesses there is a root
between them, and `solve` narrows the bracket until it has it. If the signs
are the same, `solve` first looks further and further out on either side for
a change of sign:

```
hp "prgm lbl .f sq 2 - rtn prgm 3 4 solve .f =" -> 1.414214
```

That search is given up after 100 runs of the function, and the stack is
left as it was:

```
$ hp
0
:: prgm lbl .f sq 1 + rtn prgm
0
:: 1 2 solve .f
solve .f ??? no root
2
:: q
```

The function starts with its x in every place of the stack, so x can be
used again without storing it: x^3 - x - 1, as x(x^2 - 1) - 1, is

```
hp "prgm lbl .f sq 1 - * 1 - rtn prgm 1 2 solve .f =" -> 1.324718
```

The value it leaves must be real (`solve .f ??? needs a real value` if not).
A function may use the memories, and anything else a program can do except
`stop`. It may itself use `solve` and `integ`, as a double integral does, to
eight deep (`nested too deep` beyond that).

`solve` is also a step of a program. This one gives the square root of x by
solving t^2 - x = 0 for t between 0 and x + 1:

```
hp "prgm lbl .f sq rc0 - rtn lbl .root st0 drop 0 rc0 1 + solve .f rtn prgm 9 .root =" -> 3
```

When a `solve` step fails the program stops at it, as at any step that
fails. The function of a `solve` may itself use `solve` or `integ`.

### Integrating
<!-- topics: integrating integ integral integrals integrate -->

`integ .name` finds the integral of a function between two limits. The
function is written as for [`solve`](#solving); the lower limit goes in y and
the upper in x.

```
hp "radians prgm lbl .f sin rtn prgm 0 pi integ .f =" -> 2
hp "prgm lbl .f 1/ rtn prgm 1 e integ .f =" -> 1
```

`integ` takes the limits away and leaves the integral in x and an estimate
of its error in y. With the limits the other way round the integral changes
sign.

The integral is taken to about ten significant digits, whatever the display
shows. The function is sampled at more and more places until two successive
answers agree that closely; a smooth function takes a few dozen runs. It is
never run at a limit itself, so a function that cannot be worked out there
can still be integrated, as the square root of x can from 0, where its slope
is infinite:

```
hp "prgm lbl .f sqrt rtn prgm 0 1 integ .f =" -> 0.666667
```

If the answers still disagree after 65535 samples, `integ` gives up and
leaves the stack as it was:

```
$ hp
0
:: prgm lbl .f 1/ rtn prgm
0
:: 0 1 integ .f
integ .f ??? did not converge
1
:: q
```

A corner or a jump inside the range slows `integ` down in the same way. Put
one at a limit instead, by integrating each side of it and adding.

The function of an `integ` may use `integ` again, which gives a double
integral, but every sample of the outer one is then a whole integral of the
inner.

### Editing
<!-- topics: editing edit at del sst bst insert delete -->

While recording, hp keeps a place in the program, the **pointer**. A new
step goes in after the step at the pointer, and the pointer moves on to it.
`prgm` always starts with the pointer at the last step, which is why plain
recording adds to the end.

| Command | Effect |
|---|---|
| `at` n | pointer to step n; `at 0` is before the first step |
| `at .name` | pointer to `lbl .name` |
| `sst` | pointer on one step |
| `bst` | pointer back one step |
| `del` | delete the step at the pointer; the pointer moves back one |

These are never recorded. hp shows the step at the pointer, and `list`
marks it with `>`:

```
$ hp
0
:: prgm lbl .a 1 + rtn prgm
0
:: prgm at 2
prgm 002 1
:: del 5
prgm 002 5
:: list
 001 lbl .a
>002 5
 003 +
 004 rtn
prgm 002 5
:: prgm
0
:: 3 .a
8
:: q
```

After `at`, a number is a step number and a label has its dot.
A program that has been changed starts again from the top:
`cont` does not carry on from where it had stopped.

### When a program stops
<!-- topics: stops errors stopped limit -->

A step that fails is reported as it would be when typed, and the program
stops there:

```
$ hp
0
:: prgm lbl .half 2 / rtn prgm
0
:: cl .half
/ ??? needs 2 operands
stopped at step 003 /
2
:: q
```

`cont` tries the same step again, so the stack can be put right first; `rtn`
abandons the run. To put the program right instead, `prgm at 3` goes to the
step. A program that goes round for ever is stopped after ten
million steps, with `run ??? step limit`.

At a terminal or in the window there is no need to wait for that: any line
typed while a program runs stops it before its next step, with the same
`stopped at step` report, and the line is then obeyed as usual. `stop` is the
line to type when nothing else is wanted. `cont` carries on from where the
program stopped. Lines that hp reads from a script or a pipe do not stop a
program, because they are all there from the start.

A `solve` or an `integ` is stopped in the same way. It is one step, so it is
abandoned: the stack is put back as it was before it, and the program stands
at the `solve` or `integ` step, which `cont` starts again. Typed rather than
run from a program, it reports `stopped in solve .f`. The same is done when a
step of the function fails: the failure is reported, the stack is put back,
and the program stops at the `solve` or `integ` step.

## Decimal comma
<!-- topics: comma decimal point -->

For those who write 2,5 for two and a half. `comma` switches to the decimal
comma and `point` back; the `-comma` option starts in comma mode. Nothing
depends on the computer's language settings.

In comma mode the decimal mark is `,` on input and output: a complex number
is `1,5+2i`. The separator inside the pair `(re;im)` and statistics pairs is
`;`.

```
hp -comma "2,5 2 * =" -> 5
hp -comma -c "(1,5;2) 2 * =" -> 3+4i
hp -comma "5,5ft =" -> 1,676400
```

Each mode takes only its own mark: in comma mode `2.5` is an error, not
two and a half (in German 1.000 is a thousand), and in point mode `2,5` is an
error.

## Finance
<!-- topics: finance fin nofin money currency pennies cents rounding -->

Scientific work wants every digit kept and only the display rounded, and
that is what hp does unless told otherwise. Money is different: an amount is
a whole number of pennies, and a total must be the sum of the amounts as
they were shown. Three lots of VAT at 17.5% on 19.99 show the difference:

```
hp "fix2 19.99 17.5 % =" -> 3.50
hp "fix2 19.99 17.5 % 3 * =" -> 10.49
```

Each is shown as 3.50 but is 3.49825, and three of them are 10.49475.

`fin` turns finance mode on and `nofin` turns it off; the `-fin` option
starts in it, and `?` says when it is on. In finance mode:

- `+`, `-`, `*`, `/` and the memory arithmetic (`m`n`+` and the rest) keep
  the 15 decimal digits of their result and drop what lies beyond, so that
  decimal arithmetic gives the decimal answer;
- `mod` counts the whole multiples from the 15 digits of y ÷ x, so a
  remainder that should be nothing is nothing;
- the result of `%` is rounded to the decimal places set by `fix`;
- `S` rounds each value to the decimal places as it adds it to the total;
- whole numbers are shown with the decimal places, as after a `fix` (see
  [Whole numbers](#whole-numbers)).

```
hp "fin fix2 19.99 17.5 % 3 * =" -> 10.50
hp "fin 0.1 0.2 + 0.3 - =" -> 0.000000
hp "fin 0.29 100 * int =" -> 29.000000
hp "0.29 100 * int =" -> 28
hp "fin 0.3 0.1 mod =" -> 0.000000
hp "0.3 0.1 mod =" -> 0.100000
```

A rate is not an amount, so `*` and `/` are not rounded to the decimal
places: at `fix2` a monthly rate of 4.5 ÷ 12 stays 0.375. Where a product or
a quotient is an amount, say so with [rnd](#rnd):

```
hp "fin fix2 4.5 12 / fix6 =" -> 0.375000
hp "fin fix2 100 3 / rnd fix6 =" -> 33.330000
```

Everything else is as it is without the mode: the functions, the matrix
routines, `solve` and `integ` work to full precision. Set the decimal places
before the amounts are made; changing `fix` later does not round again what
is already on the stack or in the total.

## Accuracy
<!-- topics: accuracy precision -->

### Precision
<!-- topics: precision digits -->

hp works in IEEE double precision: about 16 significant decimal digits, for
numbers from about 10⁻³⁰⁸ to 10³⁰⁸. The display rounds to the decimal places
set by `fix`; the full value is kept.

Most decimal fractions have no exact binary form, so a result that should be
0 can be a tiny number instead:

```
hp "0.1 0.2 + 0.3 - =" -> 55.511151E-18
```

[Finance mode](#finance) removes these for sums of money.

### Lost digits
<!-- topics: cancellation lost -->

Subtracting two nearly equal numbers loses the digits they share. With only
16 digits to start with, adding 1 to 10¹⁶ is lost entirely:

```
hp "1e16 1 + 1e16 - =" -> 0
```

The same happens inside functions near their awkward points: `tan` close to
90°, `acos` close to 1, and `W` close to −1/e (see The W function).

The statistics take the mean first and then the spread about it, so data
whose spread is small compared with their size keep their digits:

```
hp "{ 100000001 100000002 100000003 } sx =" -> 1
```

### Complex arithmetic
<!-- topics: complex imaginary -->

Because hp's arithmetic is complex underneath, a real calculation can pick
up a tiny imaginary part, or a tiny real part where the answer is purely
imaginary. Whole-number powers are exact, being done by multiplication;
`ri` swaps the parts, and `verbose` shows that the real part of (1,1)² is
exactly 0:

```
hp -c -v "(1,1) sq ri =" -> x: 2
```

A fractional power goes through the logarithm, and can leave a residue of
about 10⁻¹⁶ where the exact answer has a zero part.

A residue that small is left out of what is shown (see
[How complex numbers are shown](#how-complex-numbers-are-shown)) but is still
in the value; `verbose` shows it.

### Overflow and division by zero
<!-- topics: overflow infinity nan -->

hp never leaves `Infinity` or `NaN` on the stack or in a memory. A command whose result is
too large for double precision, or is not defined (`0 ln`), is refused as
`??? out of range`, and the stack is left as it was. A number typed that is
too large is not accepted either (`1e400 ???`). 170! is the largest
factorial that fits. Division by zero is an error of its own
(`/ ??? division by zero`), again leaving the stack as it was. The memory
commands (`m1*`, `m1/`) refuse in the same way and leave the memory alone.

After the message x is what it was before the command:

```
hp "fix0 1e308 10 * =" -> 10
hp "fix0 171 ! =" -> 171
```

### The W function
<!-- topics: lambertw w -->

Each root of `W` is found inside an interval known to hold it, by Halley's
iteration with the interval halved whenever a step would leave it, so an
answer is always reached: from 10⁻³⁰⁰ to the largest number, and on both
branches. The result is good to the last digit or two of double precision,
except close to −1/e. There the two roots run together, as −1 ± √(2(e·x + 1)),
and a change in the last digit of x moves them a great deal: at
x = −0.36787944 the roots −0.99992 and −1.00008 are only as good as the
eight digits typed.

```
hp "1e300 W =" -> 684.247209
hp "1e-10 W =" -> 100.000000E-12
```

## Running hp
<!-- topics: running cli commandline options -->

### Expressions
<!-- topics: expressions arguments args -->

`hp "expression ="` works out the expression and prints the result. Each
argument is one line; the stack is printed after each.

```
hp "2 3 +" "4 * =" -> 20
```

Without `=` at the end, hp goes on to read lines from the keyboard.

### Interactive use
<!-- topics: interactive keyboard stdin -->

Run without an expression, hp prints the stack and a `::` prompt, and
applies each line typed. It can also read commands from a pipe or a file.
Unit conversions typed on a line of their own confirm themselves. A line,
or an expression given as an argument, can be any length, and a tab
separates as a space does. If the input cannot be read, hp ends.

The mode commands can also be typed in capitals: `DEGREES`, `RADIANS`,
`COMPLEX`, `REAL`, `VERBOSE`, `TERSE`, and `DEG`, `RAD`, `XY`, `CLX`, `CL`,
`CLA`.

### Options
<!-- topics: options flags -->

| Option | Effect |
|---|---|
| `-c` | start in complex mode |
| `-v` | start in verbose mode |
| `-comma` | start in decimal-comma mode |
| `-fin` | start in finance mode |
| `-np` | no prompt (for scripts and pipes) |
| `-w` | for the window: see below |
| `-d` | show each token as it is applied, for debugging |
| `-h`, `--help` | print the help summary and stop |
| `-V`, `--version` | print the build stamp and stop |

Options take effect where they appear, so put them before the expression.
Anything else that starts with `-` is taken as part of the expression.

`-w` is how the window runs hp. A line sent while a program runs stops it
and `pse` pauses, as at a terminal, even though hp is on a pipe. hp also
sends the program listing whenever the program, the edit pointer or the
stopped step has changed: `@begin rec` while recording or `@begin run`
otherwise, then each step as `list` shows it after an `@`, with `>` on the
marked step, then `@end`.

### Status and help
<!-- topics: status help -->
<!-- commands: ? h help -->

`?` prints the current modes: the angle unit, the decimal places, `ints`
when whole numbers are shown as such, real or complex, `rres` (in real mode)
when a complex result from real values is refused, the decimal mark,
`finance` in finance mode, the metric units for length, mass and volume,
and how many values are on the stack. `help` (or `h`) prints the one-screen
summary.

## The windowed version
<!-- topics: gui window android desktop -->

`hp_tk.tcl` puts a window round hp: a History pane, the Stack, and a line to
type into. Each line typed is handed to hp exactly as in the terminal. The
window runs hp in `verbose` mode, so the stack is always shown in full, and
a complex number shows every part that is not exactly zero: a result the
terminal gives as `-1` can appear as `-1+122.464680E-18i`, the residue of
rounding (see [How complex numbers are shown](#how-complex-numbers-are-shown)).
`terse` has no effect in the window, which always needs the whole stack. The
History pane shows each line and its result, with errors in red.

While there is a program, a Program pane between the History and the Stack
lists it. The highlighted step is the edit pointer while recording, and
otherwise the step a stopped program stands at. While recording, Button-1 on
a step (a tap on Android) moves the edit pointer there, as `at` does.

The Stop button beside the entry line stops a running program; `cont`
carries on. Typing a line while a program runs stops it too.

### Desktop
<!-- topics: desktop linux windows -->

Run `wish hp_tk.tcl`. Options for hp go after `--`, for example
`wish hp_tk.tcl -- -comma -c`, because `wish` takes the options before it for
itself.

On Windows the windowed version is the single file `hpcalc.exe`, which holds
hp, the window and this manual; no Tcl installation is needed. Run it from
the Start menu or a shortcut, or as `hpcalc.exe -- -comma` with options. It
copies `hp.exe` to a `hpcalc-` folder in the temporary directory and runs it
from there.

### Android
<!-- topics: android phone tablet -->

The Android app is the same window. It works in full screen or as a pop-up
window. There is no command line, so type `comma` or `complex` to change mode.

### This manual
<!-- topics: manual help -->

The `?` button beside the input line opens the contents, and so does typing
`??`. A `?` on its own still goes to hp and shows the status.

`?` with a name opens the section for it. The name can be:

- a command, typed as you would type it to hp: `?sin`, `?||`, `?fix2`,
  `?m3+`;
- a section's name, wherever it is in the manual: `?units`, `?polar`,
  `?eigenvalues`;
- a path of names from the top, with `-` between levels: any start of a
  name will do, as long as it means one section.

```
?sin
?||
?units
?functions-trig-tan
?func-tr-ta
```

`??` with one or more words searches the text of the whole manual, and
lists every section that has them all, each with the line they were found
in. Capitals do not matter, and a word is found inside a longer one.

```
??decimal places
??eigen
```

A name that fits more than one section gives a list to choose from, and a
name that is no command or section is searched for, as `??` would.

Across the top of the manual are Contents, A− and A+ for smaller and
larger text, and a Find box that searches the page on show. Each section
starts with links to the contents, the section above it and the ones
before and after, and the grey `?name` beside a heading is what to type to
come straight back to it. The contents page ends with a link to the whole
manual on one page, its sections folded.

On the desktop the manual has its own window. On Android it takes over the
screen until you press Back.
