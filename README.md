# hp
## Command-line calculator

This is an *rpn* calclulator with a maximum stack size of 5. It has full support for real and complex numbers
and will calculate summary statistics for a set of reals of real pairs. Spaces are important since they are used
to distinguish tokens.

## Building

The code is modern Fortran (submodules, parameterised derived types where the
compiler supports them) and needs a recent compiler. It is built and tested
with:

| Compiler | Version tested | Notes |
|---|---|---|
| Intel *ifx* | 2026.1 | the reference build |
| *gfortran* | 16.1 | |
| LLVM *flang* | 23 | also flang 21 on Android (Termux, aarch64) |

*nagfor* was reported to build an earlier version (thanks to
https://github.com/nncarlson); it has not been tested since.

It depends on the forward-mode automatic-differentiation library
[autodiff](https://github.com/sgeard/autodiff). Both builds expect it checked
out as `autodiff-git` two directories above this one (`../../autodiff-git`);
for *make* that can be changed with `ADIFF_DIR=<path>`.

With GNU make (4.3 or later) and `tclsh`, which generates the compiler options
and runs the tests:

```bash
make                  # ifx
make F=gfortran       # or F=flang
make check            # unit tests and the functional tests
make tktest           # tests for the Tk front-end's exe handling
```

For Windows, `make windows` cross-compiles a standalone 64-bit `hp.exe` on
Linux with MinGW-w64 *gfortran* (tested with 15.2), and `make wintest` runs
the unit and functional tests against it under wine in a podman container.
It has not yet been tried on a real Windows machine. In a Windows console,
`°C` displays correctly only after `chcp 65001`; `degF` can be typed for `°F`.

`hp_tk.tcl` is a small Tk front-end (`wish hp_tk.tcl`, or
`wish hp_tk.tcl -- -comma` to pass options to hp).

## Basic help

```
hp -h

Command Calculator
==================

Introduction
------------

This is a command-line calculator. It supports both real and complex modes, as well
as degrees/radians selection and precision control. It can be run interactively or as an
expression parser.

-------------------------------------------------------------------------------

Command line options
       -c : start in complex mode
       -v : start in verbose mode (the stack is shown after every action)
      -np : do not display a prompt
   -comma : start in decimal-comma mode
       -d : display actions, useful for debugging

-------------------------------------------------------------------------------

Operators : + - * / ^ ^/x ^x ^2 ^/2 ^3 ^/3 ^*2 ^*10 || ! %
Constants : pi e g G c two_pi pi_over_2
Functions : sin cos tan asin acos atan sinh cosh tanh log2 log lg len sq sqrt cb cbrt
            sec csc cot asec acsc acot sech csch coth asech acsch acoth
            (cosec acosec cosech acosech are aliases for the csc forms)
            alog2 alog alog10 gamma ncr npr rem int nint
            W (LambertW function) if -1/e < x < 0 W0 is placed in the x and W-1 in y
 Controls : fix[0-9] clx cl cla ss
    Modes : real complex verbose terse degrees radians point comma
            (complex mode trig always uses radians)
            (comma mode: 2,5  (1,5;2)  { 1,5;2 3;4 } and the same on output)
 Memories : n=0...9  st<n> sw<n> rc<n> cl<n> m<n>+ m<n>- m<n>* m<n>/ msh
  Complex : ri _ || to_pol to_cart
  Actions : 1/ -- R r ? > < split drop
    Units : in " ft ' yd mi oz lb st floz pt gal acre degF °F
            imperial -> m kg L ha °C, e.g. 5'11" 7st5lb 98.6°F or 72 in
    Stats : { x1 x2 ... } { x1,y1 x2,y2 ... }
            n ux sx mx lqx uqx uy sy my lqy uqy a b cov corr
    Quits : = q

-------------------------------------------------------------------------------

Examples
--------
    hp "fix2 18 2 - 8 2 / * ="                    -> 64.00
    hp "2 -- complex sqrt ="                      -> (0.000000,-1.414214)
    hp -c "radians (1,pi_over_2)p ^ * degrees ="  -> (1.000000,180.000000) p
```

## Imperial units

A small fixed set of imperial units converts to metric: a quantity pushes its
metric value, and a bare unit name converts the number in x.

```
hp "5'11\" ="                 -> 1.803400      (metres)
hp "7st5lb ="                 -> 46.720014     (kilograms)
hp "98.6°F ="                 -> 37.000000     (Celsius; degF also works)
hp "72 in ="                  -> 1.828800
hp "14st 5'10\" ^2 / ="       -> 28.122783     (a BMI)
```

The stack holds plain numbers, so in interactive use each conversion prints a
line saying what it did, e.g. `5'11" = 1.803400 m`. A quantity must use one
kind of unit (`5ft3lb ??? mixed units`).

## Decimal comma

`hp -comma`, or the commands `comma` and `point`, switch the decimal mark. In
comma mode `,` is the decimal mark and `;` separates the parts of a complex
number and of a statistics pair, on input and output:

```
hp -comma "2,5 2 * ="             -> 5,000000
hp -comma -c "(1,5;2) 2 * ="      -> (3,000000;4,000000)
hp -comma "{ 1,5;2 3;4 } cov ="
```

The locale is never consulted: point is the default everywhere. A number that
is not well formed is an error rather than a guess, so `1/2`, `2*3` and `1+2`
(no spaces) all report `???`.

## Build and Test with FPM

   
   To build with fpm(1) 
   ( as described at [Fortran Package Manager](https://github.com/fortran-lang/fpm) )
   enter:

   ```bash
        git clone https://github.com/sgeard/hp.git
        cd hp
        fpm test --compiler ifx
        fpm run --compiler ifx
        
        # or using the response file (saves writing --compiler ifx everywhere)
        fpm @build
        fpm @test
        fpm @run
   ```

   or just list it as a dependency in your fpm.toml project file.

```toml
        [dependencies]
        hp        = { git = "https://github.com/sgeard/hp.git" }
```

