# hp
## Command-line calculator

This is an *rpn* calculator with a maximum stack size of 5. It has full support for real and complex numbers
(typed and shown as `1+2i` or `2∠30`)
and will calculate summary statistics for a set of reals or real pairs. Spaces are important since they are used
to distinguish tokens.

It also has matrices (arithmetic, determinant, inverse, singular values, rank and null space, eigenvalues,
and functions of a matrix such as `exp`, `ln`, `sqrt` and the trigonometric functions), keystroke programs
with labels, tests and loops, and `solve` and `integ` over a program. The full manual is
[MANUAL.md](MANUAL.md); in the hp window, `?name` opens the manual's section on a command or a
topic, and `??words` searches it.

## Building

The code is modern Fortran (submodules, type-bound procedures) and needs a
recent compiler. It is built and tested
with:

| Compiler | Version tested | Notes |
|---|---|---|
| Intel *ifx* | 2026.1.0 | the reference build, Linux |
| *gfortran* | 16.1.0 | Linux |
| LLVM *flang* | 23.0.0git | Linux |
| LLVM *flang* | 21.1.8 | Android (Termux, aarch64) |
| AMD *aof* | 21.1.8 (AOCC 6.0.0) | Linux |
| MinGW-w64 *gfortran* | 15.2.1 | Windows 64-bit, cross-compiled on Linux, tested under wine |

*nagfor* was reported to build an earlier version (thanks to
https://github.com/nncarlson); it has not been tested since.

It depends on the forward-mode automatic-differentiation library
[autodiff](https://github.com/sgeard/autodiff), which both builds fetch for
themselves (release v1.0.0; `git` is needed): *fpm* as a declared dependency,
*make* by cloning it into `./autodiff` on first use (`make distclean` removes
it). To build *make* against a checkout of your own instead, pass
`ADIFF_DIR=<path>`.

With GNU make (4.3 or later) and `tclsh`, which generates the compiler options
and the module dependencies (`tf_bld.tcl` writes `depends.mk`) and runs the
tests:

```bash
make                  # ifx
make F=<compiler>     # flang, gfortran, lfortran, aof, ifx
make check            # unit tests, the functional tests and every example in MANUAL.md
make tktest           # tests for the Tk front-end and the manual viewer
make fuzz             # random sessions, looking for a crash or a hang (not part of check)
```

The modules are in `src/`, the program in `app/` and the test programs in
`test/`. `src/` also holds `clib` and `linalg` (singular values, eigenvalues,
the matrix exponential), which hp shares with other projects: `src/clib.f90`
and `src/linalg*` are copies of a shared library, kept here so that hp builds
on its own. The `linalg_*_body.inc` files are routine bodies, each included
(Fortran `include`) into both the `real(real64)` and the `complex(real64)`
version of a routine, which differ only in their declarations.

For Windows, `make windows` cross-compiles a standalone 64-bit `hp.exe` on
Linux with MinGW-w64 *gfortran* (tested with 15.2), and `make wintest` runs
the unit and functional tests against it under wine in a podman container.
It has not yet been tried on a real Windows machine. In a Windows console,
`°C` displays correctly only after `chcp 65001`; `degF` can be typed for `°F`.

`hp_tk.tcl` is a Tk front-end with History, Stack and Program panes and a
manual viewer (`wish hp_tk.tcl`, or `wish hp_tk.tcl -- -comma` to pass
options to hp).

## Help and examples

`hp -h` lists the options and every command; [MANUAL.md](MANUAL.md) explains
them. In the hp window `?name` opens the section on a command or a topic
(`?solve`, `?ev`, `?||`) and `??words` searches the text.

```
hp "fix2 18 2 - 8 2 / * ="                              -> 64.00
hp "-4 sqrt ="                                          -> 2i
hp "3+4i sqrt ="                                        -> 2+i
hp -c "radians 1∠pi_over_2 ^ * degrees ="               -> 1∠180
hp "prgm lbl .f sq 2 - rtn prgm 1 2 solve .f ="         -> 1.414214
hp "radians prgm lbl .f sin rtn prgm 0 pi integ .f ="   -> 2
hp "fix4 [[4 1][2 3]] ev ="                             -> [ [5.0000] [2.0000] ]
hp "fix4 [[1 2][2 4]] null ="                           -> [ [0.8944] [-0.4472] ]
hp "fix4 [[0 1][-1 0]] exp ="                           -> [ [0.5403 0.8415] [-0.8415 0.5403] ]
hp "[[0 1][-4 0]] ev ="                                 -> [ [2i] [-2i] ]
```

## Licence

hp is released under the MIT licence: see [LICENSE](LICENSE).

## Imperial units

A small fixed set of imperial units converts to metric: a quantity pushes its
metric value, and a bare unit name converts the number in x.

```
hp "5'11\" ="                 -> 1.803400      (metres)
hp "7st5lb ="                 -> 46.720014     (kilograms)
hp "98.6°F ="                 -> 37            (Celsius; degF also works)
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
hp -comma "2,5 3 * ="             -> 7,500000
hp -comma "1,5+2i 3 * ="          -> 4,500000+6i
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

