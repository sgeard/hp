.PHONY: all clean veryclean distclean utest ftest doctest check depcheck help windows wintest tktest fuzz
.SUFFIXES:
.DEFAULT_GOAL := all

F_EXTRA_GF  := --check=all -frealloc-lhs -Wno-unused-dummy-argument -Wno-unused-value

# --- Compiler selection: default ifx (release), validated ------------------
F ?= ifx
VALID_F := gfortran ifx lfortran flang aof
ifeq ($(filter $(F),$(VALID_F)),)
  $(error Unknown Fortran compiler 'F=$(F)' -- choose one of: $(VALID_F))
endif

# Canonical compiler options, generated into foptions_$(F).mk by generate_fopts.tcl
OPTIONS_FNAME := foptions_$(F).mk
$(OPTIONS_FNAME): generate_fopts.tcl
	tclsh generate_fopts.tcl $(F) $(OPTIONS_FNAME)

ifndef WIN
-include $(OPTIONS_FNAME)
endif

# The calculator works in non-stop arithmetic: a command may make an Infinity
# or a NaN, which is then refused and the stack put back (apply_calc). A
# program that traps on them (gfortran's debug options) ends at 0 ln instead,
# so hp's own objects are never built to trap.
F_BUILD := $(filter-out -ffpe-trap=%,$(F_BUILD))

all: $(OPTIONS_FNAME) hp$(EXT) utest_numerical$(EXT) utest_program$(EXT) utest_solve$(EXT) utest_matrix$(EXT)

# The autodiff library (forward-mode AD) is a separate repository. A
# checkout given as ADIFF_DIR=<path>, or found at ../../autodiff-git, is used
# as it is; otherwise the release hp is built against (ADIFF_TAG) is cloned
# into ./autodiff on first use, and distclean removes that clone. fpm.toml
# names the same tag. clib (libc wrappers) and linalg (the singular values
# behind sv, svd, rank, cond and pinv, the eigenvalues behind ev and eig) are
# vendored into src/ and built as hp's own modules.
ADIFF_URL   := https://github.com/sgeard/autodiff.git
ADIFF_TAG   := v1.1.0
ADIFF_CLONE := autodiff
ADIFF_DIR   ?= $(firstword $(wildcard ../../autodiff-git) $(ADIFF_CLONE))

# init + fetch rather than `clone --branch`: a shallow clone of an annotated
# tag warns "is not a commit" (git 2.52), the tag fetch does not.
$(ADIFF_CLONE)/Makefile:
	git -c init.defaultBranch=main init -q $(ADIFF_CLONE)
	git -C $(ADIFF_CLONE) fetch -q --depth 1 $(ADIFF_URL) tag $(ADIFF_TAG)
	git -C $(ADIFF_CLONE) -c advice.detachedHead=false checkout -q $(ADIFF_TAG)

ifndef WIN
FCMD := $(F)

# The sibling library is always asked whether it is up to date (a no-op
# when it is). The empty recipe on the library files makes make re-check
# their timestamps afterwards, so hp rebuilds only what a real change needs.
ADIFF_LIB := avd

idir    := $(ADIFF_DIR)/$(ODIR)
AVD_LIB := $(idir)/lib$(ADIFF_LIB).a
AVD_MOD := $(idir)/avd.mod
AVD_SOLVE_MOD := $(idir)/avd_solve.mod

.PHONY: avd_lib
avd_lib: | $(ADIFF_DIR)/Makefile
	$(MAKE) -C $(ADIFF_DIR) F=$(F) $(if $(debug),debug=1)
$(AVD_LIB) $(AVD_MOD) $(AVD_SOLVE_MOD): avd_lib ;
# Before any object of hp: a fresh clone has no autodiff directory yet, and
# gfortran warns of an include directory that does not exist.
$(ODIR): | $(AVD_LIB)

F_OPTS  := $(F_BASE) $(F_BUILD) $(MOD_OPTS) -I$(idir)
LFLAGS  := $(F_LOPTS) -L$(idir) -l$(ADIFF_LIB)
HP_LFLAGS := $(LFLAGS)

else
# --- Windows cross-build (MinGW-w64, 64-bit), the sub-make of `windows` ---
# autodiff's Makefile knows no cross compiler, so its four sources are
# compiled here into $(ODIR) beside hp's own objects; depends.mk orders the
# rest as usual.
# -static gives a self-contained .exe (no libgfortran DLLs). Under -static
# libgfortran's runtime pulls a fortify symbol from libssp, which gfortran's
# trailing runtime libraries come too late to resolve: -u forces it in.
# hp.exe carries hp_utf8.manifest (UTF-8 code page): without it Windows
# passes command-line arguments in the ANSI code page and 98.6°F is misread.
FCMD     := x86_64-w64-mingw32-gfortran
WIN_RC   := x86_64-w64-mingw32-windres
ODIR     := obj_mingw64
EXT      := .exe
# gfortran's preprocessor does not predefine _WIN32 for Fortran sources;
# hp_sys_sm.f90 chooses the Windows calls by it.
F_OPTS   := -cpp -D_WIN32 -Wall -O2 $(F_EXTRA_GF) -J$(ODIR) -I$(ODIR)
# The autodiff objects stand in for its archive
AVD_LIB  := $(ODIR)/avd.o $(ODIR)/avd_sm.o $(ODIR)/avd_solve.o $(ODIR)/avd_solve_sm.o
AVD_MOD  := $(ODIR)/avd.mod
AVD_SOLVE_MOD := $(ODIR)/avd_solve.mod
LFLAGS    := $(AVD_LIB) -static -Wl,-u,__strcpy_chk -lssp
HP_LFLAGS := $(ODIR)/hp_utf8.res.o $(LFLAGS)

$(ODIR)/hp_utf8.res.o: hp_utf8.rc hp_utf8.manifest | $(ODIR)
	$(WIN_RC) $< -o $@
hp$(EXT): $(ODIR)/hp_utf8.res.o
$(ADIFF_DIR)/src/avd.f90 $(ADIFF_DIR)/src/avd_sm.f90 $(ADIFF_DIR)/src/avd_solve.f90 $(ADIFF_DIR)/src/avd_solve_sm.f90: | $(ADIFF_DIR)/Makefile
$(ODIR)/avd.o: $(ADIFF_DIR)/src/avd.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<
$(ODIR)/avd_sm.o: $(ADIFF_DIR)/src/avd_sm.f90 $(ODIR)/avd.o
	$(FCMD) -c $(F_OPTS) -o $@ $<
$(ODIR)/avd_solve.o: $(ADIFF_DIR)/src/avd_solve.f90 $(ODIR)/avd.o
	$(FCMD) -c $(F_OPTS) -o $@ $<
$(ODIR)/avd_solve_sm.o: $(ADIFF_DIR)/src/avd_solve_sm.f90 $(ODIR)/avd_solve.o
	$(FCMD) -c $(F_OPTS) -o $@ $<
$(AVD_MOD): $(ODIR)/avd.o ;
$(AVD_SOLVE_MOD): $(ODIR)/avd_solve.o ;
endif

# --- Module dependencies: depends.mk, written by tf_bld.tcl ---
# Modules live in src/, the program in app/, the test programs in test/
# (the fpm layout); tf_bld.tcl sits beside this makefile.
TF_BLD     ?= tf_bld.tcl
TF_ENTRIES := hp=app/main.f90 utest_numerical=test/utest_numerical.f90 utest_program=test/utest_program.f90 utest_solve=test/utest_solve.f90 utest_matrix=test/utest_matrix.f90
TF_SRCS    := $(wildcard src/*.f90 app/*.f90 test/*.f90)
# A source using the sibling's module depends on that module's .mod
TF_EXT_avd  := $(AVD_MOD)
TF_EXT_avd_solve := $(AVD_SOLVE_MOD)

ifeq ($(filter clean veryclean distclean help depcheck,$(MAKECMDGOALS)),)
include depends.mk
endif

# The Makefile names the sources; each TF_EXT_m hook declares a sibling's module
TF_ARGS = $(TF_SRCS) $(addprefix -entry ,$(TF_ENTRIES)) \
    $(addprefix -ext ,$(patsubst TF_EXT_%,%,$(filter TF_EXT_%,$(.VARIABLES))))

# After the include: TF_SOURCES (every file the last scan read) comes from it
depends.mk: $(TF_BLD) GNUmakefile $(TF_SRCS) $(TF_SOURCES)
	tclsh $(TF_BLD) -o $@ $(TF_ARGS)

# The same scan with warnings as errors: a forgotten source or an
# unimplemented separate procedure fails here, not at the link
depcheck:
	tclsh $(TF_BLD) -Werror -o depends.mk $(TF_ARGS)


# --- Compilation: one pattern rule; depends.mk supplies the prerequisites ---
$(ODIR)/%.o: %.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

# --- Targets ---

utest: utest_numerical$(EXT) utest_program$(EXT) utest_solve$(EXT) utest_matrix$(EXT)
	./utest_numerical$(EXT)
	./utest_program$(EXT)
	./utest_solve$(EXT)
	./utest_matrix$(EXT)

utest_solve$(EXT): $(utest_solve_OBJS)
	$(FCMD) $(F_OPTS) -o $@ $(utest_solve_OBJS) $(LFLAGS)

utest_matrix$(EXT): $(utest_matrix_OBJS)
	$(FCMD) $(F_OPTS) -o $@ $(utest_matrix_OBJS) $(LFLAGS)

utest_program$(EXT): $(utest_program_OBJS) $(AVD_LIB)
	$(FCMD) $(F_OPTS) -o $@ $(utest_program_OBJS) $(LFLAGS)

utest_numerical$(EXT): $(utest_numerical_OBJS) $(AVD_LIB)
	$(FCMD) $(F_OPTS) -o $@ $(utest_numerical_OBJS) $(LFLAGS)

hp$(EXT): $(hp_OBJS) $(AVD_LIB)
	$(FCMD) $(F_OPTS) -o $@ $(hp_OBJS) $(HP_LFLAGS)

$(ODIR):
	mkdir -p $@

# FAILS=1: the functional suite reports only its failures and the totals
FAILS_OPT := $(if $(FAILS),-fails)

ftest: hp$(EXT)
	@tclsh test_hp.tcl $(FAILS_OPT) ./hp$(EXT)

# MANUAL.md: its structure, and every example in it run through hp
doctest: hp$(EXT)
	@tclsh test_manual.tcl ./hp$(EXT)

check: depcheck utest ftest doctest

tktest: hp$(EXT)
	@tclsh test_mdview.tcl
	@HP_EXE=./hp$(EXT) tclsh test_hp_tk.tcl

# Random sessions, looking for a crash, a hang or an Infinity on the stack
# (fuzz.tcl). Not part of check: it types something new each time, unless
# FUZZ_SEED is given. FUZZ_N sessions; failures are kept in fuzz-failures/.
FUZZ_N ?= 20000
fuzz: hp$(EXT)
	@tclsh fuzz.tcl -n $(FUZZ_N) $(if $(FUZZ_SEED),-seed $(FUZZ_SEED)) -keep fuzz-failures ./hp$(EXT)

# --- Windows -----------------------------------------------------------------
# `make windows` cross-compiles hp.exe and the unit tests (standalone,
# 64-bit) for copying to a Windows machine; `make wintest` runs the unit
# tests and the functional suite against them under wine, in one podman
# container that mounts this directory at its own path. test_hp.tcl takes
# the command that runs hp, so it drives `podman exec ... wine hp.exe`
# exactly as it drives ./hp natively.
#   WINE_PODMAN  the podman command, with any global options a host needs
#   WINE_RUN     extra `podman run` options
#   WINE_IMAGE   an image with wine on its PATH
# Where rootless overlay storage does not work (this host):
#   make wintest WINE_PODMAN='podman --storage-driver vfs --root DIR' \
#                WINE_RUN='--runtime crun'
WINE_PODMAN ?= podman
WINE_RUN    ?=
WINE_IMAGE  ?= docker.io/tobix/wine:stable
WINE_CTR    := hp_wintest
WINE_EXEC    = $(WINE_PODMAN) exec -i $(WINE_CTR) wine

windows:
	$(MAKE) WIN=1 hp.exe utest_numerical.exe utest_program.exe utest_solve.exe utest_matrix.exe
	@echo "Built standalone Windows 64-bit hp.exe, utest_numerical.exe, utest_program.exe, utest_solve.exe and utest_matrix.exe (run on Windows, or 'make wintest')"

wintest: windows
	@$(WINE_PODMAN) rm -f $(WINE_CTR) > /dev/null 2>&1; \
	$(WINE_PODMAN) run -d --name $(WINE_CTR) $(WINE_RUN) \
	    -e LC_ALL=C.UTF-8 -e WINEDEBUG=-all -e WINEDLLOVERRIDES="mscoree,mshtml=" -e XDG_RUNTIME_DIR=/tmp \
	    -v $(CURDIR):$(CURDIR):Z -w $(CURDIR) $(WINE_IMAGE) sleep infinity > /dev/null || exit 1; \
	trap '$(WINE_PODMAN) rm -f $(WINE_CTR) > /dev/null 2>&1' EXIT; \
	rc=0; \
	echo "==> utest_numerical.exe"; $(WINE_EXEC) utest_numerical.exe || rc=1; \
	echo "==> utest_program.exe"; $(WINE_EXEC) utest_program.exe || rc=1; \
	echo "==> utest_solve.exe"; $(WINE_EXEC) utest_solve.exe || rc=1; \
	echo "==> utest_matrix.exe"; $(WINE_EXEC) utest_matrix.exe || rc=1; \
	echo "==> test_hp.tcl"; tclsh test_hp.tcl $(FAILS_OPT) $(WINE_EXEC) hp.exe || rc=1; \
	echo "==> test_manual.tcl"; tclsh test_manual.tcl $(WINE_EXEC) hp.exe || rc=1; \
	exit $$rc

clean:
	@rm -vf $(ODIR)/*.o $(ODIR)/*.mod $(ODIR)/*.smod *~ hp$(EXT) utest_numerical$(EXT) utest_program$(EXT) utest_solve$(EXT) utest_matrix$(EXT) $(OPTIONS_FNAME)

veryclean: clean
	@rm -vfr $(ODIR)

distclean:
	@rm -vrf obj_* *~ *.mod *.smod foptions_*.mk depends.mk hp hp_d $(foreach t,numerical program solve matrix,utest_$(t) utest_$(t)_d) *.exe fuzz-failures
	@rm -rf $(ADIFF_CLONE)

help:
	@echo "Targets : utest, ftest, doctest, check (depcheck utest ftest doctest), depcheck, tktest, fuzz (FUZZ_N=20000 FUZZ_SEED=), hp$(EXT), clean, veryclean, distclean"
	@echo "          windows (hp.exe, MinGW-w64), wintest (its tests under wine in podman)"
	@echo "Options : F=gfortran|ifx|lfortran|flang|aof (default ifx)  debug=1  FAILS=1 (ftest/wintest: failures only)"
	@echo "TF_ENTRIES = $(TF_ENTRIES)"
	@echo "ODIR    = $(ODIR)"
	@echo "F_OPTS  = $(F_OPTS)"
	@echo "ADIFF_DIR  = $(ADIFF_DIR)  - location of autodiff (else $(ADIFF_TAG) is cloned into $(ADIFF_CLONE))"
