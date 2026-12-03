.PHONY: all clean veryclean distclean utest ftest tktest check help windows wintest
.SUFFIXES:
.DEFAULT_GOAL := all

F_EXTRA_GF  := --check=all -frealloc-lhs -Wno-unused-dummy-argument -Wno-unused-value

# --- Compiler selection: default ifx (release), validated ------------------
F ?= ifx
VALID_F := gfortran ifx lfortran flang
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

# gfortran/flang mishandle LEN-parameterised module variables (a module-scope
# stack_t(5) yields a 0-sized component), so they use the fixed-size (non-PDT)
# implementation; PDT stays the ifx/lfortran path. rpn_stack.f90 self-selects
# this from the compiler's own predefined macro, so no -DNO_PDT is needed here
# -- this also makes the fpm build correct for every compiler.

all: $(OPTIONS_FNAME) hp$(EXT) utest_numerical$(EXT)

# External autodiff library (forward-mode AD)
ADIFF_DIR := ../../autodiff-git

ifndef WIN
FCMD    := $(F)
WIN_RES :=
ADIFF_LIB := avd

idir    := $(ADIFF_DIR)/$(ODIR)
AVD_LIB := $(idir)/lib$(ADIFF_LIB).a
AVD_MOD := $(idir)/avd.mod

# Build the autodiff library if needed
$(AVD_LIB) $(AVD_MOD):
	$(MAKE) -C $(ADIFF_DIR) F=$(F) $(if $(debug),debug=1)

F_OPTS  := $(F_BASE) $(F_BUILD) $(MOD_OPTS) -I$(idir)
LFLAGS  := $(F_LOPTS) -L$(idir) -l$(ADIFF_LIB)

else
# --- Windows cross-build (MinGW-w64, 64-bit), the sub-make of `windows` ---
# autodiff's Makefile knows no cross compiler, so its two sources are compiled
# here into $(ODIR) beside hp's own objects, and stand in for libavd.a.
# -static gives a self-contained .exe (no libgfortran DLLs). Under -static
# libgfortran's runtime pulls a fortify symbol from libssp, which gfortran's
# trailing runtime libraries come too late to resolve: -u forces it in.
# rpn_stack.f90 picks the non-PDT stack from __GFORTRAN__, as natively.
# hp.exe carries hp_utf8.manifest (UTF-8 code page): without it Windows
# passes command-line arguments in the ANSI code page and 98.6°F is misread.
FCMD    := x86_64-w64-mingw32-gfortran
WIN_RC  := x86_64-w64-mingw32-windres
ODIR    := obj_mingw64
EXT     := .exe
F_OPTS  := -cpp -Wall -O2 $(F_EXTRA_GF) -J$(ODIR) -I$(ODIR)
AVD_LIB := $(ODIR)/avd.o $(ODIR)/avd_sm.o
AVD_MOD := $(ODIR)/avd.mod
WIN_RES := $(ODIR)/hp_utf8.res.o
LFLAGS  := $(AVD_LIB) -static -Wl,-u,__strcpy_chk -lssp

$(ODIR)/avd.o $(AVD_MOD) &: $(ADIFF_DIR)/src/avd.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/avd.o $<
	@touch $(AVD_MOD)
$(ODIR)/avd_sm.o: $(ADIFF_DIR)/src/avd_sm.f90 $(AVD_MOD) | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<
$(WIN_RES): hp_utf8.rc hp_utf8.manifest | $(ODIR)
	$(WIN_RC) $< -o $@
endif

# --- Sources (modules live in src/, the program in app/, tests in test/) ---
HP_SRC = numerical.f90 numerical_sm.f90 hp_maths.f90 hp_maths_sm.f90 \
         hp_units.f90 hp_units_sm.f90 \
         linked_list.f90 linked_list_sm.f90 amap.f90 \
         rpn_stack.f90 rpn_stack_sm.f90 \
         calc_state.f90 calc_state_sm.f90 \
         clib.f90

depends.mk: fortran_deps.tcl $(addprefix src/,$(HP_SRC))
	tclsh $< src $@ app/main.f90 test/utest_numerical.f90

-include depends.mk

# --- Compilation rules ---
# Grouped targets (&:, requires Make 4.3+): each module source produces both
# .o and .mod in one compilation. Downstream files depend on .mod (the interface),
# not .o (the implementation), so changing a submodule doesn't cascade unnecessarily.

$(ODIR)/numerical.o $(ODIR)/numerical.mod &: src/numerical.f90 $(AVD_MOD) | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/numerical.o $<
	@touch $(ODIR)/numerical.mod

$(ODIR)/linked_list.o $(ODIR)/linked_list.mod &: src/linked_list.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/linked_list.o $<
	@touch $(ODIR)/linked_list.mod

$(ODIR)/amap.o $(ODIR)/amap.mod &: src/amap.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/amap.o $<
	@touch $(ODIR)/amap.mod

# Pure elementary-maths kernels (no autodiff dependency)
$(ODIR)/hp_maths.o $(ODIR)/hp_maths.mod &: src/hp_maths.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/hp_maths.o $<
	@touch $(ODIR)/hp_maths.mod

# Imperial -> metric units and the number grammar (pure, no dependencies)
$(ODIR)/hp_units.o $(ODIR)/hp_units.mod &: src/hp_units.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/hp_units.o $<
	@touch $(ODIR)/hp_units.mod

# libc wrappers (signal/_exit graceful-exit shim, iso_c_binding only)
$(ODIR)/clib.o $(ODIR)/clib.mod &: src/clib.f90 | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/clib.o $<
	@touch $(ODIR)/clib.mod

# Submodules depend on their parent's .mod (interface), not .o (implementation)
$(ODIR)/numerical_sm.o: src/numerical_sm.f90 $(ODIR)/numerical.mod $(AVD_MOD) | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

$(ODIR)/hp_maths_sm.o: src/hp_maths_sm.f90 $(ODIR)/hp_maths.mod | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

$(ODIR)/hp_units_sm.o: src/hp_units_sm.f90 $(ODIR)/hp_units.mod | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

$(ODIR)/linked_list_sm.o: src/linked_list_sm.f90 $(ODIR)/linked_list.mod | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

$(ODIR)/rpn_stack.o $(ODIR)/rpn_stack.mod &: src/rpn_stack.f90 $(ODIR)/numerical.mod $(AVD_MOD) | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/rpn_stack.o $<
	@touch $(ODIR)/rpn_stack.mod

$(ODIR)/rpn_stack_sm.o: src/rpn_stack_sm.f90 $(ODIR)/rpn_stack.mod $(ODIR)/numerical.mod $(ODIR)/hp_maths.mod $(AVD_MOD) | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

# Calculator state module + its implementation submodule
$(ODIR)/calc_state.o $(ODIR)/calc_state.mod &: src/calc_state.f90 $(ODIR)/rpn_stack.mod $(ODIR)/amap.mod | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $(ODIR)/calc_state.o $<
	@touch $(ODIR)/calc_state.mod

$(ODIR)/calc_state_sm.o: src/calc_state_sm.f90 $(ODIR)/calc_state.mod $(ODIR)/rpn_stack.mod $(ODIR)/hp_units.mod | $(ODIR)
	$(FCMD) -c $(F_OPTS) -o $@ $<

# --- Targets ---

UTEST_OBJS := $(ODIR)/numerical.o $(ODIR)/numerical_sm.o $(ODIR)/hp_maths.o $(ODIR)/hp_maths_sm.o \
              $(ODIR)/hp_units.o $(ODIR)/hp_units_sm.o

HP_OBJS := $(addprefix $(ODIR)/,$(HP_SRC:.f90=.o))

utest: utest_numerical$(EXT)
	./utest_numerical$(EXT)

utest_numerical$(EXT): test/utest_numerical.f90 $(UTEST_OBJS) $(AVD_LIB) | $(ODIR)
	$(FCMD) $(F_OPTS) -o $@ $< $(UTEST_OBJS) $(LFLAGS)

hp$(EXT): app/main.f90 $(HP_OBJS) $(AVD_LIB) $(WIN_RES) | $(ODIR)
	$(FCMD) $(F_OPTS) -o $@ $< $(HP_OBJS) $(WIN_RES) $(LFLAGS)

$(ODIR):
	mkdir -p $@

ftest: hp$(EXT)
	@tclsh test_hp.tcl

# Tests for the exe side of the Tk front-end (plain tclsh, no display needed)
tktest: hp$(EXT)
	@tclsh test_hp_tk.tcl

check: utest ftest

# --- Windows -----------------------------------------------------------------
# `make windows` cross-compiles hp.exe and utest_numerical.exe (standalone,
# 64-bit, MinGW-w64 gfortran) for copying to a Windows machine; `make wintest`
# runs the unit tests and the functional suite against them under wine, in
# one podman container that mounts this directory at its own path.
# test_hp.tcl takes the command that runs hp, so it drives
# `podman exec ... wine hp.exe` exactly as it drives ./hp natively.
#   WINE_PODMAN  the podman command, with any global options a host needs
#   WINE_RUN     extra `podman run` options
#   WINE_IMAGE   an image with wine on its PATH
# Where rootless overlay storage does not work, for instance:
#   make wintest WINE_PODMAN='podman --storage-driver vfs --root DIR' \
#                WINE_RUN='--runtime crun'
WINE_PODMAN ?= podman
WINE_RUN    ?=
WINE_IMAGE  ?= docker.io/tobix/wine:stable
WINE_CTR    := hp_wintest
WINE_EXEC    = $(WINE_PODMAN) exec -i $(WINE_CTR) wine

windows:
	$(MAKE) WIN=1 hp.exe utest_numerical.exe
	@echo "Built standalone Windows 64-bit hp.exe and utest_numerical.exe (run on Windows, or 'make wintest')"

wintest: windows
	@$(WINE_PODMAN) rm -f $(WINE_CTR) > /dev/null 2>&1; \
	$(WINE_PODMAN) run -d --name $(WINE_CTR) $(WINE_RUN) \
	    -e LC_ALL=C.UTF-8 -e WINEDEBUG=-all -e WINEDLLOVERRIDES="mscoree,mshtml=" -e XDG_RUNTIME_DIR=/tmp \
	    -v $(CURDIR):$(CURDIR):Z -w $(CURDIR) $(WINE_IMAGE) sleep infinity > /dev/null || exit 1; \
	trap '$(WINE_PODMAN) rm -f $(WINE_CTR) > /dev/null 2>&1' EXIT; \
	rc=0; \
	echo "==> utest_numerical.exe"; $(WINE_EXEC) utest_numerical.exe || rc=1; \
	echo "==> test_hp.tcl"; tclsh test_hp.tcl $(WINE_EXEC) hp.exe || rc=1; \
	exit $$rc

clean:
	@rm -vf $(ODIR)/*.o $(ODIR)/*.mod $(ODIR)/*.smod *~ hp$(EXT) utest_numerical$(EXT) $(OPTIONS_FNAME)

veryclean: clean
	@rm -vfr $(ODIR)

distclean:
	@rm -vrf obj_* *~ *.mod *.smod foptions_*.mk depends.mk hp hp_d utest_numerical utest_numerical_d *.exe

help:
	@echo "Targets : all, utest, ftest, tktest, check (utest ftest), clean, veryclean, distclean"
	@echo "          windows (hp.exe, MinGW-w64), wintest (its tests under wine in podman)"
	@echo "Options : F=gfortran|ifx|lfortran|flang (default ifx)  debug=1"
	@echo "HP_SRC  = $(HP_SRC)"
	@echo "HP_OBJS = $(HP_OBJS)"
	@echo "ODIR    = $(ODIR)"
	@echo "F_OPTS  = $(F_OPTS)"
