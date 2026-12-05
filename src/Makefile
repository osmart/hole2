#
#
# Makefile for hole interfaces (based on TRON versions)
# (updated to function with different Fortran compilers and
# add 'make install' target)

# installation directory
PREFIX  := /usr/local#
BIN_DIR := $(PREFIX)/bin#
DATA_DIR:= $(PREFIX)/share/hole2#



# environmental vbles to be set before make invoked with this file
#     $FC set to fortran compilier e.g., ifc or f90
#     $ARCH set to architecture e.g. linuxi
#     $OPTFLAGS set to complier flags
#     OPTFLAGS = -O -c -w -mp1 -r8 
#
FC := gfortran
CC := gcc
FFLAGS += -fd-lines-as-comments -fbackslash -std=legacy -static-libgfortran
CFLAGS += -static-libgfortran
MACHINE_DEP := machine_dep.g77
LIB_NAME := hole.a
AR := ar
RANLIB := ranlib

# Version information printed by all programs (s/r VERTIM in vertim.f,
# generated from vertim.f.in). Values are taken from $(VERSION_FILE)
# unless set in the environment or on the make command line.
VERSION_FILE := ../source.apache
hole_meta = $(shell sed -n 's/^export $(1)="\(.*\)"/\1/p' $(VERSION_FILE))
HoleVersion     ?= $(call hole_meta,HoleVersion)
HoleDate        ?= $(call hole_meta,HoleDate)
HoleBuildDetail ?= $(call hole_meta,HoleBuildDetail)
HoleRestrict    ?= $(call hole_meta,HoleRestrict)

#L_ARCH   = $(ARCH)
#LIB_NAME = d-$(L_ARCH).a
#FFLAGS = $(OPTFLAGS)

FILES :=  addend.o \
calper.o \
cguess.o \
cirova.o \
coarea.o \
concal.o \
freda.o \
get_rec_commands.o \
h2dmap.o \
hcapen.o \
hcapgr.o \
helefi.o \
hocapd.o \
hocapr.o \
hodotb.o \
hodotc.o \
hodotu.o \
hograp.o \
holcal.o \
holeen.o \
hole.o \
hollin.o \
holset.o \
homulf.o \
honewp.o \
honewv.o \
hopegg.o \
horadr.o \
horchr.o \
hosetg.o \
hsbxen.o \
hsbxmi.o \
hsurfp.o \
hydasc.o \
labqpt.o \
lastf.o \
linter.o \
lpause.o \
machine_dep.o \
make_pmap.o \
newop.o \
peg_writeall_header.o \
ptgen.o \
qgetbi.o \
qhsp.o \
qplot.o \
qpspic.o \
qpswr.o \
qpt_conv.o \
qptdot.o \
qptins.o \
qptkin.o \
qpto.o \
qptras.o \
qptspl.o \
qptsyb.o \
qptvmd.o \
qptvrm.o \
qreadi.o \
qusemx.o \
ratcal.o \
raten.o \
ratesc.o \
rcontr.o \
readse.o \
sbdclo.o \
sbgen.o \
sbgrow.o \
sphpeg.o \
sph_process.o \
sph_process_read.o \
sphqpc.o \
sphqpu.o \
sphtri.o \
ssafn2.o \
textat.o \
trisphere.o \
tsatr.o \
tsradr.o \
ut_strings.o \
ut_vector.o \
vdrcon.o \
vdset.o \
vdwdot.o \
vmd_triangles_to_lines.o \
whatu.o \
wmolqp.o \
wpdbsp.o 

# vertim.f is generated from vertim.f.in (see below)
FILES += vertim.o

PROGRAMS       :=  hole sph_process sos_triangle qpt_conv
OPT_PROGRAMS   :=  labqpt qplot vdwdot vmd_triangles_to_lines
2DMAP_PROGRAMS :=  make_post_map bln2gnu make_post2gnu capost2gnu grd2gnu

EXE_D   := ../exe#
2DMAP_D := $(EXE_D)/2dmap#

# The original philosophy of this package is to have the binaries
# directly compiled into the exe directory; keep this for the
# time being...
EXE_PROGRAMS      := $(addprefix $(EXE_D)/,$(PROGRAMS))
EXE_OPT_PROGRAMS  := $(addprefix $(EXE_D)/,$(OPT_PROGRAMS))
EXE_2DMAP_PROGRAMS:= $(addprefix $(2DMAP_D)/,$(2DMAP_PROGRAMS)) 


# data file (for DATA_DIR)
DATA := ../rad

.PHONY: all exe src clean dist-clean FORCE

all: 	exe \
	src \
	$(EXE_PROGRAMS) \
	$(EXE_OPT_PROGRAMS) \
	$(EXE_2DMAP_PROGRAMS)

exe: $(EXE_D) $(2DMAP_D)

$(EXE_D):
	mkdir $@

$(2DMAP_D): | $(EXE_D)
	mkdir $@

src: $(LIB_NAME)

$(LIB_NAME): $(FILES) 
	$(AR) -rcv $(LIB_NAME) $(FILES)  
	$(RANLIB) $(LIB_NAME)

.f.o:
	$(FC) $(FFLAGS) -c $*.f

clean:
	- rm -f *.o
	- rm -f *.a
	- rm -f machine_dep.f vertim.f vertim.f.tmp

dist-clean: clean
	- rm -f                   \
	     ../exe/hole          \
	     ../exe/labqpt        \
	     ../exe/qpt_conv      \
	     ../exe/sph_process   \
	     ../exe/sos_triangle  \
	     ../exe/qplot         \
	     ../exe/vmd_triangles_to_lines \
	     ../exe/vdwdot         
	- rm -f                   \
	     ../exe/2dmap/* 



machine_dep.f:
	ln -s $(MACHINE_DEP) machine_dep.f

# vertim.f is regenerated on every make (so that changed Hole* variables
# take effect) but only replaced when its content changes.
vertim.f: vertim.f.in $(VERSION_FILE) FORCE
	sed -e 's|@HoleVersion@|$(HoleVersion)|' \
	    -e 's|@HoleDate@|$(HoleDate)|' \
	    -e 's|@HoleBuildDetail@|$(HoleBuildDetail)|' \
	    -e 's|@HoleRestrict@|$(HoleRestrict)|' \
	    vertim.f.in > $@.tmp
	@if cmp -s $@.tmp $@; then rm -f $@.tmp; \
	 else mv -f $@.tmp $@; echo "Generated '$@'"; fi

FORCE:


../exe/labqpt: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) labqpt.o $(LIB_NAME) -o $@

../exe/hole: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) hole.o $(LIB_NAME) -o $@

../exe/qpt_conv: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) qpt_conv.o $(LIB_NAME) -o $@

../exe/qplot: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) qplot.o $(LIB_NAME) -o $@

../exe/sph_process: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) sph_process.o $(LIB_NAME) -o $@

../exe/vdwdot: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) vdwdot.o $(LIB_NAME) -o $@

../exe/vmd_triangles_to_lines: $(LIB_NAME) | $(EXE_D)
	$(FC)  $(FFLAGS) $(LFLAGS) vmd_triangles_to_lines.o $(LIB_NAME) -o $@

../exe/sos_triangle: sos_triangle.c | $(EXE_D)
	$(CC) $(CFLAGS) sos_triangle.c -O2 -o  $@ -lm 

../exe/2dmap/make_post_map: $(LIB_NAME) | $(2DMAP_D)
	$(FC)  $(FFLAGS) $(LFLAGS) make_pmap.o $(LIB_NAME) -o $@

../exe/2dmap/bln2gnu: $(LIB_NAME) 2dmap_with_gnuplot/bln2gnu.f | $(2DMAP_D)
	$(FC)  $(FFLAGS) $(LFLAGS) 2dmap_with_gnuplot/bln2gnu.f $(LIB_NAME) -o $@

../exe/2dmap/make_post2gnu: $(LIB_NAME) 2dmap_with_gnuplot/make_post2gnu.f | $(2DMAP_D)
	$(FC)  $(FFLAGS) $(LFLAGS) 2dmap_with_gnuplot/make_post2gnu.f $(LIB_NAME) -o $@

../exe/2dmap/capost2gnu: $(LIB_NAME) 2dmap_with_gnuplot/capost2gnu.f | $(2DMAP_D)
	$(FC)  $(FFLAGS) $(LFLAGS) 2dmap_with_gnuplot/capost2gnu.f $(LIB_NAME) -o $@

../exe/2dmap/grd2gnu: $(LIB_NAME) 2dmap_with_gnuplot/grd2gnu.f | $(2DMAP_D)
	$(FC)  $(FFLAGS) $(LFLAGS) 2dmap_with_gnuplot/grd2gnu.f $(LIB_NAME) -o $@

.PHONY: install install-data install-opt install-2dmap install-all

install-all: install install-data install-opt install-2dmap

install: $(EXE_PROGRAMS) install-data
	@echo "Installing standard HOLE binaries in $(BIN_DIR)"
	mkdir -p $(BIN_DIR)
	for f in $(EXE_PROGRAMS); do \
	  install -m 755 $$f $(BIN_DIR); \
	done;

install-data: $(DATA)
	@echo "Installing HOLE data files in $(DATA_DIR)"
	mkdir -p $(DATA_DIR)
	cp -R $(DATA) $(DATA_DIR)

install-opt: $(EXE_OPT_PROGRAMS)
	@echo "Installing optional HOLE binaries in $(BIN_DIR)"
	mkdir -p $(BIN_DIR)
	for f in $^; do \
	  install -m 755 $$f $(BIN_DIR); \
	done;

install-2dmap: $(EXE_2DMAP_PROGRAMS)
	@echo "Installing optional 2dmap HOLE binaries in $(BIN_DIR)"
	mkdir -p $(BIN_DIR)
	for f in $^; do \
	  install -m 755 $$f $(BIN_DIR); \
	done;

