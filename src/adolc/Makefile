# Portable (POSIX) Makefile for the bundled ADOL-C sources.
# Called from ../Makevars, which passes CC, CXX, CFLAGS, CXXFLAGS, CPICFLAGS,
# CXXPICFLAGS and R_INCLUDE_DIR from R's Makeconf. No GNU make extensions here
# (no :=, +=, ifeq/ifneq, $(shell), pattern rules): R CMD check warns about them.

HEADERS = -I"$(R_INCLUDE_DIR)" -I../../inst/include -I.

ADOLC_CXXFLAGS = -DHAVE_MALLOC=1 -DHAVE_REALLOC=1 -DADOLC_VERSION=1 -DADOLC_SUBVERSION=9 -DADOLC_PATCHLEVEL=0 -DADOLC_USE_CALLOC=1
ADOLC_CFLAGS = -DHAVE_MALLOC=1 -DHAVE_REALLOC=1 -DADOLC_VERSION=1 -DADOLC_SUBVERSION=9 -DADOLC_PATCHLEVEL=0 -DADOLC_USE_CALLOC=1

# List and order of files from ADOLC Makefile
ADCOBJS= adalloc.o rpl_malloc.o adouble.o \
	convolut.o fortutils.o interfaces.o interfacesf.o \
	taping.o tape_handling.o zos_forward.o fos_forward.o \
	fov_forward.o hos_forward.o hov_forward.o hov_wk_forward.o \
	fos_reverse.o fov_reverse.o hos_reverse.o hos_ov_reverse.o \
	hov_reverse.o forward_partx.o zos_pl_forward.o \
	fos_pl_reverse.o fos_pl_sig_reverse.o fos_pl_forward.o \
	fov_pl_forward.o fos_pl_sig_forward.o fov_pl_sig_forward.o \
	externfcts.o checkpointing.o fixpoint.o \
	fov_offset_forward.o revolve.o advector.o adouble_tl.o \
	param.o externfcts2.o

LIB = ../adolc.a

.SUFFIXES: .c .cpp .o

.c.o:
	$(CC) $(CFLAGS) $(CPICFLAGS) $(HEADERS) $(ADOLC_CFLAGS) -c $<

.cpp.o:
	$(CXX) $(CXXFLAGS) $(CXXPICFLAGS) $(HEADERS) $(ADOLC_CXXFLAGS) -c $<

library: lib

lib: $(LIB)

$(LIB): $(ADCOBJS)
	$(AR) -rcs $(LIB) $(ADCOBJS)

.PHONY: clean

clean:
	-rm -f $(LIB)
	-rm -f $(ADCOBJS)
