# Builds the command line tool `fcwtr`.
#
#   make                    build
#   make check              run the tests
#   sudo make install       install to /usr/local (change with PREFIX=...)
#
# Needs a C++17 compiler, GNU make, and single-precision FFTW (libfftw3f).
# OpenMP and FFTW's OpenMP library (libfftw3f_omp) are used if available.
# Use `make ARCHFLAGS=` for a binary that also runs on other (older) CPUs, and
# `make LDFLAGS=-static` for one that does not need any libraries (not on macOS).

PREFIX    ?= /usr/local
BINDIR    ?= $(PREFIX)/bin
MANDIR    ?= $(PREFIX)/share/man
CXXFLAGS  ?= -O2
INSTALL   ?= install
PKGCONFIG ?= pkg-config

VERSION := $(shell sed -n 's/^Version: *//p' ../DESCRIPTION)

FFTW_CFLAGS := $(shell $(PKGCONFIG) --cflags fftw3f 2>/dev/null)
FFTW_LIBS   := $(shell $(PKGCONFIG) --libs fftw3f 2>/dev/null || echo -lfftw3f)

# $(call works,FLAGS,CODE): does a program with these flags compile and link?
works = $(shell printf '%s\n' '$(2)' > .conftest.cpp; \
  $(CXX) $(CPPFLAGS) $(FFTW_CFLAGS) .conftest.cpp -o .conftest $(LDFLAGS) $(1) >/dev/null 2>&1 && echo yes; \
  rm -f .conftest.cpp .conftest .conftest.exe)

ifeq ($(origin ARCHFLAGS),undefined)
  ARCHFLAGS := $(if $(call works,-march=native,int main(){}),-march=native)
endif

# OpenMP: flags for compiling and linking. (Apple's compiler needs the library
# libomp, e.g. from Homebrew.)
ifeq ($(call works,-fopenmp,int main(){}),yes)
  OPENMP := -fopenmp
  OPENMP_LIBS := -fopenmp
else
  LIBOMP ?= $(shell brew --prefix libomp 2>/dev/null)
  ifneq ($(wildcard $(LIBOMP)/include/omp.h),)
    OPENMP := -Xpreprocessor -fopenmp -I$(LIBOMP)/include
    OPENMP_LIBS := $(or $(wildcard $(LIBOMP)/lib/libomp.a),-L$(LIBOMP)/lib -lomp)
  endif
endif
ifneq ($(OPENMP),)
  ifeq ($(call works,$(filter -L%,$(FFTW_LIBS)) -lfftw3f_omp $(FFTW_LIBS) $(OPENMP_LIBS),extern "C" int fftwf_init_threads(); int main(){return fftwf_init_threads();}),yes)
    # (a separate variable: FFTW_LIBS might be given on the command line)
    FFTW_OMP_LIBS := $(filter -L%,$(FFTW_LIBS)) -lfftw3f_omp
  else
    DEFINES += -DFCWT_NO_FFTW_THREADS
  endif
  # (the R package does not use OpenMP on Windows)
  DEFINES += -DFCWT_WINDOWS_OPENMP
endif

ifeq ($(OS),Windows_NT)
  EXE := .exe
  # (M_PI is not defined by default)
  DEFINES += -D_USE_MATH_DEFINES
  # UTF-8 file names
  RESOURCES := windows.res.o
endif
WINDRES ?= windres

ALL_CXXFLAGS = -std=c++17 $(CXXFLAGS) $(ARCHFLAGS) $(OPENMP) $(FFTW_CFLAGS) $(DEFINES) -DFCWTR_VERSION='"$(VERSION)"'

OBJECTS = main.o audio.o output.o image.o scalogram.o fcwt.o $(RESOURCES)

all: fcwtr$(EXE)

fcwtr$(EXE): $(OBJECTS)
	$(CXX) $(CXXFLAGS) $(ARCHFLAGS) $(LDFLAGS) -o $@ $(OBJECTS) $(FFTW_OMP_LIBS) $(FFTW_LIBS) $(OPENMP_LIBS) $(LDLIBS)

# The transform is shared with the R package. (The object files are placed here,
# since the ones in ../src belong to the R package.)
%.o: ../src/%.cpp
	$(CXX) $(CPPFLAGS) $(ALL_CXXFLAGS) -c -o $@ $<
%.o: %.cpp
	$(CXX) $(CPPFLAGS) $(ALL_CXXFLAGS) -Wall -Wextra -c -o $@ $<

windows.res.o: windows.rc windows.manifest
	$(WINDRES) $< $@

main.o: audio.h output.h image.h ../src/fcwt.h ../src/scalogram.h ../DESCRIPTION
audio.o: audio.h $(wildcard third_party/dr_*.h)
output.o: output.h
image.o: image.h image_tables.h output.h third_party/stb_image_write.h
scalogram.o: ../src/scalogram.h ../src/fcwt.h
fcwt.o: ../src/fcwt.h

tests/test_fcwtr$(EXE): tests/test_fcwtr.cpp
	$(CXX) -std=c++17 -O1 -Wall -Wextra $(DEFINES) $(LDFLAGS) -o $@ $<

check: fcwtr$(EXE) tests/test_fcwtr$(EXE)
	tests/test_fcwtr$(EXE) ./fcwtr$(EXE) fcwtr.1

install: fcwtr$(EXE)
	$(INSTALL) -d $(DESTDIR)$(BINDIR) $(DESTDIR)$(MANDIR)/man1
	$(INSTALL) -m 755 fcwtr$(EXE) $(DESTDIR)$(BINDIR)/fcwtr$(EXE)
	$(INSTALL) -m 644 fcwtr.1 $(DESTDIR)$(MANDIR)/man1/fcwtr.1

uninstall:
	rm -f $(DESTDIR)$(BINDIR)/fcwtr$(EXE) $(DESTDIR)$(MANDIR)/man1/fcwtr.1

clean:
	rm -f fcwtr$(EXE) $(OBJECTS) tests/test_fcwtr$(EXE)

.PHONY: all check install uninstall clean
