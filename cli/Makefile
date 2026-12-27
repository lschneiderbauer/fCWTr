# Builds the command line tool `fcwtr`.
#
#   make                    build
#   make check              run the tests
#   sudo make install       install to /usr/local (change with PREFIX=...)
#
# Needs a C++17 compiler, GNU make, and single-precision FFTW (libfftw3f).
# OpenMP and FFTW's OpenMP library (libfftw3f_omp) are used if available.
# Use `make ARCHFLAGS=` for a binary that also runs on other (older) CPUs.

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
  rm -f .conftest.cpp .conftest)

ARCHFLAGS ?= $(if $(call works,-march=native,int main(){}),-march=native)
ifeq ($(call works,-fopenmp,int main(){}),yes)
  OPENMP := -fopenmp
  ifeq ($(call works,-fopenmp -lfftw3f_omp $(FFTW_LIBS),extern "C" int fftwf_init_threads(); int main(){return fftwf_init_threads();}),yes)
    FFTW_LIBS := -lfftw3f_omp $(FFTW_LIBS)
  else
    DEFINES := -DFCWT_NO_FFTW_THREADS
  endif
endif

ALL_CXXFLAGS = -std=c++17 $(CXXFLAGS) $(ARCHFLAGS) $(OPENMP) $(FFTW_CFLAGS) $(DEFINES) -DFCWTR_VERSION='"$(VERSION)"'

OBJECTS = main.o audio.o output.o image.o scalogram.o fcwt.o

all: fcwtr

fcwtr: $(OBJECTS)
	$(CXX) $(CXXFLAGS) $(ARCHFLAGS) $(OPENMP) $(LDFLAGS) -o $@ $(OBJECTS) $(FFTW_LIBS) $(LDLIBS)

# The transform is shared with the R package. (The object files are placed here,
# since the ones in ../src belong to the R package.)
%.o: ../src/%.cpp
	$(CXX) $(CPPFLAGS) $(ALL_CXXFLAGS) -c -o $@ $<
%.o: %.cpp
	$(CXX) $(CPPFLAGS) $(ALL_CXXFLAGS) -Wall -Wextra -c -o $@ $<

main.o: audio.h output.h image.h ../src/fcwt.h ../src/scalogram.h ../DESCRIPTION
audio.o: audio.h $(wildcard third_party/dr_*.h)
output.o: output.h
image.o: image.h image_tables.h output.h third_party/stb_image_write.h
scalogram.o: ../src/scalogram.h ../src/fcwt.h
fcwt.o: ../src/fcwt.h

tests/test_fcwtr: tests/test_fcwtr.cpp
	$(CXX) -std=c++17 -O1 -Wall -Wextra -o $@ $<

check: fcwtr tests/test_fcwtr
	tests/test_fcwtr ./fcwtr fcwtr.1

install: fcwtr
	$(INSTALL) -d $(DESTDIR)$(BINDIR) $(DESTDIR)$(MANDIR)/man1
	$(INSTALL) -m 755 fcwtr $(DESTDIR)$(BINDIR)/fcwtr
	$(INSTALL) -m 644 fcwtr.1 $(DESTDIR)$(MANDIR)/man1/fcwtr.1

uninstall:
	rm -f $(DESTDIR)$(BINDIR)/fcwtr $(DESTDIR)$(MANDIR)/man1/fcwtr.1

clean:
	rm -f fcwtr $(OBJECTS) tests/test_fcwtr

.PHONY: all check install uninstall clean
