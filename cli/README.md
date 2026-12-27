# fcwtr

Command line tool that computes the continuous wavelet transform (scalogram) of
an audio file. It uses the same C++ code as the R package fCWTr, but does not
need R.

```sh
fcwtr song.wav                                    # writes song.nc
fcwtr song.wav -o song.png                        # picture
fcwtr song.flac -o out.nc --sigma 30 --freq-begin 50 --freq-end 8k
ffmpeg -i video.mp4 -f wav - | fcwtr - -o out.nc  # any other format
```

See `fcwtr --help` and `man fcwtr` for all options.

## Installation

### Prebuilt programs

Archives for Linux, macOS, and Windows are attached to the
[releases](https://github.com/lschneiderbauer/fCWTr/releases). They contain a
single program that does not need anything else to be installed: unpack it, and
copy it to a folder in your `PATH`.

- The x86 versions need a processor with AVX (nearly all since 2013).
- The macOS versions need macOS 26 (Apple silicon) or macOS 15 (Intel). On older
  versions, build the program from source, see below.
- The programs are not signed, so on macOS you have to allow the program once:
  `xattr -d com.apple.quarantine fcwtr`.

### From source

This is slightly faster, since the program is optimized for your processor. You
need a C++17 compiler, GNU make, and FFTW with single precision
(Debian/Ubuntu: `libfftw3-dev`, Fedora: `fftw-devel`, Arch: `fftw`,
macOS: `brew install fftw libomp pkg-config`). Then:

```sh
git clone https://github.com/lschneiderbauer/fCWTr
cd fCWTr/cli
make
sudo make install   # or: make install PREFIX=~/.local
```

To get a single file that also runs on other computers without FFTW (Linux and
Windows/MSYS2), link statically, and do not optimize for your own processor:

```sh
make clean
make LDFLAGS=-static ARCHFLAGS=-mavx   # ARM processors: ARCHFLAGS=
```

This needs the static libraries of FFTW and the compiler. On Debian/Ubuntu, they
are part of `libfftw3-dev` and `g++`; other distributions have separate packages
for them, or none at all. On macOS, fully static programs are not possible.

## Reading the output

By default, the result is a [NetCDF](https://www.unidata.ucar.edu/software/netcdf/)
file with the variable `modulus` and the axes `frequency` (Hz) and `time` (s).

```r
# R
nc <- ncdf4::nc_open("song.nc")
modulus <- ncdf4::ncvar_get(nc, "modulus") # time x frequency
freq <- ncdf4::ncvar_get(nc, "frequency")
```

```python
# Python
import xarray
xarray.open_dataset("song.nc").modulus
```

```matlab
% MATLAB
modulus = ncread("song.nc", "modulus"); % time x frequency
```

```mathematica
(* Mathematica *)
Import["song.nc", {"Datasets", "modulus"}]
```

The bands are ordered from the highest to the lowest frequency.

### Raw data

For everything else, there is `--format raw` (or `-o song.raw`): only the
numbers, as 32-bit little-endian floats, without a header. The time varies
fastest: the file starts with all time steps of the highest frequency, followed
by all time steps of the second highest frequency, and so on. With `--phase`, the
modulus is followed by the instantaneous frequency and the coherence, in the same
form.

Everything that is needed to interpret the file is printed when it is written:

```
$ fcwtr song.wav -o song.raw --bands 200
180.00 s at 44100 Hz, 2 channel(s) -> 200 bands (20 - 22050 Hz) x 18000 time steps (100 Hz)
raw data: 32-bit little-endian floats
  dimensions: 1 layer(s) x 200 frequencies x 18000 time steps (time varies fastest)
  frequency:  22050 * (20 / 22050)^(j / 199) Hz, j = 0 ... 199
  time:       i * 441 / 44100 s, i = 0 ... 17999
written to song.raw
```

So by default, the frequencies are spaced **logarithmically**: the ratio of
neighboring frequencies is constant. In general, for `N` bands from `begin` to
`end` (both included), band `j = 0, ..., N - 1` has the frequency

| Option                  | Frequency of band `j`                    |
|-------------------------|------------------------------------------|
| `--scale log` (default) | `end * (begin / end)^(j / (N - 1))`      |
| `--scale linear`        | `end + (begin - end) * j / (N - 1)`      |

Time step `i` starts at `i * k / r` seconds, where `r` is the sample rate of the
input, and `k = floor(r / rate)` the number of input samples per time step
(441 in the example).

To read the example above:

```r
# R
n_freq <- 200
x <- readBin("song.raw", "numeric", n = file.size("song.raw") / 4, size = 4, endian = "little")
modulus <- matrix(x, ncol = n_freq) # time x frequency
freq <- 22050 * (20 / 22050)^((seq_len(n_freq) - 1) / (n_freq - 1))
time <- (seq_len(nrow(modulus)) - 1) * 441 / 44100
```

```python
# Python
import numpy as np
n_freq = 200
modulus = np.fromfile("song.raw", dtype="<f4").reshape(n_freq, -1)  # frequency x time
freq = 22050 * (20 / 22050) ** (np.arange(n_freq) / (n_freq - 1))
time = np.arange(modulus.shape[1]) * 441 / 44100
```

```matlab
% MATLAB / Octave
n_freq = 200;
f = fopen("song.raw", "r", "ieee-le");
modulus = fread(f, Inf, "single=>single");
fclose(f);
modulus = reshape(modulus, [], n_freq); % time x frequency
freq = 22050 * (20 / 22050) .^ ((0:n_freq-1) / (n_freq - 1));
time = (0:size(modulus, 1)-1) * 441 / 44100;
```

### Missing values

Values close to the beginning and the end of the input are not reliable, since
the wavelet extends beyond the input there. They are given as NaN, in both
formats. The affected range depends on the frequency `f`: it is `2 * sigma / f`
seconds on each side (coherence: `3 * sigma / f`).
