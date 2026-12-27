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

You need a C++17 compiler, GNU make, and FFTW with single precision
(Debian/Ubuntu: `libfftw3-dev`, Fedora: `fftw-devel`, Arch: `fftw`,
macOS: `brew install fftw`). Then:

```sh
git clone https://github.com/lschneiderbauer/fCWTr
cd fCWTr/cli
make
sudo make install   # or: make install PREFIX=~/.local
```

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

For everything else, there is `--format raw`: only the numbers (32-bit
little-endian floats), without a header.
