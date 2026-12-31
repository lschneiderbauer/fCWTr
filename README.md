
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fCWTr <a href="https://lschneiderbauer.github.io/fCWTr/"><img src="man/figures/logo.svg" align="right" height="139" alt="fCWTr website" /></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/lschneiderbauer/fCWTr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/lschneiderbauer/fCWTr/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![CRAN
status](https://www.r-pkg.org/badges/version/fCWTr)](https://CRAN.R-project.org/package=fCWTr)
[![Codecov test
coverage](https://codecov.io/gh/lschneiderbauer/fCWTr/branch/master/graph/badge.svg)](https://app.codecov.io/gh/lschneiderbauer/fcwtr?branch=master)

<!-- badges: end -->

The R package fCWTr wraps the [fCWT
library](https://github.com/fastlib/fCWT), a library implementing a
[continuous wavelet
transform](https://en.wikipedia.org/wiki/Continuous_wavelet_transform)
with a Morlet wavelet, utilizing the power of
[fftw](https://www.fftw.org/), a fast fourier transform implementation.
It provides an R-like functional interface and implements common S3
methods for convenience.

See the original paper by Arts, L.P.A., van den Broek, E.L. The fast
continuous wavelet transformation (fCWT) for real-time, high-quality,
noise-resistant time–frequency analysis. Nat Comput Sci 2, 47–58 (2022).
<https://doi.org/10.1038/s43588-021-00183-z>

## System dependencies

- R \>= 4.2
- [fftw](https://www.fftw.org/) library with [single-precision
  support](https://www.fftw.org/faq/section2.html#singleprec) enabled
  (used by [fCWT](https://github.com/fastlib/fCWT))
- Optional: a CPU/compiler supporting the
  [AVX](https://en.wikipedia.org/wiki/Advanced_Vector_Extensions)
  instruction set
- Optional: OpenMP (and fftw built with [OpenMP
  support](https://www.fftw.org/doc/Usage-of-Multi_002dthreaded-FFTW.html))
  - On Windows, OpenMP support is disabled since rtools’ fftw is
    compiled without OpenMP support.
  - On Linux and MacOS the build scripts should automatically detect
    whether OpenMP support is available.

By default, most compiler setups do not make use of AVX to increase
portability of the binary. If you are an R user that has a CPU
supporting AVX and want to make use of it, you might need to manually
enable compiler flags to let R know about it, and install the package
from source (so that it gets compiled on your machine). One way to
enable the flags is to create a file `~/.R/Makevars` with the following
content:

``` bash
CPPFLAGS = -mavx
CXXFLAGS = -mavx
```

## Installation

You can install the latest CRAN release of fCWTr with:

``` r
install.packages("fCWTr")
```

Alternatively, you can install the development version of fCWTr like so
(requiring installed [devtools](https://devtools.r-lib.org/) package):

``` r
devtools::install_github("lschneiderbauer/fCWTr")
```

Note that the installation process might fail if the package needs to be
compiled from source and system requirements are not satisfied. The
error message should give you hints, however, on what’s missing on your
system.

- Common confusion: fftw is installed, but without single precision
  support (`libfftw3f`). Some distributions ship it as a separate
  package:
  - Debian/Ubuntu: `libfftw3-dev`
  - Fedora/RHEL: `fftw-devel` and `fftw-libs-single`
  - macOS: `brew install fftw` (or the CRAN macOS recipe `fftw-s`)
  - If you build fftw yourself, configure it with `--enable-float`. See
    [fftw.org](https://www.fftw.org/faq/section2.html#singleprec).

## Command line tool

The folder
[cli](https://github.com/lschneiderbauer/fCWTr/tree/master/cli) contains
`fcwtr`, a command line tool that computes scalograms of audio files. It
does not need R.

## Example

This is a basic example where the continuous wavelet transform of a
sample signal is calculated, including phase information. The result is
inspected and plotted.

``` r
library(fCWTr)

# A signal encoded in a numeric vector.
# In this example we use some superimposed sin signals.
signal <- ts_sin_superpos

output <-
  fcwt(
    signal,
    x_sample_freq = u(44, "kHz"),
    sigma = 5,
    y_sample_freq = u(1, "kHz"),
    freq_begin = u(16, "Hz"),
    freq_end = u(2100, "Hz"),
    n_freqs = 200,
    freq_scale = "linear",
    phase = TRUE
  )

# The result is a numeric array with time and frequency dimension,
# and a layer dimension (modulus, instantaneous frequency, coherence).
# (Without `phase = TRUE`, it is a time x frequency matrix of the modulus.)
dim(output)
#> [1] 137 200   3

# Some meta data is recorded too
output
#> _Scalogram_
#> * (Time/Frequency) dimension:  ( 137 , 200 )
#> * Layers: modulus, inst_freq, coherence
#> * Sampling rate: 1 [kHz]
#> * Frequency scale: 16 [Hz] - 2100 [Hz], linear
#> * Time offset: 0 [s] 
#> * Sigma: 5
#>   o Time resolution at  16 [Hz] :  1.25 [s] 
#>   o Time resolution at  2100 [Hz] :  9.52381 [ms] 
#>   o Relative frequency resolution:  0.127324 
#> * Time/frequency matrix summary: modulus
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
#>  0.0000  0.0001  0.0011  0.1268  0.0339  2.8194    6671 
#> * Time/frequency matrix summary: inst_freq
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
#>   112.4   798.4  1197.3  1211.5  1655.9  2382.5    6671 
#> * Time/frequency matrix summary: coherence
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
#>  0.0806  0.9953  0.9995  0.9838  1.0000  1.0000    9026
```

The result can also be converted into a data frame:

``` r
as.data.frame(output) |>
  head(10)
#>    time_index   time      freq        value     inst_freq coherence
#> 1           0 0 [ms] 2100 [Hz]           NA       NA [Hz]        NA
#> 2           1 1 [ms] 2100 [Hz]           NA       NA [Hz]        NA
#> 3           2 2 [ms] 2100 [Hz]           NA       NA [Hz]        NA
#> 4           3 3 [ms] 2100 [Hz]           NA       NA [Hz]        NA
#> 5           4 4 [ms] 2100 [Hz] 3.411506e-03 2095.257 [Hz]        NA
#> 6           5 5 [ms] 2100 [Hz] 1.440355e-03 2094.897 [Hz]        NA
#> 7           6 6 [ms] 2100 [Hz] 5.160864e-04 2093.478 [Hz]        NA
#> 8           7 7 [ms] 2100 [Hz] 1.636461e-04 2086.992 [Hz] 0.9996087
#> 9           8 8 [ms] 2100 [Hz] 5.591687e-05 2068.372 [Hz] 0.9999684
#> 10          9 9 [ms] 2100 [Hz] 3.181690e-05 2071.137 [Hz] 0.9991412
```

We can also directly plot the resulting scalogram:

``` r
plot(output)
```

<img src="man/figures/README-example_plot-1.png" alt="" width="100%" />

The phase information can be plotted as well. The instantaneous
frequency is shown as deviation from the frequency of the band: bands
just above a sine wave report a lower frequency (the one of the sine
wave), bands just below a higher one. Tiles without (much) signal are
faded out, since their phase carries no meaning.

``` r
plot(output, layer = "inst_freq")
```

<img src="man/figures/README-example_plot_inst_freq-1.png" alt="" width="100%" />

The phase coherence tells how steadily the phase advances within each
output time step: close to 1 for a steady oscillation, around 0.5 for
noise. This distinction needs output time steps that are long compared
to the wavelets (otherwise even noise looks steady), so here we look at
sine waves in noise with a low output sampling rate:

``` r
set.seed(1)
t <- seq_len(4 * 8000) / 8000 # 4 s at 8 kHz

noisy_signal <-
  rnorm(length(t)) +
  0.5 * sin(2 * pi * 1000 * t) +
  ifelse(t > 1 & t < 3, 0.5 * sin(2 * pi * 440 * t), 0)

fcwt(
  noisy_signal,
  x_sample_freq = u(8, "kHz"),
  sigma = 8,
  y_sample_freq = u(5, "Hz"),
  freq_begin = u(250, "Hz"),
  freq_end = u(2000, "Hz"),
  n_freqs = 100,
  phase = TRUE
) |>
  plot(layer = "coherence")
```

<img src="man/figures/README-example_plot_coherence-1.png" alt="" width="100%" />

For long sequences, the required memory can exceed your available local
memory. In this case it can be useful to reduce the time resolution of
the result and process the data in batches. This can be done with
`fcwt_batch()`. The result has the same form as the one of `fcwt()`:

``` r
batch_result <-
  fcwt_batch(
    rep(ts_sin_sin, 5),
    x_sample_freq = u(44.1, "kHz"),
    y_sample_freq = u(100, "Hz"),
    freq_begin = u(100, "Hz"),
    freq_end = u(12, "kHz"),
    n_freqs = 200,
    freq_scale = "linear",
    sigma = 4
  )

plot(batch_result)
```

<img src="man/figures/README-example_long_df-1.png" alt="" width="100%" />

<!-- regenerate with devtools::build_readme() -->
