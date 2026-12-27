#include "cpp11.hpp"
#include "fcwt.h"
#include "scalogram.h"
#include <vector>

[[cpp11::register]]
cpp11::r_bool has_openmp() {
  #ifdef SINGLE_THREAD
    return(false);
  #else
    return(true);
  #endif
}

[[cpp11::register]]
cpp11::r_bool has_avx() {
  #ifdef AVX
    return(true);
  #else
    return(false);
  #endif
}

// See scalogram.h for a description of the computation and the output.
[[cpp11::register]]
cpp11::writable::doubles fcwt_raw(
    cpp11::doubles signal,
    double fs, // sample frequency (same unit as f0, f1)
    double f0, // beginning of frequency range
    double f1, // end of frequency range
    int fn, // number of wavelets to generate across frequency range
    double sigma,
    int window_size,
    int nthreads,
    bool scaletype, // TRUE = linear, FALSE = log
    bool phase) // also compute instantaneous frequency and coherence
{
  if (signal.size() < 1 || signal.size() > (R_xlen_t)FCWT_MAX_SIZE) {
    cpp11::stop("Signal length must be between 1 and 2^30 (use `fcwt_batch()` for longer signals).");
  }
  if (fn < 1) {
    cpp11::stop("Number of frequencies must be at least 1.");
  }
  if (window_size < 1) {
    cpp11::stop("Window size must be at least 1.");
  }
  if (nthreads < 1) {
    cpp11::stop("Number of threads must be at least 1.");
  }

  int n = signal.size(); //signal length (fits into int, see check above)

  // cast double input to float
  std::vector<float> signal_f(n);
  for (int i = 0; i < n; i++) {
    signal_f[i] = static_cast<float>(signal[i]);
  }

  ScalogramParams params;
  params.fs = fs;
  params.f0 = f0;
  params.f1 = f1;
  params.fn = fn;
  params.sigma = sigma;
  params.window_size = window_size;
  params.nthreads = nthreads;
  params.linear = scaletype;
  params.phase = phase;
  params.missing = NA_REAL;

  // The result is written directly into an R vector (no copy on return).
  // The size can exceed the int range: compute it in size_t.
  const size_t output_size =
    (size_t)scalogram_dim_time(n, window_size) * fn * scalogram_n_layers(phase);
  cpp11::writable::doubles output((R_xlen_t)output_size);

  scalogram(signal_f.data(), n, params, REAL(static_cast<SEXP>(output)));

  return output;
}
