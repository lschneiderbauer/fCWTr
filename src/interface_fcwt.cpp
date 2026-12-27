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

namespace {

ScalogramParams make_params(double fs, double f0, double f1, int fn, double sigma,
                            int window_size, int nthreads, bool linear, bool phase,
                            bool rm_coi) {
  if (fn < 1) {
    cpp11::stop("Number of frequencies must be at least 1.");
  }
  if (window_size < 1) {
    cpp11::stop("Window size must be at least 1.");
  }
  if (nthreads < 1) {
    cpp11::stop("Number of threads must be at least 1.");
  }

  ScalogramParams params;
  params.fs = fs;
  params.f0 = f0;
  params.f1 = f1;
  params.fn = fn;
  params.sigma = sigma;
  params.window_size = window_size;
  params.nthreads = nthreads;
  params.linear = linear;
  params.phase = phase;
  params.rm_coi = rm_coi;
  params.missing = NA_REAL;
  return params;
}

size_t make_batch_size(double max_batch_size) {
  if (!(max_batch_size >= 1)) {
    cpp11::stop("`max_batch_size` must be at least 1.");
  }
  return max_batch_size >= FCWT_MAX_SIZE ? (size_t)FCWT_MAX_SIZE : (size_t)max_batch_size;
}

// The result is written directly into an R vector (no copy on return).
// The size can exceed the int range: compute it in size_t.
R_xlen_t output_size(size_t n, const ScalogramParams &params) {
  return (R_xlen_t)(scalogram_dim_time(n, params.window_size) * params.fn *
                    scalogram_n_layers(params.phase));
}

} // namespace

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
    bool phase, // also compute instantaneous frequency and coherence
    bool rm_coi) // set values inside the cone of influence to NA
{
  if (signal.size() < 1 || signal.size() > (R_xlen_t)FCWT_MAX_SIZE) {
    cpp11::stop("Signal length must be between 1 and 2^30 (use `fcwt_batch()` for longer signals).");
  }
  const ScalogramParams params =
    make_params(fs, f0, f1, fn, sigma, window_size, nthreads, scaletype, phase, rm_coi);

  int n = signal.size(); //signal length (fits into int, see check above)

  // cast double input to float
  std::vector<float> signal_f(n);
  for (int i = 0; i < n; i++) {
    signal_f[i] = static_cast<float>(signal[i]);
  }

  cpp11::writable::doubles output(output_size(n, params));
  scalogram(signal_f.data(), n, params, REAL(static_cast<SEXP>(output)));

  return output;
}

// Returns batch size, overlap, and number of batches (0: batch size too small).
[[cpp11::register]]
cpp11::writable::doubles fcwt_batch_plan(
    double n, double fs, double f0, double f1, int fn, double sigma,
    int window_size, bool scaletype, bool phase, double max_batch_size)
{
  const ScalogramParams params =
    make_params(fs, f0, f1, fn, sigma, window_size, 1, scaletype, phase, false);
  const BatchPlan plan =
    scalogram_batch_plan((size_t)n, params, make_batch_size(max_batch_size));

  return cpp11::writable::doubles(
    {(double)plan.batch_size, (double)plan.overlap, (double)plan.n_batches}
  );
}

// Same as fcwt_raw(), but processing the signal in batches.
// `progress`: NULL, or a function that is called after each batch with the
// number of processed samples.
[[cpp11::register]]
cpp11::writable::doubles fcwt_batch_raw(
    cpp11::doubles signal,
    double fs, double f0, double f1, int fn, double sigma,
    int window_size, int nthreads, bool scaletype, bool phase, bool rm_coi,
    double max_batch_size,
    SEXP progress)
{
  if (signal.size() < 1) {
    cpp11::stop("Signal length must be at least 1.");
  }
  const ScalogramParams params =
    make_params(fs, f0, f1, fn, sigma, window_size, nthreads, scaletype, phase, rm_coi);

  const size_t n = signal.size();
  const BatchPlan plan = scalogram_batch_plan(n, params, make_batch_size(max_batch_size));

  // cast double input to float
  const auto read = [&](size_t begin, size_t count, float *buffer) {
    for (size_t i = 0; i < count; i++) {
      buffer[i] = static_cast<float>(signal[(R_xlen_t)(begin + i)]);
    }
  };

  const auto after_batch = [&](size_t done) {
    if (progress != R_NilValue) {
      cpp11::function progress_fun(progress);
      progress_fun((double)done);
    }
    cpp11::check_user_interrupt();
  };

  cpp11::writable::doubles output(output_size(n, params));
  scalogram_batch(read, n, params, plan, REAL(static_cast<SEXP>(output)), after_batch);

  return output;
}
