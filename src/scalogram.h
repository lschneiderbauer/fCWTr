// Pooled scalogram (modulus and phase information) based on the fCWT library.
//
// This file and scalogram.cpp must not depend on R: they are meant to be
// shared between the R package and other front ends. The R interface is in
// interface_fcwt.cpp.

#ifndef SCALOGRAM_H
#define SCALOGRAM_H

#include <cstddef>
#include <functional>

struct ScalogramParams {
  double fs;       // sample frequency (same unit as f0, f1)
  double f0;       // beginning of frequency range
  double f1;       // end of frequency range
  int fn;          // number of wavelets to generate across frequency range
  double sigma;
  int window_size; // number of input samples pooled into one output sample
  int nthreads;
  bool linear;     // frequencies: true = linear, false = logarithmic
  bool phase;      // also compute instantaneous frequency and coherence
  bool rm_coi;     // set values affected by the signal boundaries to `missing`
  double missing;  // value for missing or undefined quantities (e.g. a NaN)
};

// Number of time steps after pooling a signal of length n.
inline std::size_t scalogram_dim_time(std::size_t n, int window_size) {
  // (integer ceil division: a float cannot represent large n exactly)
  return (n + window_size - 1) / window_size;
}

// Number of layers of the output.
inline int scalogram_n_layers(bool phase) {
  return phase ? 3 : 1;
}

// Center frequency of band f (0: highest frequency, fn - 1: lowest frequency).
double scalogram_band_freq(const ScalogramParams &params, int f);

// Computes the CWT, pooled over windows of `window_size` samples, as
// (time x frequency) matrices in column-major order:
// - the modulus, pooled as root mean square sqrt(mean |W|^2), and, if `phase`,
// - the instantaneous frequency (in the unit of fs), and
// - the phase coherence (between 0 and 1),
// stacked as layers (time x frequency x layer).
//
// Phase information is derived from lag products
//   P_d(b) = W(b + d) * conj(W(b)),
// each attributed to (the window containing) its center b + d/2:
// - Frequency of a window, from the lag products with d = 1 sample:
//   f_c + arg(sum P_1 * exp(-i w_c)) / (2 pi), where w_c = 2 pi / scale is the
//   center frequency of the bin (demodulation: the result lies within
//   f_c +- fs / 2, so it does not wrap).
// - Coherence of a window, from the lag products with d = two temporal standard
//   deviations of the wavelet, d = 2 sigma * fs / f = 2 sigma * scale (rounded):
//   |sum P_d| / sum |W(b)| |W(b + d)|.
//   (Over lags short compared to the wavelet, the narrow-band output of a bin
//   looks like a steady oscillation even for noise.)
//
// With `rm_coi`, the cone of influence is set to `missing`: output samples whose
// distance to the boundary is less than 2 (coherence: 3, since its lag products
// span 2 standard deviations) standard deviations sigma / f of the wavelet.
//
// `out` must hold scalogram_dim_time() * fn * scalogram_n_layers() values.
// Throws an exception derived from std::exception on failure.
// The parameters fn, window_size and nthreads must be at least 1.
// Real: float or double.
template <typename Real>
void scalogram(const float *signal, int n, const ScalogramParams &params, Real *out);

// Batch processing: same output as scalogram() (up to small numerical
// differences), for signals of any length, and with limited memory.
//
// The signal is processed in overlapping batches. Of each batch, only the
// output that is not affected by the (artificial) batch boundaries is kept, so
// that the kept parts seamlessly cover the whole time axis.
//
// Differences to scalogram() are due to the discretization of the wavelet, which
// depends on the FFT size, and, for bands close to the Nyquist frequency, due to
// the cutoff of the wavelet in the frequency domain: it causes a slowly decaying
// tail in time, which extends beyond the overlap.
struct BatchPlan {
  std::size_t batch_size; // input samples per batch (including overlaps)
  std::size_t overlap;    // input samples discarded on each side of a batch
  std::size_t n_batches;  // 0 if max_batch_size is too small
};

// A signal of at most `max_batch_size` samples is processed in one go.
BatchPlan scalogram_batch_plan(std::size_t n, const ScalogramParams &params,
                               std::size_t max_batch_size);

// Copies `count` samples of the signal, starting at `begin`, into `buffer`.
// Called with increasing `begin`, but the requested ranges overlap.
typedef std::function<void(std::size_t begin, std::size_t count, float *buffer)> SignalReader;

// Called after each batch with the number of completely processed samples.
typedef std::function<void(std::size_t done)> ProgressCallback;

template <typename Real>
void scalogram_batch(const SignalReader &read, std::size_t n, const ScalogramParams &params,
                     const BatchPlan &plan, Real *out,
                     const ProgressCallback &progress = ProgressCallback());

#endif
