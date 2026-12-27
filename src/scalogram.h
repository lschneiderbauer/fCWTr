// Pooled scalogram (modulus and phase information) based on the fCWT library.
//
// This file and scalogram.cpp must not depend on R: they are meant to be
// shared between the R package and other front ends. The R interface is in
// interface_fcwt.cpp.

#ifndef SCALOGRAM_H
#define SCALOGRAM_H

#include <cstddef>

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
  double missing;  // value for undefined phase quantities (e.g. a NaN)
};

// Number of time steps after pooling a signal of length n.
inline int scalogram_dim_time(int n, int window_size) {
  // (integer ceil division: a float cannot represent large n exactly)
  return (int)(((std::size_t)n + window_size - 1) / window_size);
}

// Number of layers of the output.
inline int scalogram_n_layers(bool phase) {
  return phase ? 3 : 1;
}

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
// `out` must hold scalogram_dim_time() * fn * scalogram_n_layers() values.
// Throws an exception derived from std::exception on failure.
// The parameters fn, window_size and nthreads must be at least 1.
void scalogram(const float *signal, int n, const ScalogramParams &params, double *out);

#endif
