#include "scalogram.h"
#include "fcwt.h"
#include <algorithm>
#include <cmath>
#include <complex>
#include <stdexcept>
#include <vector>

namespace {

// Transforms a segment of the signal, and writes its output samples (windows)
// w_begin <= w < w_end into the rows starting at `row_offset` of `out`, which
// has `dim_time` rows in total.
template <typename Real>
void process_segment(const float *signal, int n, int min_fft_size,
                     const ScalogramParams &params,
                     int w_begin, int w_end,
                     Real *out, size_t dim_time, size_t row_offset)
{
  const double fs = params.fs;
  const double sigma = params.sigma;
  const int fn = params.fn;
  const int window_size = params.window_size;
  const bool phase = params.phase;

  // The complex transform itself is never stored as a whole: every row is
  // processed as soon as it is computed (see the callback below).
  // n * fn can exceed the int range: compute sizes and indices in size_t.
  const size_t layer_size = dim_time * fn;

  //Initialize a Morlet wavelet having sigma=sigma;
  Morlet morl(sigma);

  //Create the continuous wavelet transform object
  FCWT fcwt(&morl, params.nthreads);

  SCALETYPE st = params.linear ? FCWT_LINFREQS : FCWT_LOGSCALES;
  Scales scs(st, fs, params.f0, params.f1, fn);

  // |W|^2 of the current row, re-used by the phase computations.
  // (All complex arithmetic below is written out in real numbers: with
  // std::complex, compilers call slow library functions for multiplication
  // and absolute values, to handle infinities and NaNs.)
  std::vector<double> norm_buf(phase ? (size_t)n : 0);

  // Modulus (and window averaging), and phase information of one row (frequency)
  auto process_row = [&](int f, const std::complex<float> *row_c) {
    // interleaved real and imaginary parts
    const float *row = reinterpret_cast<const float *>(row_c);
    Real *out_mod = out + (size_t)f * dim_time + row_offset;

    if (phase) {
      // (needed for the whole segment, not only for the requested windows)
      for (int i = 0; i < n; i++) {
        double re = row[2 * (size_t)i];
        double im = row[2 * (size_t)i + 1];
        norm_buf[i] = re * re + im * im;
      }
    }

    if (window_size == 1) {
      // no pooling: avoid the overhead of the window loop
      // (so that the compiler can vectorize it)
      for (int i = w_begin; i < w_end; i++) {
        double re = row[2 * (size_t)i];
        double im = row[2 * (size_t)i + 1];
        out_mod[i - w_begin] = std::sqrt(re * re + im * im);
      }
    } else for (int w = w_begin; w < w_end; w++) {
      double sum = 0;
      size_t begin = (size_t)w * window_size;
      size_t end = std::min(begin + window_size, (size_t)n);
      for (size_t i = begin; i < end; i++) {
        double re = row[2 * i];
        double im = row[2 * i + 1];
        sum += re * re + im * im;
      }
      out_mod[w - w_begin] = std::sqrt(sum / (double)(end - begin));
    }

    if (!phase) return;

    Real *out_freq = out_mod + layer_size;
    Real *out_coh = out_mod + 2 * layer_size;

    const double scale = scs.scales[f]; // = fs / f_c
    const double two_pi = 6.283185307179586476925286766559;

    // coherence: lag of two standard deviations of the wavelet,
    // the lag product b is attributed to its center b + lag / 2
    const long lag = std::max(1L, std::lround(2 * sigma * scale));
    const long half_lag = lag / 2;

    // demodulation of the frequency by the center frequency
    const double demod_re = std::cos(two_pi / scale);
    const double demod_im = -std::sin(two_pi / scale);

    for (int w = w_begin; w < w_end; w++) {
      const long begin = (long)w * window_size;
      const long end = std::min(begin + (long)window_size, (long)n);

      // frequency: lag 1, the lag product b is attributed to b
      double p_re = 0, p_im = 0;
      for (long b = begin; b < std::min(end, (long)n - 1); b++) {
        double r0 = row[2 * b], i0 = row[2 * b + 1];
        double r1 = row[2 * b + 2], i1 = row[2 * b + 3];
        // W(b + 1) * conj(W(b))
        p_re += r1 * r0 + i1 * i0;
        p_im += i1 * r0 - r1 * i0;
      }
      if (p_re == 0 && p_im == 0) {
        out_freq[w - w_begin] = params.missing;
      } else {
        double d_re = p_re * demod_re - p_im * demod_im;
        double d_im = p_re * demod_im + p_im * demod_re;
        out_freq[w - w_begin] = fs * (1 / scale + std::atan2(d_im, d_re) / two_pi);
      }

      // coherence: lag products centered in the window,
      // i.e. b + half_lag in [begin, end), and b + lag < n
      double c_re = 0, c_im = 0, c_abs = 0;
      const long b0 = std::max(0L, begin - half_lag);
      const long b1 = std::min(end - half_lag, (long)n - lag);
      for (long b = b0; b < b1; b++) {
        double r0 = row[2 * b], i0 = row[2 * b + 1];
        double r1 = row[2 * (b + lag)], i1 = row[2 * (b + lag) + 1];
        c_re += r1 * r0 + i1 * i0;
        c_im += i1 * r0 - r1 * i0;
        c_abs += std::sqrt(norm_buf[b] * norm_buf[b + lag]);
      }
      out_coh[w - w_begin] = (c_abs > 0) ?
        std::min(1.0, std::sqrt(c_re * c_re + c_im * c_im) / c_abs) :
        params.missing;
    }
  };

  fcwt.cwt(signal, n, &scs, process_row, min_fft_size);
}

// Half widths of the cone of influence, in units of the standard deviation
// sigma / f of the wavelet in time (see scalogram.h).
const double COI_WIDTH = 2;
const double COI_WIDTH_COHERENCE = 3;

// Overlap of batches in the same units: how far a value depends on the signal
// around it. This is much larger than the cone of influence: the wavelet's
// (Gaussian) tail beyond 4 standard deviations is negligible compared to the
// numerical accuracy of the transform. The coherence depends on wavelet coefficients one
// more standard deviation away.
const double OVERLAP_WIDTH = 4;
const double OVERLAP_WIDTH_COHERENCE = 5;

// i-th of n evenly spaced values. (Computed in the same way as by R's seq(), so
// that the cone of influence is consistent with the frequencies there.)
double seq_value(double from, double to, int n, int i) {
  if (i == 0) return from;
  if (i == n - 1) return to;
  return from + i * ((to - from) / (n - 1));
}

// number of output samples at each boundary inside the cone of influence:
// output samples t = 1, 2, ... with t * f / output_sample_freq < width * sigma
size_t coi_n_rows(const ScalogramParams &params, int f, double width, size_t dim_time) {
  const double f_rel = scalogram_band_freq(params, f) / (params.fs / params.window_size);
  const double limit = width * params.sigma;
  if ((double)dim_time * f_rel < limit) return dim_time;
  size_t t = std::min((size_t)(limit / f_rel) + 1, dim_time);
  while (t > 0 && !((double)t * f_rel < limit)) t--;
  return t;
}

template <typename Real>
void remove_coi(const ScalogramParams &params, Real *out, size_t dim_time) {
  for (int layer = 0; layer < scalogram_n_layers(params.phase); layer++) {
    const double width = (layer == 2) ? COI_WIDTH_COHERENCE : COI_WIDTH;
    for (int f = 0; f < params.fn; f++) {
      Real *col = out + ((size_t)layer * params.fn + f) * dim_time;
      const size_t m = coi_n_rows(params, f, width, dim_time);
      std::fill(col, col + m, (Real)params.missing);
      std::fill(col + (dim_time - m), col + dim_time, (Real)params.missing);
    }
  }
}

} // namespace

double scalogram_band_freq(const ScalogramParams &params, int f) {
  return params.linear ?
    seq_value(params.f1, params.f0, params.fn, f) :
    std::exp(seq_value(std::log(params.f1), std::log(params.f0), params.fn, f));
}

template <typename Real>
void scalogram(const float *signal, int n, const ScalogramParams &params, Real *out)
{
  const size_t dim_time = scalogram_dim_time(n, params.window_size);
  process_segment(signal, n, 0, params, 0, (int)dim_time, out, dim_time, 0);
  if (params.rm_coi) remove_coi(params, out, dim_time);
}

BatchPlan scalogram_batch_plan(size_t n, const ScalogramParams &params, size_t max_batch_size)
{
  max_batch_size = std::min(max_batch_size, (size_t)FCWT_MAX_SIZE);
  if (n <= max_batch_size) return BatchPlan{n, 0, 1};

  // overlap and batch size are multiples of the window size, so that the
  // windows of all batches are aligned
  const size_t k = params.window_size;
  const double width = params.phase ? OVERLAP_WIDTH_COHERENCE : OVERLAP_WIDTH;
  const double f_min = scalogram_band_freq(params, params.fn - 1);
  const double overlap_windows = std::ceil(width * params.sigma * params.fs / f_min / k);
  // (can be huge: avoid an integer overflow)
  const double max_overlap = 1e15;
  const size_t overlap = (size_t)std::min(overlap_windows, max_overlap) * k;
  const size_t batch_size = max_batch_size / k * k;

  if (batch_size <= 2 * overlap) return BatchPlan{batch_size, overlap, 0};
  const size_t hop = batch_size - 2 * overlap;
  return BatchPlan{batch_size, overlap, (n + hop - 1) / hop};
}

template <typename Real>
void scalogram_batch(const SignalReader &read, size_t n, const ScalogramParams &params,
                     const BatchPlan &plan, Real *out, const ProgressCallback &progress)
{
  if (plan.n_batches < 1) {
    throw std::runtime_error("The batch size is too small.");
  }

  std::vector<float> buffer(plan.batch_size);

  if (plan.n_batches == 1) {
    read(0, n, buffer.data());
    scalogram(buffer.data(), (int)n, params, out);
    if (progress) progress(n);
    return;
  }

  const size_t k = params.window_size;
  const size_t dim_time = scalogram_dim_time(n, params.window_size);
  const size_t hop = plan.batch_size - 2 * plan.overlap;

  for (size_t i = 0; i < plan.n_batches; i++) {
    // the output for the samples [keep_begin, keep_end) is kept
    const size_t keep_begin = i * hop;
    const size_t keep_end = std::min(keep_begin + hop, n);
    // (the overlap can be larger than hop: not only the first batch is cut off)
    const size_t begin = keep_begin - std::min(plan.overlap, keep_begin);
    const size_t size = std::min(keep_end + plan.overlap, n) - begin;

    // The FFT-based convolution is circular: at the boundaries of the signal
    // (first and last batch), there must be enough zeros such that the other
    // end of the batch does not leak in.
    const size_t fft_size = std::min(size + plan.overlap, plan.batch_size);

    read(begin, size, buffer.data());
    process_segment(
      buffer.data(), (int)size, (int)fft_size, params,
      (int)((keep_begin - begin) / k), (int)scalogram_dim_time(keep_end - begin, params.window_size),
      out, dim_time, keep_begin / k
    );
    if (progress) progress(keep_end);
  }

  if (params.rm_coi) remove_coi(params, out, dim_time);
}

template void scalogram<float>(const float*, int, const ScalogramParams&, float*);
template void scalogram<double>(const float*, int, const ScalogramParams&, double*);
template void scalogram_batch<float>(const SignalReader&, size_t, const ScalogramParams&,
                                     const BatchPlan&, float*, const ProgressCallback&);
template void scalogram_batch<double>(const SignalReader&, size_t, const ScalogramParams&,
                                      const BatchPlan&, double*, const ProgressCallback&);
