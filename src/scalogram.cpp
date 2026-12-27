#include "scalogram.h"
#include "fcwt.h"
#include <algorithm>
#include <cmath>
#include <complex>
#include <vector>

void scalogram(const float *signal, int n, const ScalogramParams &params, double *out)
{
  const double fs = params.fs;
  const double sigma = params.sigma;
  const int fn = params.fn;
  const int window_size = params.window_size;
  const bool phase = params.phase;

  // The complex transform itself is never stored as a whole: every row is
  // processed as soon as it is computed (see the callback below).
  // n * fn can exceed the int range: compute sizes and indices in size_t.
  const int target_time_n = scalogram_dim_time(n, window_size);
  const size_t layer_size = (size_t)target_time_n * fn;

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
    double *out_mod = out + (size_t)f * target_time_n;

    if (window_size == 1) {
      // no pooling: avoid the overhead of the window loop
      // (separate loops, so that the compiler can vectorize them)
      if (phase) {
        for (int i = 0; i < n; i++) {
          double re = row[2 * (size_t)i];
          double im = row[2 * (size_t)i + 1];
          norm_buf[i] = re * re + im * im;
          out_mod[i] = std::sqrt(norm_buf[i]);
        }
      } else {
        for (int i = 0; i < n; i++) {
          double re = row[2 * (size_t)i];
          double im = row[2 * (size_t)i + 1];
          out_mod[i] = std::sqrt(re * re + im * im);
        }
      }
    } else for (int w = 0; w < target_time_n; w++) {
      double sum = 0;
      size_t begin = (size_t)w * window_size;
      size_t end = std::min(begin + window_size, (size_t)n);
      for (size_t i = begin; i < end; i++) {
        double re = row[2 * i];
        double im = row[2 * i + 1];
        double nrm = re * re + im * im;
        if (phase) norm_buf[i] = nrm;
        sum += nrm;
      }
      out_mod[w] = std::sqrt(sum / (double)(end - begin));
    }

    if (!phase) return;

    double *out_freq = out + layer_size + (size_t)f * target_time_n;
    double *out_coh = out + 2 * layer_size + (size_t)f * target_time_n;

    const double scale = scs.scales[f]; // = fs / f_c
    const double two_pi = 6.283185307179586476925286766559;

    // coherence: lag of two standard deviations of the wavelet,
    // the lag product b is attributed to its center b + lag / 2
    const long lag = std::max(1L, std::lround(2 * sigma * scale));
    const long half_lag = lag / 2;

    // demodulation of the frequency by the center frequency
    const double demod_re = std::cos(two_pi / scale);
    const double demod_im = -std::sin(two_pi / scale);

    for (int w = 0; w < target_time_n; w++) {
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
        out_freq[w] = params.missing;
      } else {
        double d_re = p_re * demod_re - p_im * demod_im;
        double d_im = p_re * demod_im + p_im * demod_re;
        out_freq[w] = fs * (1 / scale + std::atan2(d_im, d_re) / two_pi);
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
      out_coh[w] = (c_abs > 0) ?
        std::min(1.0, std::sqrt(c_re * c_re + c_im * c_im) / c_abs) :
        params.missing;
    }
  };

  fcwt.cwt(signal, n, &scs, process_row);
}
