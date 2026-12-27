#' Fast continuous wavelet transform - Batch processing
#'
#' Performs a fast continuous wavelet transform on long sequences by sequentially
#' processing chunks (batches) of the input signal.
#' The result is the same as the one of [fcwt()] (up to small numerical
#' differences), but signals of any length can be processed, with limited memory.
#'
#' @details
#' [fcwt()] computes the result frequency by frequency and averages over time
#' on the fly (see its `y_sample_freq` argument), so the size of its output
#' is usually not the limiting factor. However, it performs Fourier transforms
#' over the *whole* input signal. This requires memory proportional to the
#' signal length (several single-precision complex copies of the signal,
#' zero-padded to the next power of two), and the signal length is limited to
#' \eqn{2^{30}} samples. For instance, a recording of 24 hours at a sampling
#' rate of 44100 Hz has about \eqn{3.8 \cdot 10^9} samples.
#'
#' This function splits up the input sequence into overlapping batches and
#' transforms each batch separately. The parts of a batch that are affected by
#' its (artificial) boundaries are discarded: they are covered by the
#' neighboring batches. So the output has the same dimensions as the output of
#' [fcwt()], and only the boundaries of the whole signal lead to
#' boundary effects (see `rm_coi`).
#'
#' The remaining differences to [fcwt()] are typically below 0.1%. They are larger
#' (single values can deviate by a few percent) for frequencies very close to the
#' Nyquist frequency `x_sample_freq / 2`: there, the wavelet is cut off in the
#' frequency domain, so it is not well localized in time.
#'
#' @param max_batch_size
#'  The maximal batch size (number of input samples) that is used for
#'  splitting up the input sequence. This limits the memory that is needed
#'  for the transform, which is up to about 45 bytes per sample of a batch (in
#'  addition to the memory for the signal and for the result).
#'  The default, \eqn{2^{23}} samples, amounts to less than 400 MB.
#'  Powers of two are the best choice: other sizes are zero-padded to the
#'  next power of two. Values above \eqn{2^{30}} are treated as \eqn{2^{30}}.
#'
#'  Signals that are not longer than `max_batch_size` are processed in one go.
#'
#'  Consecutive batches overlap by about `8 * sigma * x_sample_freq / freq_begin`
#'  samples (`10 * sigma * x_sample_freq / freq_begin` with `phase = TRUE`), so for
#'  low values of `freq_begin`, increase the batch size as far as your memory
#'  allows (see also the loss ratio reported with `progress_bar = TRUE`).
#'  An error is raised if the batch size is not larger than the overlap.
#'
#' @param progress_bar
#'  Monitoring progress can sometimes be useful when performing time consuming
#'  operations. Setting `progress_bar = TRUE` enables printing a progress
#'  bar to the console, printing the "loss ratio" and the number of batches.
#'  The loss ratio is a number
#'  between 0 and 1 and indicates how much of the batch computation has to be
#'  thrown away since batches overlap. The higher the batch size the smaller
#'  the loss ratio will be.
#'  Defaults to `FALSE`.
#'
#' @return
#'  The scalogram, in the same form as returned by [fcwt()].
#'
#' @inheritParams fcwt
#' @seealso [fcwt()]
#' @examples
#' fcwt_batch(
#'   ts_sin_sin,
#'   x_sample_freq = u(44.1, "kHz"),
#'   sigma = 10,
#'   y_sample_freq = u(100, "Hz"),
#'   freq_begin = u(100, "Hz"),
#'   freq_end = u(11000, "Hz"),
#'   n_freqs = 30
#' )
#'
#' @importFrom utils txtProgressBar setTxtProgressBar
#' @export
fcwt_batch <- function(x,
                       x_sample_freq,
                       sigma = 2 * pi,
                       y_sample_freq = 3 / sigma_res(sigma, freq_end)$time,
                       freq_begin = 2 * x_sample_freq / length(x),
                       freq_end = x_sample_freq / 2,
                       n_freqs =
                         # same default as fcwt() (see there)
                         3 * ceiling(
                           log(
                             du(freq_end / freq_begin),
                             base = 1 + sigma_freq_res_rel(sigma)
                           )
                         ),
                       freq_scale = c("log", "linear"),
                       phase = FALSE,
                       rm_coi = TRUE,
                       max_batch_size = 2^23,
                       n_threads = 2L,
                       progress_bar = FALSE) {
  stopifnot(is.numeric(x))
  stopifnot(is.numeric(n_freqs), n_freqs > 0)
  stopifnot(is.numeric(sigma), sigma > 0)
  stopifnot(is.numeric(n_threads), n_threads >= 1)
  stopifnot(is.numeric(max_batch_size), max_batch_size >= 1)

  x_sample_freq <- as_freq(x_sample_freq)
  freq_begin <- as_freq(freq_begin)
  freq_end <- as_freq(freq_end)
  # this needs to be after freq_begin, freq_end
  y_sample_freq <- as_freq(y_sample_freq)
  stopifnot(x_sample_freq > u(0, "Hz"))
  stopifnot(
    y_sample_freq > u(0, "Hz"),
    y_sample_freq <= x_sample_freq
  )
  stopifnot(freq_begin > u(0, "Hz"))
  stopifnot(freq_end > freq_begin)

  freq_scale <- match.arg(freq_scale)
  stopifnot(isTRUE(phase) || isFALSE(phase))
  stopifnot(isTRUE(rm_coi) || isFALSE(rm_coi))

  # aggregation window
  w <- wnd_from_target_sample_freq(y_sample_freq, x_sample_freq)

  signal_size <- length(x)

  plan <-
    fcwt_batch_plan(
      signal_size, hz(x_sample_freq), hz(freq_begin), hz(freq_end),
      as.integer(n_freqs), sigma, as.integer(w$size_n),
      freq_scale == "linear", phase, max_batch_size
    )
  batch_size <- plan[[1]]
  overlap <- plan[[2]]
  n_batches <- plan[[3]]

  if (n_batches < 1) {
    stop(paste0(
      "The batch size is too small: low frequencies cannot be detected. ",
      "To avoid that you can either increase the batch size or raise the ",
      "minimum frequency.\n",
      "Keeping the minimum frequency unchanged, you should have at least a batch size of: ",
      ceiling(2 * overlap / 0.25), "."
    ))
  }

  # part of each batch that is thrown away
  loss_ratio <- 2 * overlap / batch_size

  if (loss_ratio >= 0.3) {
    warning(paste0(
      "The loss ratio is quite high: ", format(loss_ratio), "\n",
      "Consider increasing the batch size to increase performance."
    ))
  }

  progress <- NULL
  if (progress_bar) {
    cat(paste0("Loss ratio: ", format(loss_ratio), "\n"))
    cat(paste0("Number of batches: ", n_batches, "\n"))

    pb <- txtProgressBar(min = 0, max = signal_size, style = 3)
    on.exit(close(pb))
    progress <- function(done) setTxtProgressBar(pb, done)
  }

  output <-
    fcwt_batch_raw(
      as.numeric(x),
      hz(x_sample_freq),
      hz(freq_begin), hz(freq_end),
      as.integer(n_freqs), sigma,
      as.integer(w$size_n),
      as.integer(n_threads),
      freq_scale == "linear",
      phase, rm_coi,
      max_batch_size,
      progress
    )

  sc_from_raw(
    output, signal_size, w, x_sample_freq,
    freq_begin, freq_end, n_freqs, freq_scale, sigma, phase
  )
}
