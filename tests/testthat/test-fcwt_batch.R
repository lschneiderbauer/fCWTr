batch_args <- list(
  ts_sin_440,
  x_sample_freq = 44100,
  freq_begin = 50,
  freq_end = 1000,
  n_freqs = 10,
  sigma = 1
)

test_that("fcwt_batch() is identical to fcwt() in the single-batch case", {
  expect_identical(do.call(fcwt_batch, batch_args), do.call(fcwt, batch_args))
})

test_that("fcwt_batch() agrees with fcwt() for several batches", {
  set.seed(1)
  # odd length: the last output window is incomplete
  x <- rnorm(60001) + sin(2 * pi * 440 * (1:60001) / 44100)
  args <- batch_args
  args[[1]] <- x

  for (y_sample_freq in c(44100, 441)) {
    for (freq_scale in c("log", "linear")) {
      for (rm_coi in c(TRUE, FALSE)) {
        a <- c(args, list(y_sample_freq = y_sample_freq, freq_scale = freq_scale,
                          rm_coi = rm_coi))
        ref <- do.call(fcwt, a)

        # (2^15: with FFTs that leave no room for zero-padding)
        for (max_batch_size in c(50000, 2^15)) {
          res <- do.call(fcwt_batch, c(a, max_batch_size = max_batch_size))

          expect_equal(attributes(res), attributes(ref))
          expect_identical(is.na(as.matrix(res)), is.na(as.matrix(ref)))
          # compare the largest deviation, so that errors at the seams of the
          # batches are not averaged out. (Not exact: the wavelet is
          # discretized depending on the size of the FFT.)
          dev <- max(abs(as.matrix(res) - as.matrix(ref)), na.rm = TRUE)
          expect_lt(dev, 2e-3 * max(as.matrix(ref), na.rm = TRUE))
        }
      }
    }
  }
})

test_that("the ends of the signal do not influence each other", {
  # the FFT is circular: a pulse at one end must not show up at the other end
  for (pos in c(1, 60000)) {
    x <- numeric(60000)
    x[pos] <- 1
    args <- batch_args
    args[[1]] <- x

    res <- as.matrix(do.call(
      fcwt_batch,
      c(args, y_sample_freq = 441, rm_coi = FALSE, max_batch_size = 2^15)
    ))
    other_end <- if (pos == 1) 301:600 else 1:300
    expect_lt(max(res[other_end, ]), 1e-3 * max(res))
  }
})

test_that("fcwt_batch progress bar does not err", {
  expect_no_error(
    capture.output(
      fcwt_batch(
        ts_sin_440,
        x_sample_freq = 44100,
        freq_begin = 50,
        freq_end = 1000,
        n_freqs = 10,
        sigma = 1,
        progress_bar = TRUE
      )
    )
  )
})

test_that("fcwt_batch should err if batch size is too small.", {
  expect_error(
    fcwt_batch(
      ts_sin_440,
      x_sample_freq = 44100,
      freq_begin = 50,
      freq_end = 1000,
      n_freqs = 10,
      sigma = 1,
      max_batch_size = 1000
    )
  )
})

test_that("fcwt_batch should warn if loss ratio is critical.", {
  expect_warning(
    fcwt_batch(
      ts_sin_440,
      x_sample_freq = 44100,
      freq_begin = 50,
      freq_end = 1000,
      n_freqs = 10,
      sigma = 1,
      max_batch_size = 12000
    )
  )
})

