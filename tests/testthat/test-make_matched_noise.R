test_that("matched noise preserves length and is finite", {
  sr <- 16000
  t  <- seq_len(sr) / sr
  x  <- 0.3 * sin(2 * pi * 220 * t) + 0.1 * sin(2 * pi * 880 * t)

  noise <- make_matched_noise(x, samp_rate = sr, seed = 1)

  expect_length(noise, length(x))
  expect_true(all(is.finite(noise)))
  expect_lt(max(abs(noise)), 1)   # no clipping
})

test_that("matched noise RMS-matches the input when requested", {
  sr <- 16000
  t  <- seq_len(sr) / sr
  x  <- 0.2 * sin(2 * pi * 330 * t)

  noise <- make_matched_noise(x, samp_rate = sr, rms_match = TRUE, seed = 5)

  in_rms  <- sqrt(mean(x^2))
  out_rms <- sqrt(mean(noise^2))
  expect_lt(abs(out_rms - in_rms) / in_rms, 0.15)
})

test_that("matched noise is reproducible with a fixed seed", {
  sr <- 16000
  t  <- seq_len(sr) / sr
  x  <- 0.2 * sin(2 * pi * 440 * t)

  a <- make_matched_noise(x, samp_rate = sr, seed = 11)
  b <- make_matched_noise(x, samp_rate = sr, seed = 11)
  expect_equal(a, b)
})

test_that("default vocoder range extends to 10 kHz", {
  expect_equal(formals(make_matched_noise)$freq_range, quote(c(64, 10000)))

  sr <- 44100
  set.seed(3)
  x <- 0.1 * stats::rnorm(sr)
  band_rms <- function(y, f1, f2) {
    f <- (seq_along(y) - 1) / length(y) * sr
    sqrt(sum(Mod(stats::fft(y))[f >= f1 & f < f2]^2))
  }
  wide <- make_matched_noise(x, samp_rate = sr, seed = 1)
  old <- make_matched_noise(x, samp_rate = sr, seed = 1,
                            freq_range = c(64, 8000))
  expect_gt(band_rms(wide, 8500, 9800), 0.3 * band_rms(x, 8500, 9800))
  expect_lt(band_rms(old, 8500, 9800), 0.01 * band_rms(x, 8500, 9800))
})
