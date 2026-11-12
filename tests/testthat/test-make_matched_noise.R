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

edge_test_signal <- function(sr = 16000, dur = 2) {
  set.seed(21)
  n <- sr * dur
  fade <- 0.1 * sr
  env <- c(0.5 - 0.5 * cos(pi * seq(0, 1, length.out = fade)),
           rep(1, n - 2 * fade),
           0.5 + 0.5 * cos(pi * seq(0, 1, length.out = fade)))
  0.05 * stats::rnorm(n) * env^2
}

short_rms_db <- function(v, sr, ms, last = FALSE) {
  m <- round(sr * ms / 1000)
  seg <- if (last) utils::tail(v, m) else utils::head(v, m)
  20 * log10(sqrt(mean(seg^2)))
}

test_that("edge matching makes the noise onset/offset follow the input", {
  sr <- 16000
  x <- edge_test_signal(sr)
  nz <- make_matched_noise(x, samp_rate = sr, seed = 1)
  for (ms in c(10, 100)) {
    expect_lt(abs(short_rms_db(nz, sr, ms) - short_rms_db(x, sr, ms)), 2)
    expect_lt(abs(short_rms_db(nz, sr, ms, TRUE) -
                    short_rms_db(x, sr, ms, TRUE)), 2)
  }
})

test_that("edge matching leaves the body bit-identical and zeroes the ends", {
  sr <- 16000
  x <- edge_test_signal(sr)
  on <- make_matched_noise(x, samp_rate = sr, seed = 1)
  off <- make_matched_noise(x, samp_rate = sr, seed = 1, edge_match = FALSE)
  n <- length(x)
  edge <- round(0.15 * sr)
  body <- (edge + 1):(n - edge)
  expect_identical(on[body], off[body])
  expect_false(identical(on[seq_len(edge)], off[seq_len(edge)]))
  expect_equal(on[1], 0)
  expect_equal(on[n], 0)
  expect_gt(abs(off[1]), 0)
  expect_lt(max(abs(diff(utils::head(on, 20)))), 0.01)
})

test_that("edge_ms controls the width of the treated region", {
  sr <- 16000
  x <- edge_test_signal(sr)
  off <- make_matched_noise(x, samp_rate = sr, seed = 1, edge_match = FALSE)
  on <- make_matched_noise(x, samp_rate = sr, seed = 1, edge_ms = 50)
  changed <- which(on != off)
  expect_lte(max(changed[changed < length(x) / 2]), round(0.05 * sr))
  expect_gte(min(changed[changed > length(x) / 2]), length(x) - round(0.05 * sr))
})
