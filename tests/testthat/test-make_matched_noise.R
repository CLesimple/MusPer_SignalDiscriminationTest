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
