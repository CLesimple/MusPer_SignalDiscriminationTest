sr_t <- 44100L

write_mono <- function(path, x, sr = sr_t) {
  w <- tuneR::Wave(left = as.integer(round(x * 32767)), samp.rate = sr,
                   bit = 16)
  tuneR::writeWave(w, path)
}

make_spec_samples <- function(noise_gain_db = 0) {
  root <- tempfile("spec_samples_")
  dir.create(file.path(root, "sX"), recursive = TRUE)
  t <- seq(0, 1, length.out = sr_t)
  soft <- 0.05 * sin(2 * pi * 1000 * t)
  write_mono(file.path(root, "sX", "sX_soft.wav"), soft)
  write_mono(file.path(root, "sX", "sX_loud.wav"), soft * 10)
  write_mono(file.path(root, "sX", "sX_noise.wav"),
             soft * 10^(noise_gain_db / 20))
  root
}

test_that("PSD of a sine peaks at its frequency with the right level", {
  t <- seq(0, 1, length.out = sr_t)
  x <- 0.5 * sin(2 * pi * 1000 * t)
  p <- MusPerDiscrimination:::.welch_psd(x, sr_t, nfft = 8192)
  expect_equal(p$freq[which.max(p$power)], 1000, tolerance = 0.01)
  expect_equal(10 * log10(sum(p$power)), 20 * log10(0.5 / sqrt(2)),
               tolerance = 0.02)
})

test_that("plot_stimulus_spectra summarises levels and writes files", {
  root <- make_spec_samples()
  out <- tempfile("spec_out_")
  res <- plot_stimulus_spectra(samples_dir = root, output_dir = out,
                               formats = "png", nfft = 4096)
  s <- res$summary
  expect_equal(nrow(s), 1)
  expect_equal(s$loud_minus_soft_db, 20, tolerance = 0.05)
  expect_equal(s$noise_minus_soft_db, 0, tolerance = 0.05)
  expect_equal(s$rms_soft_dbfs, 20 * log10(0.05 / sqrt(2)), tolerance = 0.05)
  expect_lt(s$inrange_mean_abs_dev_db, 0.5)
  expect_equal(s$env_cor, 1, tolerance = 1e-6)
  expect_true(file.exists(file.path(out, "sX_spectra.png")))
  expect_true(file.exists(file.path(out, "stimulus_match_summary.csv")))
})

test_that("a level offset in the noise shows up in the summary", {
  root <- make_spec_samples(noise_gain_db = 6)
  res <- plot_stimulus_spectra(samples_dir = root, output_dir = tempfile(),
                               nfft = 4096)
  s <- res$summary
  expect_equal(s$first10_noise_minus_soft_db, 6, tolerance = 0.1)
  expect_equal(s$last100_noise_minus_soft_db, 6, tolerance = 0.1)
  expect_true(is.finite(s$env_cor_ex_edges))
  expect_lt(s$first_sample_noise, 1e-3)
  expect_lt(s$last_sample_soft, 0.01)
  expect_equal(s$noise_minus_soft_db, 6, tolerance = 0.05)
  expect_gt(s$max_abs_dev_db, 5)
})

test_that("onset difference between noise and soft is reported", {
  root <- make_spec_samples()
  p <- file.path(root, "sX", "sX_noise.wav")
  w <- tuneR::readWave(p)
  x <- w@left / 32767
  x[1:441] <- x[1:441] * 4   # +12 dB in the first 10 ms
  write_mono(p, x)
  s <- plot_stimulus_spectra(samples_dir = root, output_dir = tempfile(),
                             nfft = 4096)$summary
  expect_equal(s$first10_noise_minus_soft_db, 12, tolerance = 0.2)
  expect_equal(s$last10_noise_minus_soft_db, 0, tolerance = 0.1)
})

test_that("a missing noise file is an error", {
  root <- make_spec_samples()
  unlink(file.path(root, "sX", "sX_noise.wav"))
  expect_error(plot_stimulus_spectra(samples_dir = root,
                                     output_dir = tempfile()))
})
