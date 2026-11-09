make_cal_wav <- function(dir, rms_dbfs = -20) {
  path <- file.path(dir, "cal.wav")
  make_calibration_signal(samples_dir = tempfile(), duration = 2,
                          samp_rate = 16000, rms_dbfs = rms_dbfs,
                          output = path)
  path
}

test_that("calibration signal has the requested RMS, is mono and unclipped", {
  w <- make_calibration_signal(samples_dir = tempfile(), duration = 2,
                               samp_rate = 16000, rms_dbfs = -20)
  x <- w@left / 32768
  expect_false(w@stereo)
  expect_equal(w@samp.rate, 16000)
  expect_equal(20 * log10(sqrt(mean(x^2))), -20, tolerance = 0.05)
  expect_lt(max(abs(x)), 0.99)
  expect_true(check_wave(w, samp_rate = 16000, bit = 16)$ok)
  expect_false(check_wave(w, samp_rate = 44100)$ok)
})

test_that("calibration signal follows the long-term spectrum of the samples", {
  dir <- tempfile(); dir.create(file.path(dir, "s1"), recursive = TRUE)
  sr <- 16000
  t <- (seq_len(sr * 2) - 1) / sr
  tone <- 0.3 * sin(2 * pi * 500 * t)
  tuneR::writeWave(tuneR::Wave(left = as.integer(round(tone * 32767)),
                               samp.rate = sr, bit = 16),
                   file.path(dir, "s1", "s1_soft.wav"))
  w <- make_calibration_signal(samples_dir = dir, duration = 2, samp_rate = sr)
  sp <- Mod(stats::fft(w@left / 32768))[1:(sr)]
  f <- (0:(sr - 1)) / 2
  band <- function(lo, hi) sum(sp[f >= lo & f < hi]^2)
  expect_gt(band(400, 600), 10 * band(3000, 3200))
})

test_that("calibration signal is reproducible and restores the RNG state", {
  set.seed(99); a <- runif(1)
  set.seed(99)
  w1 <- make_calibration_signal(samples_dir = tempfile(), duration = 1,
                                samp_rate = 8000)
  b <- runif(1)
  w2 <- make_calibration_signal(samples_dir = tempfile(), duration = 1,
                                samp_rate = 8000)
  expect_equal(a, b)
  expect_identical(w1@left, w2@left)
})

test_that("calibration anchors dB SPL to the digital RMS", {
  dir <- tempfile(); dir.create(dir)
  path <- make_cal_wav(dir, rms_dbfs = -20)
  cal <- create_calibration(path, meter_db = 65, operator = "CL",
                            device = "RME ASIO", channel = 1,
                            sample_rate = 16000, gain_notes = "gain -10")
  expect_s3_class(cal, "musper_calibration")
  expect_equal(cal$offset_db, 65 - 20 * log10(cal$ref_rms))
  # -20 dBFS RMS signal <-> 65 dB(A) => dBFS 0 <-> 85 dB(A)
  expect_equal(cal$offset_db, 85, tolerance = 0.05)
  # gain to present the cal level itself is unity
  expect_equal(db_to_gain(65, cal), 1)
})

test_that("calibration persists, loads the newest, and keeps history", {
  dir <- tempfile(); dir.create(dir)
  path <- make_cal_wav(dir)
  expect_null(load_calibration(file.path(dir, "store")))

  c1 <- create_calibration(path, 65, "A", "RME", 1, 16000, "g1")
  c1$id <- "cal_20260101_100000"
  save_calibration(c1, file.path(dir, "store"))
  c2 <- create_calibration(path, 64.5, "B", "RME", 1, 16000, "g2")
  c2$id <- "cal_20260201_100000"
  save_calibration(c2, file.path(dir, "store"))

  cur <- load_calibration(file.path(dir, "store"))
  expect_equal(cur$id, "cal_20260201_100000")
  expect_equal(cur$operator, "B")
  expect_equal(cur$offset_db, c2$offset_db)
  expect_equal(cur$wav_md5, unname(tools::md5sum(path)))
  expect_s3_class(cur, "musper_calibration")

  hist <- list_calibrations(file.path(dir, "store"))
  expect_equal(hist$id, c("cal_20260201_100000", "cal_20260101_100000"))
  expect_error(save_calibration(c2, file.path(dir, "store")), "already exists")
})

test_that("check_calibration blocks on missing calibration or changed setup", {
  dir <- tempfile(); dir.create(dir)
  path <- make_cal_wav(dir)
  cal <- create_calibration(path, 65, "A", "RME", 2, 16000)

  expect_false(check_calibration(NULL)$ok)
  expect_true(check_calibration(cal, "RME", 2, 16000, path)$ok)
  expect_match(check_calibration(cal, "Other", 2, 16000)$problems, "Device")
  expect_match(check_calibration(cal, "RME", 1, 16000)$problems, "Channel")
  expect_match(check_calibration(cal, "RME", 2, 44100)$problems, "Sample rate")
  chk <- check_calibration(cal, "X", 9, 48000)
  expect_length(chk$problems, 3)

  other <- file.path(dir, "other.wav")
  make_calibration_signal(samples_dir = tempfile(), duration = 1,
                          samp_rate = 16000, seed = 2, output = other)
  expect_match(check_calibration(cal, wav_path = other)$problems,
               "WAV differs")
})

test_that("calibration id and SPL are written to the outputs", {
  dir <- tempfile(); dir.create(dir)
  path <- make_cal_wav(dir)
  cal <- create_calibration(path, 65, "A", "RME", 1, 16000)
  loader <- function(id, type) {
    sr <- 16000
    t <- (seq_len(sr / 2) - 1) / sr
    tuneR::Wave(left = as.integer(round(0.1 * sin(2 * pi * 300 * t) * 32767)),
                samp.rate = sr, bit = 16)
  }
  res <- run_test("S20", "c", samples = "sampleA", n_trials = 10,
                  engine = "levitt", observer = simulate_observer(seed = 1),
                  calibration = cal, stimulus_loader = loader,
                  output_dir = tempfile())
  expect_true(all(res$history$calibration_id == cal$id))
  expect_equal(res$summary$calibration_id, cal$id)
  rms <- 0.1 / sqrt(2)
  expect_equal(res$summary$threshold_spl_db - res$summary$threshold_db,
               cal$offset_db + 20 * log10(rms), tolerance = 0.05)
})

test_that("calibration_wav_path generates a stable file when none is shipped", {
  dir <- tempfile()
  p1 <- calibration_wav_path(dir)
  expect_true(file.exists(p1))
  expect_equal(unname(tools::md5sum(calibration_wav_path(dir))),
               unname(tools::md5sum(p1)))
})
