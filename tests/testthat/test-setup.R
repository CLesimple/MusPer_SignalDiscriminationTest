make_samples <- function(dir, ids = c("s1", "s2"), noise = TRUE, rate = 44100,
                         stereo = FALSE) {
  for (id in ids) {
    d <- file.path(dir, id)
    dir.create(d, recursive = TRUE)
    x <- round(3000 * sin(2 * pi * 440 * seq(0, 0.2, 1 / rate)))
    args <- list(left = x, samp.rate = rate, bit = 16)
    if (stereo) args$right <- x
    w <- do.call(tuneR::Wave, args)
    tuneR::writeWave(w, file.path(d, paste0(id, "_loud.wav")))
    tuneR::writeWave(w, file.path(d, paste0(id, "_soft.wav")))
    if (noise) tuneR::writeWave(w, file.path(d, paste0(id, "_noise.wav")))
  }
  dir
}

with_cal_dir <- function(code) {
  old <- options(musper.calibration_dir = tempfile("cal"))
  on.exit(options(old))
  force(code)
}

test_that("required R packages match DESCRIPTION Imports", {
  desc <- system.file("DESCRIPTION", package = "MusPerDiscrimination")
  skip_if(!nzchar(desc))
  imports <- strsplit(read.dcf(desc, "Imports")[1, 1], "[,\n ]+")[[1]]
  imports <- setdiff(imports[nzchar(imports)],
                     c("stats", "utils", "tools", "methods"))
  expect_setequal(MusPerDiscrimination:::.musper_required_pkgs, imports)
})

test_that("check_setup passes for a complete samples folder (no audio)", {
  with_cal_dir({
    sd <- make_samples(tempfile("samples"))
    res <- check_setup(samples_dir = sd, audio = FALSE, print = FALSE)
    expect_s3_class(res, "musper_setup_check")
    expect_named(res, c("category", "check", "status", "detail", "fix"))
    expect_false(any(res$status == "fail"))
    expect_equal(res$status[res$category == "python"], "skip")
    expect_equal(res$status[res$check == "Calibration record"], "warn")
    expect_equal(res$status[res$check == "Stimulus format"], "ok")
  })
})

test_that("a missing _noise.wav is reported with a fix", {
  with_cal_dir({
    sd <- make_samples(tempfile("samples"), noise = FALSE)
    res <- check_setup(samples_dir = sd, audio = FALSE, print = FALSE)
    bad <- res[res$check == "sample s1", ]
    expect_equal(bad$status, "fail")
    expect_match(bad$detail, "s1_noise.wav")
    expect_match(bad$fix, "make_all_matched_noise")
  })
})

test_that("empty, stereo and mixed-rate stimuli are flagged", {
  with_cal_dir({
    empty <- tempfile("samples"); dir.create(empty)
    res <- check_setup(samples_dir = empty, audio = FALSE, print = FALSE)
    expect_equal(res$status[res$check == "Sample folders"], "fail")

    st <- make_samples(tempfile("samples"), stereo = TRUE)
    res <- check_setup(samples_dir = st, audio = FALSE, print = FALSE)
    expect_match(res$detail[res$check == "Stimulus format"], "not mono")

    mixed <- make_samples(tempfile("samples"), ids = "a", rate = 44100)
    make_samples(mixed, ids = "b", rate = 48000)
    res <- check_setup(samples_dir = mixed, audio = FALSE, print = FALSE)
    expect_match(res$detail[res$check == "Stimulus format"], "mixed sample rates")
  })
})

test_that("a stored calibration is reported", {
  with_cal_dir({
    cal <- create_calibration(calibration_wav_path(), device = "ASIO Test")
    save_calibration(cal)
    sd <- make_samples(tempfile("samples"))
    res <- check_setup(samples_dir = sd, audio = FALSE, print = FALSE)
    row <- res[res$check == "Calibration record", ]
    expect_equal(row$status, "ok")
    expect_match(row$detail, "ASIO Test")
  })
})

test_that("results directory must be writable", {
  with_cal_dir({
    sd <- make_samples(tempfile("samples"))
    ok <- check_setup(samples_dir = sd, audio = FALSE,
                      output_dir = tempfile("out"), print = FALSE)
    expect_equal(ok$status[ok$check == "Results directory"], "ok")
  })
})

test_that("a missing Python executable fails with install instructions", {
  with_cal_dir({
    sd <- make_samples(tempfile("samples"))
    res <- check_setup(python = "definitely-not-a-python", samples_dir = sd,
                       print = FALSE)
    row <- res[res$check == "Python executable", ]
    expect_equal(row$status, "fail")
    expect_match(row$fix, "python.org")
  })
})

test_that("python report parsing covers packages, ASIO and RME", {
  chk <- MusPerDiscrimination:::.check_python_report
  status <- function(res, check) res$status[res$check == check]
  rows <- function(l) do.call(rbind, l)

  good <- list(python = "3.10.4",
               packages = list(numpy = "1.26", sounddevice = "0.4.6"),
               errors = structure(list(), names = character()),
               hostapis = c("MME", "ASIO"),
               devices = data.frame(index = 3, name = "ASIO Fireface USB",
                                    hostapi = "ASIO", max_output_channels = 18,
                                    stringsAsFactors = FALSE))
  res <- rows(chk(good, device = "Fireface", exe = "python"))
  expect_false(any(res$status == "fail"))
  expect_equal(status(res, "RME device"), "ok")
  expect_equal(status(res, "ASIO device 'Fireface'"), "ok")

  res <- rows(chk(good, device = "Other card", exe = "python"))
  expect_equal(status(res, "ASIO device 'Other card'"), "fail")

  no_pkg <- good
  no_pkg$packages <- list(numpy = "1.26", sounddevice = NULL)
  no_pkg$errors <- list(sounddevice = "ModuleNotFoundError: no module")
  res <- rows(chk(no_pkg, exe = "python"))
  expect_equal(status(res, "Python package sounddevice"), "fail")
  expect_match(res$fix[res$check == "Python package sounddevice"],
               "install_python_deps")
  expect_false("ASIO host API" %in% res$check)

  no_asio <- good
  no_asio$hostapis <- c("MME", "Windows WASAPI")
  res <- rows(chk(no_asio, exe = "python"))
  expect_equal(status(res, "ASIO host API"), "fail")

  not_rme <- good
  not_rme$devices$name <- "ASIO Generic Driver"
  res <- rows(chk(not_rme, exe = "python"))
  expect_equal(status(res, "RME device"), "warn")

  old <- good
  old$python <- "3.6.8"
  res <- rows(chk(old, exe = "python"))
  expect_equal(status(res, "Python executable"), "fail")
})

test_that("check_setup talks to a real Python when one is available", {
  py <- MusPerDiscrimination:::.resolve_python(
    MusPerDiscrimination:::.musper_python(NULL))
  skip_if(!nzchar(py), "no Python on PATH")
  with_cal_dir({
    sd <- make_samples(tempfile("samples"))
    res <- check_setup(samples_dir = sd, print = FALSE)
    expect_equal(res$status[res$check == "Python executable"], "ok")
    expect_true(all(c("Python package numpy", "Python package sounddevice") %in%
                      res$check))
  })
})

test_that("the report prints status tags and fix hints", {
  with_cal_dir({
    sd <- make_samples(tempfile("samples"), noise = FALSE)
    res <- check_setup(samples_dir = sd, audio = FALSE, print = FALSE)
    out <- paste(capture.output(print(res)), collapse = "\n")
    expect_match(out, "\\[FAIL\\]")
    expect_match(out, "-> make_all_matched_noise")
    expect_match(out, "must be fixed before testing")
    good <- make_samples(tempfile("samples"))
    out <- paste(capture.output(
      check_setup(samples_dir = good, audio = FALSE)), collapse = "\n")
    expect_match(out, "Ready for testing")
  })
})

test_that("requirements file and installer script ship with the package", {
  req <- python_requirements_path()
  txt <- readLines(req)
  expect_true(any(grepl("^numpy", txt)))
  expect_true(any(grepl("^sounddevice", txt)))
  expect_true(nzchar(system.file("python", "check_env.py",
                                 package = "MusPerDiscrimination")))
  expect_true(nzchar(system.file("scripts", "setup_new_pc.R",
                                 package = "MusPerDiscrimination")))
  expect_error(install_python_deps("definitely-not-a-python"),
               "Python executable not found")
})
