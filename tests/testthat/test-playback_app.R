test_that("null playback logs signals and rejects clipping/empty input", {
  pb <- new_playback("null")
  pb$play(c(0, 0.5, -0.5), 16000)
  expect_length(pb$log(), 1)
  expect_equal(pb$log()[[1]]$sr, 16000)
  expect_error(pb$play(c(0, 1.5), 16000), "clip")
  expect_error(pb$play(numeric(0), 16000), "non-empty")
  expect_error(new_playback("null", channel = 0), "positive")
})

test_that("device list parsing keeps outputs and flags ASIO", {
  json <- '[{"index":0,"name":"Mic","hostapi":"MME","max_output_channels":0,"default_samplerate":44100},
            {"index":1,"name":"RME Fireface","hostapi":"ASIO","max_output_channels":8,"default_samplerate":48000},
            {"index":2,"name":"Speakers","hostapi":"MME","max_output_channels":2,"default_samplerate":44100}]'
  d <- parse_audio_devices(json)
  expect_equal(d$name, c("RME Fireface", "Speakers"))
  expect_equal(d$asio, c(TRUE, FALSE))
})

test_that("self-check passes in software and plays the tone", {
  pb <- new_playback("null", sample_rate = 44100)
  res <- playback_self_check(pb)
  expect_true(res$ok)
  expect_length(pb$log(), 1)
  pb2 <- new_playback("null", sample_rate = 48000)
  expect_false(playback_self_check(pb2, samp_rate = 44100, play = FALSE)$ok)
})

test_that("check tone has the requested RMS", {
  w <- make_check_tone(duration = 1, samp_rate = 16000, rms_dbfs = -20)
  x <- w@left / 32768
  expect_equal(20 * log10(sqrt(mean(x^2))), -20, tolerance = 0.05)
})

test_that("python helper script ships with the package", {
  expect_true(nzchar(MusPerDiscrimination:::.asio_script()))
})

test_that("run_app helpers validate ids and list previous runs", {
  expect_true(MusPerDiscrimination:::valid_id("S01"))
  expect_false(MusPerDiscrimination:::valid_id(""))
  expect_false(MusPerDiscrimination:::valid_id("a b"))
  expect_false(MusPerDiscrimination:::valid_id("a_b"))

  out <- tempfile(); dir.create(out)
  expect_equal(nrow(MusPerDiscrimination:::list_runs(out)), 0)
  run_test("P1", "A", samples = "sampleA", n_trials = 8, engine = "levitt",
           observer = simulate_observer(seed = 1), output_dir = out)
  run_test("P2", "B", samples = "sampleA", n_trials = 8, engine = "levitt",
           task = "detection", observer = simulate_detection_observer(seed = 1),
           output_dir = out)
  runs <- MusPerDiscrimination:::list_runs(out)
  expect_setequal(runs$subject_id, c("P1", "P2"))
  expect_setequal(runs$task, c("recognition", "detection"))
})

test_that("shiny app object can be built", {
  skip_if_not_installed("shiny")
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), samples_dir = tempfile(), python = "nonexistent"))
  expect_s3_class(app, "shiny.appobj")
})

test_that("answer buttons carry shortcut hints and are tagged for the key handler", {
  skip_if_not_installed("shiny")
  for (task in c("recognition", "detection")) {
    for (lang in c("en", "de")) {
      txt <- response_button_text(task, lang)
      html <- as.character(MusPerDiscrimination:::.response_buttons(
        c("resp_a", "resp_b"), txt, "big-btn"))
      expect_true(regexpr("id=\"resp_a\"", html) < regexpr("id=\"resp_b\"", html))
      expect_equal(lengths(regmatches(html, gregexpr("resp-btn", html))), 2)
      expect_match(html, "(?s)btn-success.*?>A<", perl = TRUE)
      expect_match(html, "(?s)btn-danger.*?>L<", perl = TRUE)
    }
  }
  # Training buttons use the same helper and the same hints.
  html <- as.character(MusPerDiscrimination:::.response_buttons(
    c("tresp_a", "tresp_b"), c("x", "y"), "big-btn"))
  expect_match(html, "tresp_a")
  expect_match(html, "key-hint")
})

test_that("shortcut script is part of the app and uses a and l", {
  js <- MusPerDiscrimination:::.shortcut_js()
  expect_match(js, "left: 'a'", fixed = TRUE)
  expect_match(js, "right: 'l'", fixed = TRUE)
  expect_match(js, "e.repeat", fixed = TRUE)
  expect_match(js, "modal-open", fixed = TRUE)
})
