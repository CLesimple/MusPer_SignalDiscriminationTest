train_loader <- function(sr = 16000, peak = 0.5) {
  make <- function(freq) {
    t <- (seq_len(sr / 2) - 1) / sr
    tuneR::Wave(left = as.integer(round(peak * sin(2 * pi * freq * t) * 32767)),
                samp.rate = sr, bit = 16)
  }
  function(id, type) {
    switch(type, loud = make(220), music = make(330), noise = make(440))
  }
}

four <- c("sampleA", "sampleB", "sampleC", "sampleD")

test_that("recognition plan: one trial per sample, both stimuli present", {
  for (n in c(1, 3, 4)) {
    p <- MusPerDiscrimination:::.training_plan("recognition", four[seq_len(n)])
    expect_equal(nrow(p), max(n, 2))
    expect_true(all(c("music", "noise") %in% p$stimulus))
    expect_false(any(p$catch))
    if (n > 1) expect_setequal(p$sample, four[seq_len(n)])
  }
  p4 <- MusPerDiscrimination:::.training_plan("recognition", four)
  expect_equal(sum(p4$stimulus == "music"), 2)
})

test_that("detection plan: one cue trial, then one catch trial", {
  p <- MusPerDiscrimination:::.training_plan("detection", four)
  expect_equal(nrow(p), 2)
  expect_equal(p$catch, c(FALSE, TRUE))
})

test_that("training plays the soft part at the training gain and gives feedback", {
  pb <- new_playback("null")
  t <- training_new("T1", "c", four, task = "recognition", level_db = 10,
                    playback = pb, stimulus_loader = train_loader(peak = 0.1),
                    language = "de")
  n <- 0
  while (!is.null(tr <- training_next(t))) {
    n <- n + 1
    expect_equal(tr$level_db, 10)
    training_play(t)
    fb <- training_answer(t, tr$stimulus)
    expect_true(fb$correct)
    expect_true(fb$feedback %in% c("training_fb_music", "training_fb_noise"))
  }
  expect_equal(n, 4)
  expect_length(pb$log(), 4)
  expect_true(all(vapply(pb$log(), function(z) max(abs(z$x)), numeric(1)) <= 1))
  expect_equal(nrow(training_results(t)), 4)
})

test_that("default training gain is -5 dB (soft part clearly softer than loud)", {
  expect_equal(eval(formals(training_new)$level_db), -5)
  expect_equal(eval(formals(run_training)$level_db), -5)
  expect_equal(eval(formals(run_test)$training_level_db), -5)
  t <- training_new("T1", "c", "sampleA", stimulus_loader = train_loader())
  expect_equal(training_next(t)$level_db, -5)
})

test_that("training gain is capped so the soft part cannot clip", {
  t <- training_new("T1", "c", "sampleA", level_db = 30,
                    stimulus_loader = train_loader(peak = 0.5))
  tr <- training_next(t)
  expect_lt(tr$level_db, 30)
  expect_lte(0.5 * 10^(tr$level_db / 20), 1)
})

test_that("wrong answers are flagged and detection feedback is cue-specific", {
  t <- training_new("T1", "c", "sampleA", task = "detection",
                    stimulus_loader = train_loader())
  tr <- training_next(t)
  expect_false(tr$catch)
  fb <- training_answer(t, "no")
  expect_false(fb$correct)
  expect_equal(fb$feedback, "training_fb_cue")
  tr <- training_next(t)
  expect_true(tr$catch)
  fb <- training_answer(t, "no")
  expect_true(fb$correct)
  expect_equal(fb$feedback, "training_fb_nocue")
  expect_null(training_next(t))
  expect_error(training_answer(t, "yes"), "No pending")
})

test_that("training is saved separately and flagged, never as a run", {
  out <- tempfile("musper_train_"); dir.create(out)
  res <- run_training("T2", "c", samples = four, task = "recognition",
                      observer = simulate_observer(seed = 1),
                      stimulus_loader = train_loader(), output_dir = out)
  expect_equal(nrow(res$history), 4)
  expect_true(all(res$history$training))
  expect_true(file.exists(res$file))
  expect_match(basename(res$file), "_training\\.csv$")
  expect_equal(nrow(MusPerDiscrimination:::list_runs(out)), 0)
  back <- utils::read.csv(res$file)
  expect_true(all(back$training))

  none <- run_training("T2", "c", samples = "sampleA", task = "detection",
                       observer = simulate_detection_observer(seed = 1),
                       stimulus_loader = train_loader(), output_dir = NULL)
  expect_null(none$file)
  expect_equal(nrow(none$history), 2)
})

test_that("run_test(training = TRUE) keeps training out of history/summary", {
  out <- tempfile("musper_train_"); dir.create(out)
  res <- run_test("T3", "c", samples = c("sampleA", "sampleB"), n_trials = 6,
                  engine = "levitt", observer = simulate_observer(seed = 2),
                  stimulus_loader = train_loader(), output_dir = out,
                  training = TRUE, language = "de")
  expect_equal(nrow(res$training$history), 2)
  expect_false("training" %in% names(res$history))
  expect_equal(nrow(res$history), 12)
  expect_equal(nrow(res$summary), 2)
  expect_length(list.files(out, pattern = "_training\\.csv$"), 1)
  expect_length(list.files(out, pattern = "_history\\.csv$"), 1)

  plain <- run_test("T4", "c", samples = "sampleA", n_trials = 6,
                    engine = "levitt", observer = simulate_observer(seed = 2),
                    stimulus_loader = train_loader(), output_dir = out)
  expect_null(plain$training)
})

test_that("training texts exist in English and German", {
  for (lang in c("en", "de")) {
    for (key in c("training", "training_intro_recognition",
                  "training_intro_detection", "training_start",
                  "training_example", "training_correct", "training_incorrect",
                  "training_fb_music", "training_fb_noise", "training_fb_cue",
                  "training_fb_nocue", "training_next", "training_done",
                  "training_saved")) {
      expect_true(nzchar(musper_text(key, lang)), info = paste(lang, key))
    }
  }
  expect_match(musper_text("training_correct", "de"), "Richtig")
})

test_that("app builds with the training screen", {
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), samples_dir = tempfile(), language = "de"))
  expect_s3_class(app, "shiny.appobj")
})
