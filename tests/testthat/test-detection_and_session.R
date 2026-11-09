synthetic_loader <- function(sr = 16000, peak = 0.5) {
  make <- function(freq) {
    t <- (seq_len(sr / 2) - 1) / sr
    tuneR::Wave(left = as.integer(round(peak * sin(2 * pi * freq * t) * 32767)),
                samp.rate = sr, bit = 16)
  }
  function(id, type) {
    switch(type, loud = make(220), music = make(330), noise = make(440))
  }
}

test_that("detection run writes catch trials, task and FA-corrected summary", {
  out <- tempfile("musper_det_"); dir.create(out)
  res <- run_test(
    subject_id = "S10", condition = "progA", samples = c("sampleA", "sampleB"),
    task = "detection", engine = "questplus",
    observer = simulate_detection_observer(true_threshold = -20, fa_rate = 0.05,
                                           seed = 11),
    output_dir = out, n_trials = 40, catch_rate = 0.25
  )

  expect_equal(nrow(res$history), 80)
  expect_true(all(res$history$task == "detection"))
  per_sample <- split(res$history, res$history$sample)
  for (h in per_sample) {
    expect_equal(sum(h$catch), 10)
    expect_false(h$catch[h$trial == 1])
    expect_true(all(is.na(h$level_db[h$catch])))
    expect_true(all(h$stimulus[h$catch] == "none"))
    expect_true(all(h$response %in% c("yes", "no")))
  }
  expect_true(all(c("hit_rate", "fa_rate", "guess_used", "n_catch", "task",
                    "calibration_id") %in% names(res$summary)))
  expect_true(all(res$summary$n_catch == 10))
  expect_true(all(is.finite(res$summary$threshold_db)))
  expect_lt(abs(mean(res$summary$threshold_db) - (-20)), 12)
})

test_that("detection threshold is lower than recognition-style guess correction would give", {
  # With a high false-alarm rate the guess rate must be raised, not ignored.
  set.seed(2)
  s <- MusPerDiscrimination:::session_new(
    "S11", "c", "sampleA", task = "detection", n_trials = 40, catch_rate = 0.3)
  obs <- simulate_detection_observer(true_threshold = -30, fa_rate = 0.5,
                                     seed = 5)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    resp <- MusPerDiscrimination:::.observer_response(obs, "detection", tr,
                                                      c("yes", "no"))
    MusPerDiscrimination:::session_answer(s, resp)
  }
  summ <- MusPerDiscrimination:::session_results(s)$summary
  expect_gt(summ$guess_used, 0.2)
  expect_gt(summ$fa_rate, 0.2)
})

test_that("catch_rate = 0 warns for detection", {
  expect_warning(
    MusPerDiscrimination:::session_new("S", "c", "sampleA", task = "detection",
                                       catch_rate = 0),
    "false alarms")
})

test_that("observer task must match the requested task", {
  expect_error(
    run_test("S", "c", samples = "sampleA", task = "detection",
             observer = simulate_observer(), output_dir = tempdir()),
    "recognition")
})

test_that("detection observer: P(yes) on catch trials equals fa_rate", {
  obs <- simulate_detection_observer(fa_rate = 0.2, seed = 1)
  r <- mean(vapply(seq_len(4000), function(i) obs(0, present = FALSE),
                   logical(1)))
  expect_gt(r, 0.16)
  expect_lt(r, 0.24)
  expect_equal(attr(obs, "task"), "detection")
})

test_that("recognition history has the new columns and balanced stimuli", {
  out <- tempfile("musper_rec_"); dir.create(out)
  res <- run_test("S12", "c", samples = "sampleA", n_trials = 20,
                  observer = simulate_observer(seed = 3), output_dir = out)
  expect_true(all(c("subject_id", "condition", "task", "response", "catch",
                    "calibration_id") %in% names(res$history)))
  expect_equal(sum(res$history$stimulus == "music"), 10)
  expect_false(any(res$history$catch))
  # response_correct is consistent with response vs stimulus
  expect_equal(res$history$response_correct,
               res$history$response == res$history$stimulus)
})

test_that("real-listener path plays loud+soft through the null backend", {
  out <- tempfile("musper_play_"); dir.create(out)
  pb <- new_playback("null")
  loader <- synthetic_loader(peak = 0.5)
  answered <- 0
  responder <- function(task, labels, trial) {
    answered <<- answered + 1
    labels[1]
  }
  res <- run_test("S13", "c", samples = "sampleA", n_trials = 6,
                  playback = pb, responder = responder, output_dir = out,
                  stimulus_loader = loader, engine = "levitt")
  expect_equal(answered, 6)
  logged <- pb$log()
  expect_length(logged, 6)
  # loud (8000) + soft (8000) samples, gapless, never clipping
  expect_true(all(vapply(logged, function(z) length(z$x), numeric(1)) == 16000))
  expect_true(all(vapply(logged, function(z) max(abs(z$x)), numeric(1)) <= 1))
})

test_that("detection catch trials play the loud part followed by silence", {
  pb <- new_playback("null")
  s <- MusPerDiscrimination:::session_new(
    "S", "c", "sampleA", task = "detection", n_trials = 10, catch_rate = 0.3,
    playback = pb, stimulus_loader = synthetic_loader())
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    MusPerDiscrimination:::session_play(s)
    MusPerDiscrimination:::session_answer(s, "no")
  }
  logged <- pb$log()
  expect_length(logged, 10)
  catch_idx <- which(MusPerDiscrimination:::session_results(s)$history$catch)
  expect_length(catch_idx, 3)
  for (i in catch_idx) {
    soft_part <- logged[[i]]$x[8001:16000]
    expect_true(all(soft_part == 0))
  }
})

test_that("levels never clip the soft part (headroom)", {
  pb <- new_playback("null")
  loader <- synthetic_loader(peak = 0.9)
  res <- run_test("S14", "c", samples = "sampleA", n_trials = 30,
                  engine = "levitt", playback = pb,
                  responder = function(task, labels, trial) labels[1],
                  output_dir = tempfile(), stimulus_loader = loader)
  # always answering "music" drives the level up; it must stop at the headroom
  expect_lte(max(res$history$level_db), floor(-20 * log10(0.9 * 32767 / 32768)) )
  expect_true(all(vapply(pb$log(), function(z) max(abs(z$x)), numeric(1)) <= 1))
})
