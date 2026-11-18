run_stop <- function(task = "recognition", engine = "questplus", seed = 1,
                     samples = c("a", "b"), ...) {
  set.seed(seed)
  obs <- if (task == "detection") {
    simulate_detection_observer(true_threshold = -20, seed = seed)
  } else {
    simulate_observer(true_threshold = -12, slope = 0.5, seed = seed)
  }
  run_test("S", "c", samples = samples, task = task, engine = engine,
           observer = obs, output_dir = tempfile(), ...)
}

test_that("fixed n_trials stays the default and reports reason 'fixed'", {
  res <- run_stop(n_trials = 12)
  expect_true(all(res$summary$n_trials == 12))
  expect_true(all(res$summary$n_trials_max == 12))
  expect_true(all(res$summary$stop_reason == "fixed"))
  expect_true(all(c("threshold_sd", "stop_reason", "n_trials_max") %in%
                    names(res$summary)))
})

test_that("QUEST+ stops early once the posterior SD target is met", {
  res <- run_stop(n_trials = 60, adaptive_stop = TRUE, min_trials = 20,
                  stop_sd = 3)
  expect_true(any(res$summary$stop_reason == "criterion"))
  crit <- res$summary[res$summary$stop_reason == "criterion", ]
  expect_true(all(crit$n_trials >= 20 & crit$n_trials < 60))
  expect_true(all(crit$threshold_sd < 4))
  expect_equal(nrow(res$history), sum(res$summary$n_trials))
})

test_that("an unreachable target runs to the cap", {
  res <- run_stop(n_trials = 25, adaptive_stop = TRUE, min_trials = 10,
                  stop_sd = 0.01)
  expect_true(all(res$summary$stop_reason == "cap"))
  expect_true(all(res$summary$n_trials == 25))
})

test_that("min_trials is respected", {
  res <- run_stop(n_trials = 50, adaptive_stop = TRUE, min_trials = 30,
                  stop_sd = 50)
  expect_true(all(res$summary$n_trials == 30))
  expect_true(all(res$summary$stop_reason == "criterion"))
})

test_that("Levitt stops after the requested number of reversals", {
  res <- run_stop(engine = "levitt", n_trials = 80, adaptive_stop = TRUE,
                  min_trials = 10, stop_reversals = 6)
  expect_true(all(res$summary$stop_reason == "criterion"))
  expect_true(all(res$summary$n_trials < 80))
  expect_true(all(is.na(res$summary$threshold_sd)))
})

test_that("detection counts catch trials towards the total", {
  res <- run_stop(task = "detection", n_trials = 40, adaptive_stop = TRUE,
                  min_trials = 20, stop_sd = 3)
  h <- res$history
  for (smp in unique(h$sample)) {
    hs <- h[h$sample == smp, ]
    expect_equal(nrow(hs), res$summary$n_trials[res$summary$sample == smp])
    expect_gte(nrow(hs), 20)
  }
  expect_true(sum(res$summary$n_catch) > 0)
})

test_that("finished samples drop out of the interleaved rounds", {
  set.seed(5)
  s <- MusPerDiscrimination:::session_new(
    "S", "c", c("a", "b", "c"), n_trials = 10, interleave = TRUE,
    adaptive_stop = TRUE, min_trials = 2, stop_sd = 100)
  sched <- character(0)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    sched <- c(sched, tr$sample)
    MusPerDiscrimination:::session_answer(s, tr$stimulus)
    if (length(sched) > 100) break
  }
  expect_true(s$finished)
  expect_length(sched, 6)
  expect_true(all(table(sched) == 2))

  # One sample can never reach the criterion; others finish early.
  s2 <- MusPerDiscrimination:::session_new(
    "S", "c", c("a", "b"), n_trials = 8, interleave = TRUE,
    adaptive_stop = TRUE, min_trials = 2, stop_sd = 0.001)
  s2$tracks[["a"]]$done <- TRUE
  nxt <- character(0)
  for (i in 1:3) {
    tr <- MusPerDiscrimination:::session_next(s2)
    nxt <- c(nxt, tr$sample)
    MusPerDiscrimination:::session_answer(s2, tr$stimulus)
  }
  expect_true(all(nxt == "b"))
})

test_that("stopping arguments are validated", {
  expect_error(MusPerDiscrimination:::session_new(
    "S", "c", "a", n_trials = 10, adaptive_stop = TRUE, min_trials = 20))
  expect_error(MusPerDiscrimination:::session_new(
    "S", "c", "a", n_trials = 30, adaptive_stop = TRUE, stop_sd = -1))
})

test_that("session_progress reports adaptive mode", {
  s <- MusPerDiscrimination:::session_new(
    "S", "c", c("a", "b"), n_trials = 10, adaptive_stop = TRUE,
    min_trials = 5)
  pr <- MusPerDiscrimination:::session_progress(s)
  expect_true(pr$adaptive)
  expect_equal(pr$total, 20)
})

test_that("min_trials defaults depend on the task", {
  expect_equal(musper_default_min_trials("recognition"), 30)
  expect_equal(musper_default_min_trials("detection"), 40)
  rec <- MusPerDiscrimination:::session_new("S", "c", "a", adaptive_stop = TRUE)
  det <- MusPerDiscrimination:::session_new("S", "c", "a", task = "detection",
                                            adaptive_stop = TRUE)
  expect_equal(rec$cfg$min_trials, 30)
  expect_equal(det$cfg$min_trials, 40)
  # Capped at n_trials instead of erroring for short runs.
  short <- MusPerDiscrimination:::session_new("S", "c", "a", n_trials = 25,
                                              adaptive_stop = TRUE)
  expect_equal(short$cfg$min_trials, 25)
  # An explicit value still wins.
  expect_equal(MusPerDiscrimination:::session_new(
    "S", "c", "a", adaptive_stop = TRUE, min_trials = 12)$cfg$min_trials, 12)
})

test_that("default detection run uses all 40 trials with about 8 catch trials", {
  res <- run_stop(task = "detection", adaptive_stop = TRUE, stop_sd = 100)
  expect_true(all(res$summary$n_trials == 40))
  expect_true(all(res$summary$n_catch == 8))
})

test_that("default recognition run stops no earlier than 30 trials", {
  res <- run_stop(adaptive_stop = TRUE, stop_sd = 100)
  expect_true(all(res$summary$n_trials == 30))
  expect_true(all(res$summary$stop_reason == "criterion"))
})
