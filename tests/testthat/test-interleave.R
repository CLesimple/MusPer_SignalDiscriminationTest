samples4 <- c("sampleA", "sampleB", "sampleC", "sampleD")

run_sim <- function(task, engine, interleave, samples = samples4, n_trials = 20,
                    seed = 1) {
  obs <- if (task == "detection") {
    simulate_detection_observer(true_threshold = -20, seed = seed)
  } else {
    simulate_observer(true_threshold = -12, slope = 0.5, seed = seed)
  }
  set.seed(seed)
  run_test("S20", "c", samples = samples, task = task, engine = engine,
           observer = obs, output_dir = tempfile("musper_il_"),
           n_trials = n_trials, interleave = interleave)
}

test_that("interleaved rounds are balanced with no immediate repeats", {
  set.seed(3)
  s <- MusPerDiscrimination:::session_new("S", "c", samples4, n_trials = 25,
                                          interleave = TRUE)
  sched <- character(0)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    sched <- c(sched, tr$sample)
    MusPerDiscrimination:::session_answer(s, tr$stimulus)
  }
  expect_length(sched, 100)
  expect_true(all(table(sched) == 25))
  rounds <- split(sched, rep(1:25, each = 4))
  expect_true(all(vapply(rounds, function(r) setequal(r, samples4), logical(1))))
  expect_false(any(sched[-1] == sched[-length(sched)]))

  two <- MusPerDiscrimination:::session_new("S", "c", c("a", "b"),
                                            n_trials = 30, interleave = TRUE)
  sched <- character(0)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(two))) {
    sched <- c(sched, tr$sample)
    MusPerDiscrimination:::session_answer(two, tr$stimulus)
  }
  expect_false(any(sched[-1] == sched[-length(sched)]))
  expect_true(all(table(sched) == 30))
})

test_that("non-interleaved sessions run samples one after another", {
  s <- MusPerDiscrimination:::session_new("S", "c", c("a", "b"), n_trials = 3,
                                          interleave = FALSE)
  sched <- character(0)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    sched <- c(sched, tr$sample)
    MusPerDiscrimination:::session_answer(s, tr$stimulus)
  }
  expect_equal(sched, c("a", "a", "a", "b", "b", "b"))
})

for (task in c("recognition", "detection")) {
  for (engine in c("questplus", "levitt")) {
    test_that(paste("interleaving works:", task, engine), {
      res <- run_sim(task, engine, TRUE)
      h <- res$history

      expect_equal(nrow(h), 80)
      expect_equal(h$trial_overall, 1:80)
      expect_true(any(h$sample[-1] != h$sample[-nrow(h)]))
      expect_false(any(h$sample[-1] == h$sample[-nrow(h)]))

      # Each sample keeps its own 1..n track.
      for (id in samples4) {
        hs <- h[h$sample == id, ]
        expect_equal(hs$trial, 1:20)
      }
      # One summary row per sample, in the requested order.
      expect_equal(res$summary$sample, samples4)
      expect_true(all(res$summary$n_trials == 20))
      expect_true(all(is.finite(res$summary$threshold_db)))
      if (task == "detection") {
        expect_true(all(res$summary$n_catch == 4))
        expect_false(any(h$catch[h$trial == 1]))
      }
    })
  }
}

test_that("each sample has an independent adaptive track when interleaved", {
  s <- MusPerDiscrimination:::session_new("S21", "c", c("a", "b"),
                                          task = "recognition",
                                          engine = "levitt", n_trials = 6,
                                          interleave = TRUE)
  # Always correct on sample "a", always wrong on sample "b".
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    resp <- if (tr$sample == "a") tr$stimulus else
      setdiff(c("music", "noise"), tr$stimulus)
    MusPerDiscrimination:::session_answer(s, resp)
  }
  h <- MusPerDiscrimination:::session_results(s)$history
  la <- h$level_db[h$sample == "a"]
  lb <- h$level_db[h$sample == "b"]
  expect_lt(min(la), la[1])
  expect_gte(max(lb), lb[1])
  expect_gt(min(lb), min(la))
})

test_that("interleave = FALSE keeps blocks and the per-sample outputs", {
  res <- run_sim("recognition", "questplus", FALSE, samples = c("a", "b"),
                 n_trials = 10)
  expect_equal(res$history$sample, rep(c("a", "b"), each = 10))
  expect_equal(res$history$trial_overall, 1:20)
  expect_equal(res$summary$sample, c("a", "b"))
})

test_that("progress reports overall position and interleave mode", {
  s <- MusPerDiscrimination:::session_new("S22", "c", c("a", "b"),
                                          n_trials = 3, interleave = TRUE)
  pr <- MusPerDiscrimination:::session_progress(s)
  expect_true(pr$interleave)
  expect_equal(pr$total, 6)
  expect_equal(pr$overall, 1)
  tr <- MusPerDiscrimination:::session_next(s)
  MusPerDiscrimination:::session_answer(s, tr$stimulus)
  expect_equal(MusPerDiscrimination:::session_progress(s)$overall, 2)
})

test_that("a single sample or duplicated ids are not interleaved", {
  s <- MusPerDiscrimination:::session_new("S23", "c", c("a", "a"),
                                          n_trials = 4, interleave = TRUE)
  expect_false(s$cfg$interleave)
  expect_equal(s$samples, "a")
  sched <- character(0)
  while (!is.null(tr <- MusPerDiscrimination:::session_next(s))) {
    sched <- c(sched, tr$sample)
    MusPerDiscrimination:::session_answer(s, tr$stimulus)
  }
  expect_equal(sched, rep("a", 4))
})
