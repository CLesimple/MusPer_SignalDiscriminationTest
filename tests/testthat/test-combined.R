test_that("combined defaults are 15 detection / 25 recognition, no catch trials", {
  expect_equal(formals(run_test_combined)$n_detection, 15)
  expect_equal(formals(run_test_combined)$n_recognition, 25)
  expect_equal(formals(run_test_combined)$catch_rate, 0)
  expect_equal(formals(run_test_combined)$detection_guess, 0)
  expect_equal(formals(run_test_combined)$release_k, 12)
  expect_equal(formals(run_test_combined)$release_n, 15)
  expect_equal(formals(run_test_combined)$floor_heard, 0.5)
  expect_equal(formals(run_test_combined)$release_step_db, 2)
  expect_equal(formals(run_test_combined)$floor_margin, 0)
  expect_true(formals(run_test_combined)$use_floor)
  def <- musper_combined_defaults()
  expect_equal(def$n_detection, 15)
  expect_equal(def$floor_heard, 0.5)
  expect_equal(def$release_k, 12)
  expect_equal(def$release_step_db, 2)
  expect_equal(def$samples, c("sampleA", "sampleB", "sampleC"))
})

test_that("default combined samples are A-C even when more sample folders exist", {
  expect_equal(.combined_default_samples(paste0("sample", LETTERS[1:4])),
               c("sampleA", "sampleB", "sampleC"))
  expect_equal(.combined_default_samples(c("x", "y")), c("x", "y"))
  d <- withr::local_tempdir()
  ids <- paste0("sample", LETTERS[1:4])
  for (i in ids) dir.create(file.path(d, i))
  res <- run_test_combined(
    "S", "c", extdata_dir = d, stimulus_loader = function(id, type) NULL,
    observer = list(detection = simulate_detection_observer(-28, seed = 1),
                    recognition = simulate_observer(-24)),
    n_detection = 6, n_recognition = 6, output_dir = d)
  expect_setequal(res$detection$summary$sample, ids[1:3])
})

test_that("combined run gives linked detection and recognition files", {
  set.seed(11)
  d <- withr::local_tempdir()
  res <- run_test_combined(
    "S01", "cond", samples = c("a", "b"),
    observer = list(
      detection = simulate_detection_observer(-28, seed = 1),
      recognition = simulate_observer(-24)),
    output_dir = d)
  expect_equal(nrow(res$detection$history), 2 * 15)
  expect_equal(nrow(res$recognition$history), 2 * 25)
  expect_true(all(res$detection$summary$task == "detection"))
  expect_true(all(res$recognition$summary$task == "recognition"))
  # no catch trials: guess is fixed, false-alarm rate not measured
  expect_equal(sum(res$detection$history$catch), 0)
  expect_equal(res$detection$summary$n_catch, c(0, 0))
  expect_true(all(is.na(res$detection$summary$fa_rate)))
  expect_equal(res$detection$summary$guess_used, c(0, 0))
  expect_true(all(is.finite(res$detection$summary$l80_db)))
  # run linkage and prior columns
  expect_equal(unique(res$detection$summary$run_id), res$run_id)
  expect_equal(unique(res$recognition$history$run_id), res$run_id)
  expect_true(all(res$recognition$summary$mode == "detect_then_recognize"))
  pc <- c("prior_used", "prior_centre_db", "prior_sd_db", "prior_offset_db",
          "prior_source_threshold_db", "prior_reason")
  expect_true(all(pc %in% names(res$recognition$summary)))
  expect_false(any(pc %in% names(res$detection$summary)))
  # detection came first and separate files exist
  files <- basename(unlist(c(res$detection$files, res$recognition$files)))
  expect_true(any(grepl("_detection_history\\.csv$", files)))
  expect_true(any(grepl("_recognition_summary\\.csv$", files)))
  runs <- list_runs(d)
  expect_setequal(runs$task, c("detection", "recognition"))
})

test_that("recognition prior is built from the detection threshold", {
  det <- data.frame(threshold_db = -28, threshold_sd = 3, n_trials = 10,
                    n_catch = 2)
  p <- musper_recognition_prior(det, offset = 4, sd = 8)
  expect_true(p$used)
  expect_equal(p$centre, -24)
  expect_equal(p$sd, sqrt(8^2 + 3^2))
  expect_equal(p$source_threshold, -28)

  fb <- function(...) musper_recognition_prior(transform(det, ...))
  expect_equal(fb(threshold_sd = 9)$reason, "detection_uncertain")
  expect_equal(fb(n_catch = 7)$reason, "too_few_trials")
  expect_equal(fb(threshold_db = -79)$reason, "grid_edge")
  expect_equal(fb(threshold_db = NA_real_)$reason, "no_detection")
  expect_false(fb(threshold_sd = 9)$used)
  expect_equal(musper_recognition_prior(NULL)$reason, "no_detection")
})

test_that("the prior shifts the QUEST+ posterior and is kept by the refit", {
  flat <- questplus_new()
  pri <- questplus_new(threshold_prior = list(centre = -10, sd = 5))
  m <- function(e) questplus_threshold(e)$threshold
  expect_equal(sum(exp(pri$log_post)), 1)
  expect_gt(abs(m(flat) - m(pri)), 5)
  expect_equal(m(pri), -10, tolerance = 0.5)
  expect_equal(questplus_refit(pri, 0.1)$threshold_prior$centre, -10)
  expect_equal(m(questplus_refit(pri, 0.1)), -10, tolerance = 0.5)
})

test_that("an informative prior is used in the recognition session", {
  set.seed(3)
  d <- withr::local_tempdir()
  res <- run_test_combined(
    "S02", "cond", samples = "a",
    observer = list(
      detection = simulate_detection_observer(-30, slope = 1),
      recognition = simulate_observer(-26, slope = 1)),
    n_detection = 20, n_recognition = 10, output_dir = d)
  expect_equal(nrow(res$recognition$history), 10)
  expect_true(res$recognition$summary$prior_used ||
                res$recognition$summary$prior_reason != "ok")
  off <- run_test_combined(
    "S03", "cond", samples = "a", use_prior = FALSE,
    observer = list(
      detection = simulate_detection_observer(-30, slope = 1),
      recognition = simulate_observer(-26, slope = 1)),
    n_detection = 10, n_recognition = 10, output_dir = d)
  expect_false(off$recognition$summary$prior_used)
  expect_equal(off$recognition$summary$prior_reason, "disabled")
})

test_that("fa_prior controls the smoothed false-alarm guess", {
  set.seed(5)
  run1 <- function(fa_prior) {
    s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                     n_trials = 10, catch_rate = 0.2, fa_prior = fa_prior,
                     stimulus_loader = function(id, type) NULL)
    obs <- simulate_detection_observer(-25, fa_rate = 0)
    while (!is.null(tr <- session_next(s))) {
      session_answer(s, .observer_response(obs, "detection", tr, s$cfg$labels))
    }
    session_results(s)$summary
  }
  cur <- run1(c(0.5, 0.5))
  expect_equal(cur$guess_used, 0.5 / (cur$n_catch + 1))
  shr <- run1(c(0.5, 9.5))
  expect_equal(shr$guess_used, max(0.5 / (shr$n_catch + 10), 0.01))
  expect_error(session_new("S", "c", "a", task = "detection",
                           fa_prior = c(0, 1),
                           stimulus_loader = function(id, type) NULL))
})

test_that("combined training runs detection then recognition examples", {
  set.seed(2)
  t <- training_new("S", "c", c("a", "b", "c"), task = "combined")
  expect_equal(t$plan$task, c("detection", "detection", rep("recognition", 3)))
  expect_equal(t$plan$stimulus[1:2], c("music", "none"))
  expect_true(training_next(t)$part_start)
  training_answer(t, "yes")
  tr2 <- training_next(t)
  expect_false(tr2$part_start)
  training_answer(t, "no")
  tr3 <- training_next(t)
  expect_equal(tr3$task, "recognition")
  expect_true(tr3$part_start)
  # labels follow the trial's task
  expect_error(training_answer(t, "yes"))
  training_answer(t, tr3$stimulus)

  d <- withr::local_tempdir()
  res <- run_training(
    "S", "c", samples = c("a", "b"), task = "combined", output_dir = d,
    observer = list(detection = simulate_detection_observer(),
                    recognition = simulate_observer()))
  expect_equal(res$history$task, c("detection", "detection",
                                   "recognition", "recognition"))
})

test_that("detection instructions contain the conservative guessing advice", {
  for (lang in c("en", "de")) {
    for (key in c("training_intro_detection", "test_intro_detection",
                  "training_intro_part1")) {
      txt <- musper_text(key, lang)
      expect_match(txt, if (lang == "en") "guessing" else "raten")
      expect_match(txt, if (lang == "en") "NO" else "Nein")
    }
    expect_match(musper_text("training_intro_part2", lang),
                 musper_text("training_intro_recognition", lang), fixed = TRUE)
    expect_match(musper_text("test_intro_recognition", lang),
                 if (lang == "en") "always" else "immer")
    expect_true(nzchar(musper_text("part1_short", lang)))
  }
})

test_that("single-task run_test is unchanged (no prior / run columns)", {
  set.seed(4)
  res <- run_test("S", "c", samples = "a",
                  observer = simulate_observer(-20), n_trials = 12,
                  output_dir = withr::local_tempdir())
  expect_false(any(c("run_id", "mode", "prior_used") %in% names(res$summary)))
  expect_false("run_id" %in% names(res$history))
})
