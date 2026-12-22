det_row <- function(...) {
  d <- data.frame(threshold_db = -28.3, threshold_sd = 3, n_trials = 15,
                  n_catch = 0, l80_db = -23.2, heard_inv_slope = 2)
  transform(d, ...)
}

# Recognition session with a floor; `correct` is the answer schedule.
floor_session <- function(correct, floor_db = -20, lowered_db = -22,
                          release = list(k = 12, n = 15), n = length(correct)) {
  s <- session_new(
    "S", "c", "a", task = "recognition", engine = "questplus", n_trials = n,
    stimulus_loader = function(id, type) NULL,
    floors = list(a = list(applied = TRUE, db = floor_db, reason = "ok",
                           level_db = floor_db - 0.5, heard = 0.5,
                           release_step_db = floor_db - lowered_db,
                           lowered_db = lowered_db, margin = 0)),
    release = release)
  i <- 0
  while (!is.null(tr <- session_next(s))) {
    i <- i + 1
    session_answer(s, if (correct[i]) tr$stimulus else
      setdiff(s$cfg$labels, tr$stimulus))
  }
  s
}

test_that("the floor is the 50 %-heard level (detection threshold) by default", {
  f <- musper_recognition_floor(det_row())
  expect_true(f$applied)
  expect_equal(f$db, -28)
  expect_equal(f$heard, 0.5)
  expect_equal(f$release_step_db, 2)
  expect_equal(f$lowered_db, -30)
  expect_equal(f$reason, "ok")
  expect_equal(musper_recognition_floor(det_row(), margin = 3)$db, -25)
  expect_equal(musper_recognition_floor(det_row(), margin = -3)$db, -31)
})

test_that("floor_heard = 0.8 gives the 80 %-heard level; the step is configurable", {
  f <- musper_recognition_floor(det_row(), heard = 0.8, release_step_db = 5)
  expect_equal(f$db, ceiling(-28.3 + log(4) * 2))
  expect_equal(f$db, -25)
  expect_equal(f$lowered_db, -30)
  expect_error(musper_recognition_floor(det_row(), heard = 1))
  expect_error(musper_recognition_floor(det_row(), release_step_db = -1))
  # no slope information: only the 50 % floor can be computed
  noslope <- det_row(heard_inv_slope = NA_real_)
  expect_true(musper_recognition_floor(noslope)$applied)
  expect_equal(musper_recognition_floor(noslope, heard = 0.8)$reason,
               "no_detection")
})

test_that("an unreliable detection result gives no floor, with the reason", {
  fb <- function(...) musper_recognition_floor(det_row(...))
  expect_equal(fb(threshold_sd = 9)$reason, "detection_uncertain")
  expect_equal(fb(n_trials = 4)$reason, "too_few_trials")
  expect_equal(fb(threshold_db = -79)$reason, "grid_edge")
  expect_equal(fb(threshold_db = NA_real_)$reason, "no_detection")
  expect_equal(musper_recognition_floor(NULL)$reason, "no_detection")
  expect_false(fb(threshold_sd = 9)$applied)
  expect_true(is.na(fb(threshold_sd = 9)$db))
})

test_that("the detection summary carries the posterior mean of 1/slope", {
  s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                   n_trials = 15, catch_rate = 0, detection_guess = 0.05,
                   stimulus_loader = function(id, type) NULL)
  obs <- simulate_detection_observer(-28, seed = 1)
  while (!is.null(tr <- session_next(s))) {
    session_answer(s, .observer_response(obs, "detection", tr, s$cfg$labels))
  }
  sm <- session_results(s)$summary
  expect_true(sm$heard_inv_slope > 0)
  expect_true(is.finite(sm$l80_db))
  expect_equal(sm$l80_db, sm$threshold_db + log(4) * sm$heard_inv_slope,
               tolerance = 0.05)
})

test_that("presented levels never go below the floor", {
  set.seed(1)
  s <- floor_session(rep(c(TRUE, FALSE), length.out = 25),
                     release = NULL)
  h <- session_results(s)$history
  expect_true(all(h$level_db >= -20))
  expect_true(all(h$floor_db == -20))
  sm <- session_results(s)$summary
  expect_equal(sm$floor_db, -20)
  expect_true(sm$floor_applied)
  expect_false(sm$floor_released)
  expect_true(is.na(sm$floor_release_trial))
  expect_true(is.na(sm$floor_lowered_db))
})

test_that("12/15 correct releases the floor once, after the first 15 items", {
  set.seed(2)
  s <- floor_session(c(rep(TRUE, 12), rep(FALSE, 3), rep(TRUE, 10)))
  r <- session_results(s)
  sm <- r$summary
  expect_true(sm$floor_released)
  expect_equal(sm$floor_release_trial, 15)
  expect_equal(sm$floor_release_correct, 12)
  expect_equal(sm$floor_lowered_db, -22)
  expect_equal(sm$floor_final_db, -22)
  expect_equal(sm$floor_db, -20)
  expect_equal(sm$floor_release_step_db, 2)
  # floor in force: -20 for the first 15 items, -22 afterwards
  expect_equal(r$history$floor_db, c(rep(-20, 15), rep(-22, 10)))
  expect_true(all(r$history$level_db[1:15] >= -20))
  expect_true(all(r$history$level_db[16:25] >= -22))
  expect_equal(min(s$tracks$a$engine$levels), -22)
  expect_equal(length(s$tracks$a$engine$history_levels), 25)
})

test_that("11/15 does not release, and later answers never do", {
  set.seed(3)
  s <- floor_session(c(rep(TRUE, 11), rep(FALSE, 4), rep(TRUE, 10)))
  sm <- session_results(s)$summary
  expect_false(sm$floor_released)
  expect_equal(sm$floor_release_correct, 11)
  expect_equal(sm$floor_final_db, -20)
  expect_true(all(session_results(s)$history$level_db >= -20))
})

test_that("release can be disabled and k/n are checked", {
  set.seed(4)
  s <- floor_session(rep(TRUE, 25), release = NULL)
  expect_false(session_results(s)$summary$floor_released)
  expect_error(combined_new("S", "c", "a", release_k = 16, release_n = 15))
  expect_error(combined_new("S", "c", "a", release_k = 0, release_n = 15))
  expect_error(combined_new("S", "c", "a", release_step_db = -1))
  expect_error(combined_new("S", "c", "a", floor_heard = 1.2))
  # chance of >= k of 15 correct by guessing, as quoted in the docs
  expect_equal(1 - stats::pbinom(11, 15, 0.5), 0.0176, tolerance = 0.01)
  expect_equal(1 - stats::pbinom(12, 15, 0.5), 0.0037, tolerance = 0.01)
})

test_that("floor_hit flags estimates at the floor", {
  set.seed(5)
  hit <- floor_session(rep(TRUE, 25), release = NULL)
  expect_true(session_results(hit)$summary$floor_hit)
  miss <- floor_session(rep(c(FALSE, TRUE), length.out = 25), release = NULL)
  expect_false(session_results(miss)$summary$floor_hit)
})

test_that("combined run records floor flags; floor can be switched off", {
  set.seed(6)
  d <- withr::local_tempdir()
  obs <- list(detection = simulate_detection_observer(-28, slope = 1, seed = 3),
              recognition = simulate_observer(-18, slope = 1))
  res <- run_test_combined("S", "c", samples = c("a", "b"), observer = obs,
                           output_dir = d)
  sm <- res$recognition$summary
  fc <- c("floor_db", "floor_applied", "floor_reason", "floor_released",
          "floor_release_trial", "floor_release_correct", "floor_lowered_db",
          "floor_final_db", "floor_hit", "floor_heard", "floor_release_step_db")
  expect_true(all(fc %in% names(sm)))
  expect_true("floor_db" %in% names(res$recognition$history))
  expect_false(any(fc %in% names(res$detection$summary)))
  ok <- sm$floor_applied
  expect_true(all(res$recognition$history$level_db[
    res$recognition$history$sample %in% sm$sample[ok]] >=
      min(sm$floor_final_db[ok])))
  expect_equal(length(musper_floor_overview(sm)), 2)

  off <- run_test_combined("S", "c", samples = "a", observer = obs,
                           use_floor = FALSE, output_dir = d)
  expect_false(off$recognition$summary$floor_applied)
  expect_equal(off$recognition$summary$floor_reason, "disabled")
  expect_true(is.na(off$recognition$summary$floor_db))
})

test_that("catch trials still work in the combined mode when requested", {
  set.seed(7)
  res <- run_test_combined(
    "S", "c", samples = "a", catch_rate = 0.2, n_detection = 10,
    observer = list(detection = simulate_detection_observer(-28, seed = 1),
                    recognition = simulate_observer(-24)),
    output_dir = withr::local_tempdir())
  expect_equal(res$detection$summary$n_catch, 2)
  expect_false(is.na(res$detection$summary$fa_rate))
  expect_false(res$detection$summary$guess_used == 0.05)
})

test_that("floor overview describes released and kept floors", {
  s <- floor_session(c(rep(TRUE, 12), FALSE, FALSE, FALSE, rep(TRUE, 10)))
  txt <- musper_floor_overview(session_results(s)$summary)
  expect_match(txt, "released to -22 dB after 15 items")
  expect_equal(musper_floor_overview(data.frame(a = 1)), character(0))
})

test_that("single-task sessions are unchanged by the floor machinery", {
  set.seed(8)
  res <- run_test("S", "c", samples = "a", observer = simulate_observer(-20),
                  n_trials = 12, output_dir = withr::local_tempdir())
  expect_false(any(grepl("^floor_", names(res$summary))))
  expect_false("floor_db" %in% names(res$history))
  expect_warning(
    s <- session_new("S", "c", "a", task = "detection", catch_rate = 0,
                     stimulus_loader = function(id, type) NULL),
    "NOT corrected")
  expect_error(session_new("S", "c", "a", task = "detection",
                           floors = list(a = list()),
                           stimulus_loader = function(id, type) NULL),
               "Floors are only supported")
})
