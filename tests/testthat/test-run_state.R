new_ctl <- function(n = 4, combined = FALSE, dir = withr::local_tempdir(.local_envir = parent.frame())) {
  ctl <- MusPerDiscrimination:::run_ctl_new(dir)
  ldr <- function(id, type) NULL
  if (combined) {
    cmb <- MusPerDiscrimination:::combined_new(
      "S", "c", c("a", "b"), n_detection = n, n_recognition = n,
      stimulus_loader = ldr)
    ok <- MusPerDiscrimination:::run_ctl_start(ctl, "tokA", combined = cmb)
  } else {
    s <- MusPerDiscrimination:::session_new(
      "S", "c", c("a", "b"), n_trials = n, stimulus_loader = ldr)
    ok <- MusPerDiscrimination:::run_ctl_start(ctl, "tokA", session = s)
  }
  expect_true(ok)
  ctl
}

# Drive one trial up to the response phase.
to_respond <- function(ctl) {
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_equal(ctl$phase, "listen")
  MusPerDiscrimination:::run_ctl_tick(ctl)
  MusPerDiscrimination:::run_ctl_tick(ctl)
  expect_equal(ctl$phase, "respond")
}

test_that("a single-task run goes next -> listen -> respond -> next", {
  ctl <- new_ctl()
  expect_equal(ctl$phase, "next")
  expect_true(ctl$active)
  to_respond(ctl)
  expect_equal(ctl$trial_id, 1L)
  expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 1))
  expect_equal(ctl$phase, "next")
  to_respond(ctl)
  expect_equal(ctl$trial_id, 2L)
})

test_that("the first tick only lets the screen update", {
  ctl <- new_ctl()
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_false(MusPerDiscrimination:::run_ctl_tick(ctl))
  expect_equal(ctl$phase, "listen")
  expect_true(MusPerDiscrimination:::run_ctl_tick(ctl))
  expect_equal(ctl$phase, "respond")
})

test_that("answers are idempotent and stale answers are ignored", {
  ctl <- new_ctl()
  # no answer before a trial is playing
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 0))
  to_respond(ctl)
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 99))  # wrong id
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 3, 1))   # bad button
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 1, NA))
  expect_equal(ctl$phase, "respond")
  expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 1))
  # duplicate (double click / reconnect re-send) is ignored
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 1))
  to_respond(ctl)
  # a delayed answer for trial 1 must not answer trial 2
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 1, 1))
  expect_equal(ctl$phase, "respond")
  expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 2, 2))
  rows <- vapply(ctl$session$tracks, function(t) length(t$rows), 1L)
  expect_equal(sum(rows), 2L)
})

test_that("answers without trial id keep the single-window behaviour", {
  ctl <- new_ctl()
  to_respond(ctl)
  expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 2))
  expect_false(MusPerDiscrimination:::run_ctl_answer(ctl, 2))
})

test_that("the run lock refuses a second run", {
  ctl <- new_ctl()
  s2 <- MusPerDiscrimination:::session_new("S2", "c", "a", n_trials = 3,
                                           stimulus_loader = function(id, type) NULL)
  expect_false(MusPerDiscrimination:::run_ctl_start(ctl, "tokB", session = s2))
  expect_equal(ctl$session$cfg$subject_id, "S")
  expect_equal(ctl$driver, "tokA")
  MusPerDiscrimination:::run_ctl_abort(ctl)
  expect_true(MusPerDiscrimination:::run_ctl_start(ctl, "tokB", session = s2))
})

test_that("only the driver runs the steps; a reloaded operator can claim", {
  ctl <- new_ctl()
  expect_true(MusPerDiscrimination:::run_ctl_is_driver(ctl, "tokA"))
  expect_false(MusPerDiscrimination:::run_ctl_is_driver(ctl, "tokB"))
  expect_false(MusPerDiscrimination:::run_ctl_claim(ctl, "tokB"))
  MusPerDiscrimination:::run_ctl_drop(ctl, "tokB")  # not the driver: no effect
  expect_equal(ctl$driver, "tokA")
  MusPerDiscrimination:::run_ctl_drop(ctl, "tokA")
  expect_null(ctl$driver)
  expect_true(MusPerDiscrimination:::run_ctl_claim(ctl, "tokB"))
  expect_true(MusPerDiscrimination:::run_ctl_is_driver(ctl, "tokB"))
  # the run carries on at the same trial
  to_respond(ctl)
  expect_equal(ctl$trial_id, 1L)
})

test_that("an unanswered trial is presented again after the driver changed", {
  ctl <- new_ctl()
  to_respond(ctl)
  first <- ctl$trial
  MusPerDiscrimination:::run_ctl_drop(ctl, "tokA")
  MusPerDiscrimination:::run_ctl_claim(ctl, "tokB")
  ctl$phase <- "next"
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_equal(ctl$trial$level_db, first$level_db)
  expect_equal(ctl$trial$sample, first$sample)
  rows <- vapply(ctl$session$tracks, function(t) length(t$rows), 1L)
  expect_equal(sum(rows), 0L)
})

test_that("a run finishes, writes the files and releases the lock", {
  ctl <- new_ctl(n = 3)
  for (i in 1:6) {
    to_respond(ctl)
    expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 1, ctl$trial_id))
  }
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_false(ctl$active)
  expect_equal(ctl$status, "finished")
  expect_equal(ctl$phase, "idle")
  expect_equal(nrow(ctl$summary), 2L)
  expect_gt(length(list.files(ctl$output_dir, pattern = "csv$")), 0L)
  expect_true(MusPerDiscrimination:::run_ctl_start(
    ctl, "tokA", session = MusPerDiscrimination:::session_new(
      "S", "c", "a", n_trials = 3, stimulus_loader = function(id, type) NULL)))
})

test_that("a combined run waits for the participant between the parts", {
  ctl <- new_ctl(n = 3, combined = TRUE)
  expect_equal(ctl$phase, "intro")
  # nothing advances before the participant presses Start
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_equal(ctl$phase, "intro")
  expect_true(MusPerDiscrimination:::run_ctl_begin_part(ctl))
  expect_false(MusPerDiscrimination:::run_ctl_begin_part(ctl))
  for (i in 1:6) {
    to_respond(ctl)
    expect_true(MusPerDiscrimination:::run_ctl_answer(ctl, 1, ctl$trial_id))
  }
  MusPerDiscrimination:::run_ctl_advance(ctl)
  expect_equal(ctl$phase, "intro")
  expect_equal(ctl$session$cfg$task, "recognition")
  ids_before <- ctl$trial_id
  MusPerDiscrimination:::run_ctl_begin_part(ctl)
  to_respond(ctl)
  expect_gt(ctl$trial_id, ids_before)
  prog <- MusPerDiscrimination:::run_ctl_progress(ctl)
  expect_equal(prog$sample, c("a", "b"))
  expect_equal(prog$n, c(3, 3))
  expect_true(all(c("floor_db", "released") %in% names(prog)))
})

test_that("abort writes partial files and frees the lock", {
  ctl <- new_ctl()
  to_respond(ctl)
  MusPerDiscrimination:::run_ctl_answer(ctl, 1, 1)
  expect_true(MusPerDiscrimination:::run_ctl_abort(ctl))
  expect_false(ctl$active)
  expect_equal(ctl$status, "aborted")
  expect_false(MusPerDiscrimination:::run_ctl_abort(ctl))
  expect_gt(length(list.files(ctl$output_dir)), 0L)
})
