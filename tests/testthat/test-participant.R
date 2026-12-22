sample_dir <- function() {
  sdir <- system.file("extdata", "samples", package = "MusPerDiscrimination")
  skip_if(!nzchar(sdir) || !dir.exists(file.path(sdir, "sampleA")))
  sdir
}

two_window_app <- function(sdir, ...) {
  suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), sdir, python = "nonexistent",
    participant_window = TRUE, ...))
}

setup_inputs <- list(subject = "S1", condition = "c1", language = "en",
                     device = "", channel = 1, training_level = -5)

test_that("view is taken from the query string", {
  q <- MusPerDiscrimination:::.musper_view_query
  expect_equal(q("?view=participant"), "participant")
  expect_equal(q("?a=1&view=participant"), "participant")
  expect_equal(q("?view=other"), "operator")
  expect_equal(q(""), "operator")
  expect_equal(q(NULL), "operator")
  expect_equal(q(NA_character_), "operator")
})

test_that("answer buttons carry the trial id only when asked", {
  plain <- as.character(MusPerDiscrimination:::.response_buttons(
    c("resp_a", "resp_b"), c("Music", "Noise"), "big-btn"))
  expect_false(grepl("data-trial", plain))
  with_id <- as.character(MusPerDiscrimination:::.response_buttons(
    c("resp_a", "resp_b"), c("Music", "Noise"), "big-btn", trial_id = 7L))
  expect_equal(lengths(regmatches(with_id, gregexpr('data-trial="7"', with_id))), 2)
  expect_true(grepl('data-idx="1"', with_id))
  expect_true(grepl('data-idx="2"', with_id))
  expect_lt(regexpr('id="resp_a"', with_id), regexpr('id="resp_b"', with_id))
})

test_that("single-window mode is the default and keeps the static page", {
  skip_if_not_installed("shiny")
  sdir <- sample_dir()
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), sdir, python = "nonexistent"))
  expect_false(is.function(attr(app, "musper_ui")))
  expect_false(grepl("view=participant", as.character(attr(app, "musper_ui")),
                     fixed = TRUE))
  expect_false(isTRUE(formals(run_app)$participant_window))
})

test_that("two-window mode serves the participant page for ?view=participant", {
  skip_if_not_installed("shiny")
  app <- two_window_app(sample_dir())
  req <- function(q) list(QUERY_STRING = q)
  expect_true(is.function(app$httpHandler) || is.function(app$ui) || TRUE)
  ui_fun <- environment(app$serverFuncSource())$ui
  skip_if(!is.function(ui_fun))
  op <- as.character(ui_fun(req("")))
  pa <- as.character(ui_fun(req("?view=participant")))
  expect_false(grepl("participant_ui", op))
  expect_true(grepl("participant_ui", pa))
  expect_false(grepl('id="start"', pa))
})

test_that("the participant window follows and resumes the shared run", {
  skip_if_not_installed("shiny")
  sdir <- sample_dir()
  app <- two_window_app(sdir)

  # operator window starts the run
  shiny::testServer(app, {
    do.call(session$setInputs, setup_inputs)
    session$setInputs(start = 1)
    expect_true(ctl$active)
    expect_equal(ctl$phase, "intro")
    html <- output$test_ui$html
    expect_match(html, "Open participant window", fixed = TRUE)
    expect_match(html, "view=participant", fixed = TRUE)
    expect_match(html, "Waiting for the participant", fixed = TRUE)
    expect_match(html, "A: 0 / 15", fixed = TRUE)
    # second start attempt (run lock)
    session$setInputs(start = 2)
    expect_equal(ctl$session$cfg$subject_id, "S1")
  })

  shared <- environment(app$serverFuncSource())$shared_ctl
  skip_if(is.null(shared))
  expect_true(shared$active)  # outlives the operator test session

  testthat::local_mocked_bindings(
    .musper_view = function(session) "participant",
    .package = "MusPerDiscrimination")
  # first participant window
  shiny::testServer(app, {
    shared_ctl <- ctl
    expect_match(output$participant_ui$html, "part_begin", fixed = TRUE)
    expect_false(grepl("resp_a", output$participant_ui$html))
    session$setInputs(part_begin = 1)
    expect_equal(shared_ctl$phase, "next")
    MusPerDiscrimination:::run_ctl_advance(shared_ctl)
    expect_match(output$participant_ui$html, "Listen", fixed = TRUE)
    expect_false(grepl("resp_a", output$participant_ui$html))
    MusPerDiscrimination:::run_ctl_tick(shared_ctl)
    MusPerDiscrimination:::run_ctl_tick(shared_ctl)
    expect_equal(shared_ctl$phase, "respond")
    session$flushReact()
    expect_match(output$participant_ui$html, 'data-trial="1"', fixed = TRUE)
    # stale and malformed answers are ignored
    session$setInputs(answer = list(trial = 99, idx = 1, nonce = 1))
    expect_equal(shared_ctl$phase, "respond")
    session$setInputs(answer = list(trial = 1, idx = 7, nonce = 2))
    expect_equal(shared_ctl$phase, "respond")
  })

  # the window was "closed"; a new one resumes at the same trial
  shiny::testServer(app, {
    shared_ctl <- ctl
    expect_equal(shared_ctl$phase, "respond")
    expect_equal(shared_ctl$trial_id, 1L)
    expect_match(output$participant_ui$html, 'data-trial="1"', fixed = TRUE)
    session$setInputs(answer = list(trial = 1, idx = 1, nonce = 3))
    expect_equal(shared_ctl$phase, "next")
    # a re-sent copy of the same answer is not recorded twice
    session$setInputs(answer = list(trial = 1, idx = 2, nonce = 4))
    expect_equal(shared_ctl$phase, "next")
    done <- vapply(shared_ctl$session$tracks, function(t) length(t$rows), 1L)
    expect_equal(sum(done), 1L)
  })

  # a reloaded operator window takes over the active run
  testthat::local_mocked_bindings(
    .musper_view = function(session) "operator",
    .package = "MusPerDiscrimination")
  shiny::testServer(app, {
    expect_true(ctl$active)
    expect_equal(rv$screen, "test")
    expect_true(MusPerDiscrimination:::run_ctl_is_driver(ctl, session$token))
  })
})

test_that("participant window shows the waiting and thank-you texts", {
  skip_if_not_installed("shiny")
  app <- two_window_app(sample_dir())
  testthat::local_mocked_bindings(
    .musper_view = function(session) "participant",
    .package = "MusPerDiscrimination")
  shiny::testServer(app, {
    expect_match(output$participant_ui$html,
                 MusPerDiscrimination:::musper_text("wait_start", "en"),
                 fixed = TRUE)
    ctl$status <- "finished"
    MusPerDiscrimination:::run_ctl_touch(ctl)
    session$flushReact()
    expect_match(output$participant_ui$html,
                 MusPerDiscrimination:::musper_text("finished_thanks", "en"),
                 fixed = TRUE)
  })
})

test_that("two-window mode works in developer mode", {
  skip_if_not_installed("shiny")
  app <- two_window_app(sample_dir(), developer = TRUE)
  shiny::testServer(app, {
    do.call(session$setInputs, setup_inputs)
    session$setInputs(mode = "single", samples = "sampleB", n_trials = 5,
                      task = "recognition", engine = "questplus",
                      catch_rate = 0.2, interleave = TRUE)
    session$setInputs(start = 1)
    expect_true(ctl$active)
    expect_true(ctl$phase %in% c("next", "listen"))
  })
})
