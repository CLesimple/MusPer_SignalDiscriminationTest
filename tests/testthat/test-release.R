test_that("release settings are the single source of the fixed protocol", {
  rel <- musper_release_settings()
  expect_equal(rel$mode, "combined")
  expect_equal(rel$samples, c("sampleA", "sampleB", "sampleC"))
  expect_true(rel$interleave)
  expect_equal(rel$n_detection, 15)
  expect_equal(rel$n_recognition, 25)
  expect_equal(rel$catch_rate, 0)
  expect_equal(rel$detection_guess, 0)
  expect_true(rel$use_floor)
  expect_equal(rel$floor_heard, 0.5)
  expect_equal(c(rel$release_k, rel$release_n), c(12, 15))
  expect_equal(rel$release_step_db, 2)
  expect_equal(rel$language, "de")
  expect_equal(rel$training_level_db, -5)
  expect_true(.is_release_config(rel))
  expect_true(.is_release_config(modifyList(rel, list(samples = rev(rel$samples)))))
  expect_false(.is_release_config(modifyList(rel, list(n_detection = 20))))
  expect_false(.is_release_config(modifyList(rel, list(detection_guess = 0.05))))
})

test_that("the confirmation text is generated from the settings (EN and DE)", {
  rel <- musper_release_settings()
  en <- musper_release_summary("en", rel)
  de <- musper_release_summary("de", rel)
  expect_length(en, 7)
  expect_match(paste(en, collapse = "\n"), "detection 15, recognition 25 \\(total 120\\)")
  expect_match(paste(en, collapse = "\n"), "Catch trials: none")
  expect_match(paste(en, collapse = "\n"), "Guess rate of the detection part: 0 ")
  expect_match(paste(en, collapse = "\n"), "50 % of the time")
  expect_match(paste(en, collapse = "\n"), "12 of the first 15")
  expect_match(paste(en, collapse = "\n"), "lowered by 2 dB")
  expect_match(paste(en, collapse = "\n"), "A, B, C")
  expect_match(paste(de, collapse = "\n"), "Detektion 15, Erkennung 25 \\(gesamt 120\\)")
  expect_match(paste(de, collapse = "\n"), "Catch-Trials: keine")
  # follows the settings, not a fixed string
  chg <- musper_release_summary("en", modifyList(rel, list(
    n_detection = 20, catch_rate = 0.2, release_k = 13)))
  expect_match(paste(chg, collapse = "\n"), "detection 20")
  expect_match(paste(chg, collapse = "\n"), "Catch trials: 20 %")
  expect_match(paste(chg, collapse = "\n"), "estimated from catch trials")
  expect_match(paste(chg, collapse = "\n"), "13 of the first 15")
  off <- musper_release_summary("en", modifyList(rel, list(use_floor = FALSE)))
  expect_match(off[7], "Floor: off")
})

dev_ids <- c("prev_subject", "subject", "condition", "language", "device",
             "channel", "to_cal", "training_level", "start_training", "start")
dev_only_ids <- c("mode", "samples", "interleave", "n_detection", "catch_rate_c",
                  "detection_guess", "n_recognition", "use_floor",
                  "floor_heard", "release_k", "release_n", "release_step_db",
                  "task", "engine", "n_trials")

test_that("setup UI: release fields are shown, developer fields are gated", {
  skip_if_not_installed("shiny")
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), python = "nonexistent"))
  html <- as.character(attr(app, "musper_ui"))
  has_id <- function(id) grepl(paste0("id=\"", id, "\""), html, fixed = TRUE)
  expect_true(all(vapply(c(dev_ids, "release_summary"), has_id, logical(1))))
  # the ten release fields come in the requested order
  pos <- vapply(dev_ids, function(id) regexpr(paste0("id=\"", id, "\""), html,
                                              fixed = TRUE)[1], numeric(1))
  expect_false(is.unsorted(pos))
  # every developer-only control sits inside the developer-gated panel
  gate <- regexpr("output.developer == 'yes'", gsub("&#39;", "'", html),
                  fixed = TRUE)[1]
  expect_gt(gate, 0)
  htmlq <- gsub("&#39;", "'", html)
  for (id in dev_only_ids) {
    p <- regexpr(paste0("id=\"", id, "\""), htmlq, fixed = TRUE)[1]
    expect_gt(p, gate)
  }
  # the checkbox starts unchecked in release mode, checked in developer mode
  dev_checked <- "<input id=\"dev_toggle\"[^>]*checked=\"checked\""
  expect_false(grepl(dev_checked, html))
  html_dev <- as.character(attr(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), python = "nonexistent", developer = TRUE),
    "musper_ui"))
  expect_true(grepl(dev_checked, html_dev))
})

test_that("release app starts the fixed combined protocol on samples A-C", {
  skip_if_not_installed("shiny")
  sdir <- system.file("extdata", "samples", package = "MusPerDiscrimination")
  skip_if(!nzchar(sdir) || !dir.exists(file.path(sdir, "sampleA")))
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), sdir, python = "nonexistent", language = "de"))
  shiny::testServer(app, {
    session$setInputs(subject = "S1", condition = "c1", language = "de",
                      device = "", channel = 1, training_level = -5,
                      # developer values must be ignored in release mode
                      mode = "single", samples = "sampleB", n_detection = 99,
                      detection_guess = 0.2)
    expect_equal(output$developer, "no")
    expect_match(output$release_summary$html, "Detektion 15, Erkennung 25")
    session$setInputs(start = 1)
    cmb <- ctl$combined
    expect_false(is.null(cmb))
    expect_equal(rv$screen, "test")
    expect_equal(cmb$cfg$samples, c("sampleA", "sampleB", "sampleC"))
    expect_equal(cmb$cfg$n_detection, 15)
    expect_equal(cmb$cfg$n_recognition, 25)
    expect_equal(cmb$cfg$catch_rate, 0)
    expect_equal(cmb$cfg$detection_guess, 0)
    expect_true(cmb$cfg$use_floor)
    expect_equal(cmb$cfg$floor_heard, 0.5)
    expect_equal(cmb$cfg$release, list(k = 12, n = 15))
    expect_equal(cmb$cfg$release_step_db, 2)
    expect_true(cmb$cfg$interleave)
    expect_equal(cmb$cfg$language, "de")
    expect_equal(cmb$cfg$extra_cols,
                 list(developer_mode = FALSE, release_config = TRUE))
    expect_equal(sort(names(cmb$session$tracks)), c("sampleA", "sampleB", "sampleC"))
  })
})

test_that("developer mode exposes the parameters and flags the output", {
  skip_if_not_installed("shiny")
  sdir <- system.file("extdata", "samples", package = "MusPerDiscrimination")
  skip_if(!nzchar(sdir) || !dir.exists(file.path(sdir, "sampleA")))
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), sdir, python = "nonexistent", developer = TRUE))
  shiny::testServer(app, {
    session$setInputs(subject = "S1", condition = "c1", language = "en",
                      device = "", channel = 1, training_level = -5,
                      mode = "combined", samples = c("sampleA", "sampleC"),
                      interleave = FALSE, n_detection = 12, catch_rate_c = 0.1,
                      detection_guess = 0.05, n_recognition = 20,
                      use_floor = TRUE, floor_heard = "0.8", release_k = 13,
                      release_n = 15, release_step_db = 3)
    expect_equal(output$developer, "yes")
    session$setInputs(start = 1)
    cmb <- ctl$combined
    expect_equal(cmb$cfg$samples, c("sampleA", "sampleC"))
    expect_equal(cmb$cfg$n_detection, 12)
    expect_equal(cmb$cfg$floor_heard, 0.8)
    expect_equal(cmb$cfg$detection_guess, 0.05)
    expect_false(cmb$cfg$interleave)
    expect_equal(cmb$cfg$extra_cols,
                 list(developer_mode = TRUE, release_config = FALSE))
  })
})

test_that("developer mode can be switched on only after confirmation", {
  skip_if_not_installed("shiny")
  sdir <- system.file("extdata", "samples", package = "MusPerDiscrimination")
  skip_if(!nzchar(sdir) || !dir.exists(file.path(sdir, "sampleA")))
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), sdir, python = "nonexistent"))
  shiny::testServer(app, {
    session$setInputs(dev_toggle = TRUE)
    expect_equal(output$developer, "no")
    session$setInputs(dev_yes = 1)
    expect_equal(output$developer, "yes")
    session$setInputs(dev_toggle = FALSE)
    expect_equal(output$developer, "no")
  })
})

test_that("combined output records developer_mode and release_config", {
  d <- withr::local_tempdir()
  res <- run_test_combined(
    "S", "c", samples = "a", n_detection = 8, n_recognition = 8,
    observer = list(detection = simulate_detection_observer(-28, seed = 1),
                    recognition = simulate_observer(-24)),
    output_dir = d)
  expect_false("developer_mode" %in% names(res$detection$summary))
  cmb <- combined_new("S", "c", "a", stimulus_loader = function(id, type) NULL,
                      extra_cols = list(developer_mode = FALSE,
                                        release_config = TRUE))
  expect_true(cmb$session$cfg$run_cols$release_config)
  expect_equal(names(cmb$session$cfg$run_cols),
               c("run_id", "mode", "developer_mode", "release_config"))
})

test_that("detection guess 0 is accepted and keeps the posterior finite", {
  expect_error(session_new("S", "c", "a", task = "detection",
                           detection_guess = 0.5,
                           stimulus_loader = function(id, type) NULL),
               "\\[0, 0.5\\)")
  expect_error(combined_new("S", "c", "a", detection_guess = -0.01,
                            stimulus_loader = function(id, type) NULL),
               "\\[0, 0.5\\)")
  run <- function(first_yes_levels) {
    s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                     n_trials = 15, catch_rate = 0, detection_guess = 0,
                     stimulus_loader = function(id, type) NULL)
    obs <- simulate_detection_observer(-28, fa_rate = 0, seed = 3)
    k <- 0
    while (!is.null(tr <- session_next(s))) {
      k <- k + 1
      yes <- if (k <= first_yes_levels) TRUE else
        obs(tr$level_db, present = !isTRUE(tr$catch))
      session_answer(s, if (yes) "yes" else "no")
    }
    session_results(s)$summary
  }
  set.seed(5)
  clean <- run(0)
  expect_equal(clean$guess_used, 0)
  expect_true(all(is.finite(c(clean$threshold_db, clean$threshold_sd,
                              clean$ci_lo, clean$ci_hi, clean$l80_db))))
  # a first "yes" at the starting level and an all-"yes" extreme stay finite
  one <- run(1)
  expect_true(all(is.finite(c(one$threshold_db, one$threshold_sd, one$l80_db))))
  allyes <- run(15)
  expect_true(all(is.finite(c(allyes$threshold_db, allyes$threshold_sd))))
})

test_that("single-task detection keeps its engine guess of 0.05", {
  s <- suppressWarnings(session_new("S", "c", "a", task = "detection", engine = "questplus",
                   n_trials = 6, catch_rate = 0, stimulus_loader = function(id, type) NULL))
  expect_null(s$cfg$detection_guess)
  expect_equal(s$tracks[["a"]]$engine$guess, 0.05)
})
