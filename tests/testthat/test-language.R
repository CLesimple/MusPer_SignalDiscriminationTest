test_that("German texts match the requested wording", {
  expect_equal(musper_text("listen", "de"), "Zuh\u00f6ren")
  expect_equal(response_button_text("recognition", "de"),
               c("Musik", "Rauschen"))
  expect_equal(response_button_text("detection", "de"),
               c("Ja, ich habe es geh\u00f6rt", "Nein, nichts zu h\u00f6ren"))
  expect_equal(response_button_text("recognition", "en"),
               c("MUSIC", "NOISE"))
  expect_equal(musper_text("listen", "en"), "Listen...")
})

test_that("every English text has a German counterpart and vice versa", {
  expect_setequal(names(MusPerDiscrimination:::.musper_texts$en),
                  names(MusPerDiscrimination:::.musper_texts$de))
  expect_setequal(names(musper_languages()), c("en", "de"))
})

test_that("unknown language or text key is rejected", {
  expect_error(musper_text("listen", "fr"), "language")
  expect_error(musper_text("nope", "de"), "Unknown text key")
  expect_error(MusPerDiscrimination:::session_new("S", "c", "a", language = "xx"),
               "language")
  expect_error(run_test("S", "c", samples = "a", language = "xx",
                        observer = simulate_observer(seed = 1),
                        output_dir = tempfile()), "language")
})

for (task in c("recognition", "detection")) {
  test_that(paste("language is stored, labels stay canonical:", task), {
    obs <- if (task == "detection") {
      simulate_detection_observer(seed = 2)
    } else {
      simulate_observer(seed = 2)
    }
    res <- run_test("S30", "c", samples = c("a", "b"), task = task,
                    observer = obs, output_dir = tempfile("musper_de_"),
                    n_trials = 8, language = "de")
    expect_true(all(res$history$language == "de"))
    expect_true(all(res$summary$language == "de"))
    expect_true("language" %in% names(read.csv(res$files[["history"]])))
    expect_true("language" %in% names(read.csv(res$files[["summary"]])))
    allowed <- if (task == "detection") c("yes", "no") else c("music", "noise")
    expect_true(all(res$history$response %in% allowed))
    expect_false(any(grepl("Ja|Nein|Musik|Rauschen", res$history$response)))
  })
}

test_that("default language is English and in both output files", {
  res <- run_test("S31", "c", samples = "a", observer = simulate_observer(seed = 3),
                  output_dir = tempfile(), n_trials = 5)
  expect_true(all(res$history$language == "en"))
  expect_true(all(res$summary$language == "en"))
})

test_that("app builds with a German default language", {
  app <- suppressWarnings(MusPerDiscrimination:::build_app(
    tempfile(), tempfile(), samples_dir = tempfile(), language = "de"))
  expect_s3_class(app, "shiny.appobj")
  expect_error(MusPerDiscrimination:::build_app(tempfile(), tempfile(),
                                                language = "xx"), "language")
})
