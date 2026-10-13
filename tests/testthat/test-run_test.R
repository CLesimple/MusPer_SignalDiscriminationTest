test_that("run_test writes CSVs and returns one summary row per sample", {
  out <- tempfile("musper_out_")
  dir.create(out)

  samples <- c("sampleA", "sampleB")
  res <- run_test(
    subject_id = "S01",
    condition  = "progA",
    samples    = samples,
    engine     = "questplus",
    observer   = simulate_observer(true_threshold = -12, slope = 0.5, seed = 1),
    output_dir = out,
    n_trials   = 30,
    stimulus_loader = function(id, type) NULL
  )

  expect_equal(nrow(res$summary), length(samples))
  expect_setequal(res$summary$sample, samples)
  expect_equal(nrow(res$history), length(samples) * 30)

  expect_true(file.exists(res$files[["history"]]))
  expect_true(file.exists(res$files[["summary"]]))

  hist <- utils::read.csv(res$files[["history"]])
  expect_true(all(c("sample", "trial", "stimulus", "level_db",
                    "response_correct", "engine") %in% names(hist)))
})

test_that("run_test works with the Levitt engine", {
  out <- tempfile("musper_out_lev_")
  dir.create(out)

  res <- run_test(
    subject_id = "S02",
    condition  = "progB",
    samples    = "sampleA",
    engine     = "levitt",
    observer   = simulate_observer(true_threshold = -8, slope = 0.6, seed = 2),
    output_dir = out,
    n_trials   = 40,
    stimulus_loader = function(id, type) NULL
  )

  expect_equal(nrow(res$summary), 1)
  expect_true(is.finite(res$summary$threshold_db))
})
