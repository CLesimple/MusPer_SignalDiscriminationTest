test_that("QUEST+ recovers a known threshold", {
  true_thr <- -10
  obs <- simulate_observer(true_threshold = true_thr, slope = 0.5, seed = 7)
  eng <- MusPerDiscrimination:::questplus_new()

  for (i in seq_len(80)) {
    lvl <- MusPerDiscrimination:::engine_next_level(eng)
    correct <- obs(lvl)
    eng <- MusPerDiscrimination:::engine_update(eng, lvl, correct)
  }
  est <- MusPerDiscrimination:::engine_threshold(eng)

  expect_true(is.finite(est$threshold))
  expect_lt(abs(est$threshold - true_thr), 6)
  expect_lte(est$ci_lo, est$threshold)
  expect_gte(est$ci_hi, est$threshold)
})

test_that("Levitt staircase converges toward threshold", {
  true_thr <- -8
  obs <- simulate_observer(true_threshold = true_thr, slope = 0.6, seed = 3)
  eng <- MusPerDiscrimination:::levitt_new(start_level = 10)

  for (i in seq_len(120)) {
    lvl <- MusPerDiscrimination:::engine_next_level(eng)
    correct <- obs(lvl)
    eng <- MusPerDiscrimination:::engine_update(eng, lvl, correct)
  }
  est <- MusPerDiscrimination:::engine_threshold(eng)

  expect_true(is.finite(est$threshold))
  # 2-down/1-up targets ~70.7% correct, somewhat above the 50% threshold point.
  expect_lt(abs(est$threshold - true_thr), 10)
})
