test_that("observer is monotonic in level", {
  obs <- simulate_observer(true_threshold = -12, slope = 0.5, seed = 1)

  # Average response over many trials should increase with level.
  rate <- function(level, n = 2000) {
    mean(vapply(seq_len(n), function(i) isTRUE(obs(level)), logical(1)))
  }

  low  <- rate(-40)   # well below threshold -> near guess rate
  mid  <- rate(-12)   # at threshold
  high <- rate(20)    # well above threshold -> near ceiling

  expect_lt(low, mid)
  expect_lt(mid, high)
  expect_gt(high, 0.9)
  expect_lt(low, 0.65)
})

test_that("observer respects guess and lapse asymptotes", {
  obs <- simulate_observer(true_threshold = 0, slope = 1,
                           guess = 0.5, lapse = 0.02, seed = 42)
  rate <- function(level, n = 4000) {
    mean(vapply(seq_len(n), function(i) isTRUE(obs(level)), logical(1)))
  }
  expect_gt(rate(-50), 0.40)   # floor near guess rate (0.5)
  expect_lt(rate(-50), 0.60)
  expect_gt(rate(50), 0.93)    # ceiling near 1 - lapse
})
