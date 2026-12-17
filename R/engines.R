#' Adaptive engines for the single-interval music/noise task
#'
#' Internal helpers implementing two interchangeable adaptive tracks behind a
#' common interface:
#' \itemize{
#'   \item \strong{QUEST+} - a compact Bayesian grid estimator that maintains a
#'     posterior over (threshold, slope), places each trial at the level that
#'     minimises the expected posterior entropy, and reports the posterior-mean
#'     threshold with a credible interval.
#'   \item \strong{Levitt} - a transformed up-down (2-down/1-up) staircase with
#'     configurable step sizes and a reversal-based threshold estimate.
#' }
#'
#' Each engine is created with a `*_new()` constructor and advanced with an
#' `engine_update()` call that takes the response to the level the engine last
#' proposed. `engine_next_level()` returns the level for the next trial and
#' `engine_threshold()` returns the current estimate. These are not exported;
#' they are orchestrated by [run_test()].
#'
#' @keywords internal
#' @name engines
NULL

# ---- Psychometric model shared with the simulated observer ------------------

.musper_pcorrect <- function(level, threshold, slope, lapse = 0.02,
                             guess = 0.5) {
  guess + (1 - guess - lapse) / (1 + exp(-slope * (level - threshold)))
}

# ---- QUEST+ (Bayesian grid) -------------------------------------------------

#' @rdname engines
#' @keywords internal
questplus_new <- function(levels = seq(-60, 20, by = 1),
                          thresholds = seq(-60, 20, by = 1),
                          slopes = c(0.2, 0.35, 0.5, 0.75, 1),
                          lapse = 0.02, guess = 0.5, threshold_prior = NULL) {
  grid <- expand.grid(threshold = thresholds, slope = slopes,
                      KEEP.OUT.ATTRS = FALSE)
  # Flat prior by default. `threshold_prior = list(centre, sd)` gives a
  # Gaussian prior over the threshold (flat over slope), truncated to the grid.
  prior <- if (is.null(threshold_prior)) {
    rep(1 / nrow(grid), nrow(grid))
  } else {
    lp <- -0.5 * ((grid$threshold - threshold_prior$centre) /
                    threshold_prior$sd)^2
    p <- exp(lp - max(lp))
    p / sum(p)
  }

  # Pre-compute P(correct | level, param) for every (level, grid) pair.
  pc <- outer(
    seq_len(nrow(grid)), seq_along(levels),
    FUN = function(i, j) {
      .musper_pcorrect(levels[j], grid$threshold[i], grid$slope[i],
                       lapse, guess)
    }
  )  # rows = grid params, cols = candidate levels

  structure(
    list(levels = levels, grid = grid, log_post = log(prior),
         pc = pc, lapse = lapse, guess = guess,
         slopes = slopes, thresholds = thresholds,
         threshold_prior = threshold_prior,
         history_levels = numeric(0), history_correct = logical(0),
         last_level = NULL, trials = 0L),
    class = c("musper_questplus", "musper_engine")
  )
}

#' @rdname engines
#' @keywords internal
questplus_refit <- function(engine, guess) {
  # Rebuild the posterior from the stored trial history under a different
  # guess (false-alarm) rate; used to correct detection thresholds with the
  # false-alarm rate observed on catch trials.
  new <- questplus_new(levels = engine$levels, thresholds = engine$thresholds,
                       slopes = engine$slopes, lapse = engine$lapse,
                       guess = guess, threshold_prior = engine$threshold_prior)
  for (i in seq_along(engine$history_levels)) {
    new <- questplus_update(new, engine$history_levels[i],
                            engine$history_correct[i])
  }
  new
}

#' @rdname engines
#' @keywords internal
questplus_next_level <- function(engine) {
  post <- exp(engine$log_post - max(engine$log_post))
  post <- post / sum(post)

  # Expected entropy of the posterior after a trial at each candidate level.
  ent <- vapply(seq_along(engine$levels), function(j) {
    p_c <- engine$pc[, j]
    p_correct <- sum(post * p_c)
    post_c <- post * p_c
    post_i <- post * (1 - p_c)
    sc <- sum(post_c); si <- sum(post_i)
    if (sc > 0) post_c <- post_c / sc
    if (si > 0) post_i <- post_i / si
    h <- function(p) { p <- p[p > 0]; -sum(p * log(p)) }
    p_correct * h(post_c) + (1 - p_correct) * h(post_i)
  }, numeric(1))

  engine$levels[which.min(ent)]
}

#' @rdname engines
#' @keywords internal
questplus_update <- function(engine, level, correct) {
  j <- which.min(abs(engine$levels - level))
  p_c <- engine$pc[, j]
  lik <- if (isTRUE(correct)) p_c else (1 - p_c)
  engine$log_post <- engine$log_post + log(pmax(lik, .Machine$double.eps))
  engine$last_level <- level
  engine$trials <- engine$trials + 1L
  engine$history_levels <- c(engine$history_levels, level)
  engine$history_correct <- c(engine$history_correct, isTRUE(correct))
  engine
}

#' @rdname engines
#' @keywords internal
questplus_threshold <- function(engine, ci = 0.95) {
  post <- exp(engine$log_post - max(engine$log_post))
  post <- post / sum(post)
  thr <- engine$grid$threshold
  # Marginal posterior over threshold.
  agg <- tapply(post, thr, sum)
  t_vals <- as.numeric(names(agg))
  w <- as.numeric(agg)
  mean_thr <- sum(t_vals * w)
  # Credible interval from the marginal CDF.
  ord <- order(t_vals)
  t_sorted <- t_vals[ord]; cdf <- cumsum(w[ord])
  lo <- t_sorted[which(cdf >= (1 - ci) / 2)[1]]
  hi <- t_sorted[which(cdf >= 1 - (1 - ci) / 2)[1]]
  list(threshold = mean_thr, ci_lo = lo, ci_hi = hi)
}

#' @rdname engines
#' @keywords internal
questplus_sd <- function(engine) {
  # Posterior standard deviation (dB) of the threshold, used by the optional
  # precision-based stopping rule.
  post <- exp(engine$log_post - max(engine$log_post))
  post <- post / sum(post)
  agg <- tapply(post, engine$grid$threshold, sum)
  t_vals <- as.numeric(names(agg))
  w <- as.numeric(agg)
  m <- sum(t_vals * w)
  sqrt(sum(w * (t_vals - m)^2))
}

# ---- Levitt transformed up-down staircase -----------------------------------

#' @rdname engines
#' @keywords internal
levitt_new <- function(start_level = 0,
                       step_sizes = c(4, 2),
                       reversals_per_step = c(2, 4),
                       down = 2, up = 1, max_level = Inf) {
  structure(
    list(level = min(start_level, max_level), max_level = max_level,
         step_sizes = step_sizes,
         reversals_per_step = reversals_per_step,
         down = down, up = up,
         consecutive_correct = 0L,
         last_direction = 0L, reversal_count = 0L,
         reversal_levels = numeric(0),
         step_index = 1L, last_level = start_level, trials = 0L),
    class = c("musper_levitt", "musper_engine")
  )
}

#' @rdname engines
#' @keywords internal
levitt_next_level <- function(engine) engine$level

#' @rdname engines
#' @keywords internal
levitt_update <- function(engine, level, correct) {
  engine$last_level <- level
  engine$trials <- engine$trials + 1L
  step <- engine$step_sizes[min(engine$step_index,
                                length(engine$step_sizes))]

  direction <- 0L
  if (isTRUE(correct)) {
    engine$consecutive_correct <- engine$consecutive_correct + 1L
    if (engine$consecutive_correct >= engine$down) {
      direction <- -1L            # harder (lower level) after 2 correct
      engine$consecutive_correct <- 0L
    }
  } else {
    engine$consecutive_correct <- 0L
    direction <- 1L               # easier (higher level) after 1 wrong
  }

  if (direction != 0L) {
    if (engine$last_direction != 0L && direction != engine$last_direction) {
      engine$reversal_count <- engine$reversal_count + 1L
      engine$reversal_levels <- c(engine$reversal_levels, engine$level)
      # Advance to the next (finer) step size once enough reversals seen.
      cum <- cumsum(engine$reversals_per_step)
      engine$step_index <- sum(engine$reversal_count >= cum) + 1L
    }
    engine$last_direction <- direction
    engine$level <- min(engine$level + direction * step, engine$max_level)
  }
  engine
}

#' @rdname engines
#' @keywords internal
levitt_threshold <- function(engine) {
  # Use reversals obtained at the finest step size (skip the coarse-step ones).
  skip <- engine$reversals_per_step[1]
  revs <- engine$reversal_levels
  used <- if (length(revs) > skip) revs[(skip + 1):length(revs)] else revs
  thr <- if (length(used) > 0) mean(used) else engine$level
  list(threshold = thr, ci_lo = NA_real_, ci_hi = NA_real_)
}

# ---- Generic dispatch -------------------------------------------------------

#' @rdname engines
#' @keywords internal
engine_next_level <- function(engine) {
  if (inherits(engine, "musper_questplus")) return(questplus_next_level(engine))
  if (inherits(engine, "musper_levitt"))    return(levitt_next_level(engine))
  stop("Unknown engine type.", call. = FALSE)
}

#' @rdname engines
#' @keywords internal
engine_update <- function(engine, level, correct) {
  if (inherits(engine, "musper_questplus")) {
    return(questplus_update(engine, level, correct))
  }
  if (inherits(engine, "musper_levitt")) {
    return(levitt_update(engine, level, correct))
  }
  stop("Unknown engine type.", call. = FALSE)
}

#' @rdname engines
#' @keywords internal
engine_threshold <- function(engine) {
  if (inherits(engine, "musper_questplus")) return(questplus_threshold(engine))
  if (inherits(engine, "musper_levitt"))    return(levitt_threshold(engine))
  stop("Unknown engine type.", call. = FALSE)
}

#' @rdname engines
#' @keywords internal
engine_sd <- function(engine) {
  # Posterior SD of the threshold (QUEST+); `NA` for the Levitt staircase.
  if (inherits(engine, "musper_questplus")) return(questplus_sd(engine))
  NA_real_
}
