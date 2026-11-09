#' Create a simulated observer for dry runs
#'
#' Returns a closure that mimics a listener performing the single-interval
#' music-vs-noise discrimination task. Given a presented level (in dB, the
#' broadband gain applied to the soft part), the observer returns a logical
#' indicating whether the trial was answered **correctly**. Responses are drawn
#' from a logistic psychometric function parameterised by threshold, slope,
#' lapse rate and guess rate.
#'
#' This enables the full adaptive pipeline ([run_test()]) to be exercised with
#' no human listener and no audio playback.
#'
#' The probability of a correct response at level `x` is
#' \deqn{P(x) = guess + (1 - guess - lapse) / (1 + exp(-slope * (x - threshold)))}
#' where `guess` is the chance rate (0.5 for a two-alternative music/noise
#' judgement) and `lapse` is the stimulus-independent error rate at high levels.
#'
#' @param true_threshold Level (dB) at which performance reaches the midpoint of
#'   the psychometric function. Defaults to -12.
#' @param slope Logistic slope (per dB). Larger values give a steeper function.
#'   Defaults to 0.5.
#' @param lapse Lapse rate: probability of an incorrect response regardless of
#'   level. Defaults to 0.02.
#' @param guess Guess rate (lower asymptote). For a music/noise choice this is
#'   0.5. Defaults to 0.5.
#'
#' @return A function of a single argument `level` (dB) returning a logical
#'   scalar: `TRUE` for a correct response, `FALSE` otherwise. The function also
#'   carries the generating parameters as attributes for inspection.
#'
#' @examples
#' obs <- simulate_observer(true_threshold = -12, slope = 0.5)
#' mean(vapply(rep(0, 200), obs, logical(1)))    # high: well above threshold
#' mean(vapply(rep(-30, 200), obs, logical(1)))  # near guess: well below
#'
#' @param seed Optional integer seed (calls [set.seed()] once when the observer
#'   is created) for reproducible simulations.
#'
#' @export
simulate_observer <- function(true_threshold = -12, slope = 0.5,
                              lapse = 0.02, guess = 0.5, seed = NULL) {
  if (slope <= 0) stop("`slope` must be positive.", call. = FALSE)
  if (lapse < 0 || lapse >= 1) stop("`lapse` must be in [0, 1).", call. = FALSE)
  if (guess < 0 || guess >= 1) stop("`guess` must be in [0, 1).", call. = FALSE)
  if (!is.null(seed)) set.seed(seed)

  p_correct <- function(level) {
    guess + (1 - guess - lapse) / (1 + exp(-slope * (level - true_threshold)))
  }

  obs <- function(level) {
    stats::runif(1) < p_correct(level)
  }
  attr(obs, "task") <- "recognition"
  attr(obs, "true_threshold") <- true_threshold
  attr(obs, "slope") <- slope
  attr(obs, "lapse") <- lapse
  attr(obs, "guess") <- guess
  obs
}

#' Create a simulated observer for the detection task
#'
#' Returns a closure mimicking a listener in the yes/no detection task. Given
#' the presented level and whether the soft part was present, it returns
#' `TRUE` if the simulated listener answers "yes" (heard the soft part). On
#' signal trials P(yes) follows the same logistic function as
#' [simulate_observer()] with `fa_rate` as the lower asymptote; on catch trials
#' (`present = FALSE`) P(yes) equals `fa_rate`.
#'
#' @param true_threshold Level (dB) at the midpoint of the psychometric
#'   function. Defaults to -20.
#' @param slope Logistic slope (per dB). Defaults to 0.5.
#' @param lapse Probability of a "no" at very high levels. Defaults to 0.02.
#' @param fa_rate False-alarm rate (probability of "yes" when nothing is
#'   presented). Defaults to 0.05.
#' @param seed Optional integer seed.
#'
#' @return A function `function(level, present = TRUE)` returning a logical
#'   scalar (`TRUE` = "yes"). Generating parameters are stored as attributes
#'   and `attr(, "task")` is `"detection"`.
#'
#' @examples
#' obs <- simulate_detection_observer(true_threshold = -20)
#' mean(vapply(rep(0, 200), obs, logical(1)))               # mostly "yes"
#' mean(vapply(rep(0, 200), obs, logical(1), present = FALSE))  # ~ fa_rate
#'
#' @export
simulate_detection_observer <- function(true_threshold = -20, slope = 0.5,
                                        lapse = 0.02, fa_rate = 0.05,
                                        seed = NULL) {
  if (slope <= 0) stop("`slope` must be positive.", call. = FALSE)
  if (lapse < 0 || lapse >= 1) stop("`lapse` must be in [0, 1).", call. = FALSE)
  if (fa_rate < 0 || fa_rate >= 1) {
    stop("`fa_rate` must be in [0, 1).", call. = FALSE)
  }
  if (!is.null(seed)) set.seed(seed)

  obs <- function(level, present = TRUE) {
    p_yes <- if (isTRUE(present)) {
      .musper_pcorrect(level, true_threshold, slope, lapse, fa_rate)
    } else {
      fa_rate
    }
    stats::runif(1) < p_yes
  }
  attr(obs, "task") <- "detection"
  attr(obs, "true_threshold") <- true_threshold
  attr(obs, "slope") <- slope
  attr(obs, "lapse") <- lapse
  attr(obs, "fa_rate") <- fa_rate
  obs
}
