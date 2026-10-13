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
#' @export
simulate_observer <- function(true_threshold = -12, slope = 0.5,
                              lapse = 0.02, guess = 0.5) {
  if (slope <= 0) stop("`slope` must be positive.", call. = FALSE)
  if (lapse < 0 || lapse >= 1) stop("`lapse` must be in [0, 1).", call. = FALSE)
  if (guess < 0 || guess >= 1) stop("`guess` must be in [0, 1).", call. = FALSE)

  p_correct <- function(level) {
    guess + (1 - guess - lapse) / (1 + exp(-slope * (level - true_threshold)))
  }

  obs <- function(level) {
    stats::runif(1) < p_correct(level)
  }
  attr(obs, "true_threshold") <- true_threshold
  attr(obs, "slope") <- slope
  attr(obs, "lapse") <- lapse
  attr(obs, "guess") <- guess
  obs
}
