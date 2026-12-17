#' Combined test: detection first, then recognition with a prior
#'
#' Runs the **detection** task (with catch trials) first and then the
#' **recognition** (music vs noise) task for the same samples. For every
#' sample, the detection threshold is turned into a weakly informative prior
#' for the recognition threshold (see [musper_recognition_prior()]), so that
#' the recognition trials start near the region where the listener can hear the
#' soft part at all. The two parts are separate sessions (QUEST+ engine,
#' fixed trial numbers, interleaved samples as in the single-task mode) and
#' write separate `*_history.csv` / `*_summary.csv` files in the usual format.
#'
#' Extra columns identify the link between the two parts: `run_id` (shared by
#' both parts, `<subject>_<condition>_<timestamp>`) and `mode`
#' (`"detect_then_recognize"`). The recognition summary additionally has
#' `prior_used`, `prior_centre_db`, `prior_sd_db`, `prior_offset_db`,
#' `prior_source_threshold_db` and `prior_reason`. The recognition threshold
#' and credible interval in the summary are **posterior** values (prior and
#' data combined).
#'
#' Files are named `<subject>_<condition>_<timestamp>_detection_*.csv` and
#' `..._recognition_*.csv`.
#'
#' @inheritParams run_test
#' @param n_detection Trials per sample in the detection part, including catch
#'   trials. Default 10.
#' @param n_recognition Trials per sample in the recognition part. Default 30.
#' @param catch_rate Fraction of the detection trials without soft part.
#'   Default 0.2.
#' @param observer Optional list `list(detection = ..., recognition = ...)` of
#'   simulated observers ([simulate_detection_observer()],
#'   [simulate_observer()]).
#' @param use_prior If `FALSE` the recognition part uses the flat prior (the
#'   detection part still runs first). Default `TRUE`.
#' @param prior_offset,prior_sd,max_detection_sd See
#'   [musper_recognition_prior()].
#' @param fa_prior Pseudo-counts `c(a, b)` for the false-alarm smoothing of
#'   the detection guess rate, `(n_fa + a) / (n_catch + a + b)`. Default
#'   `c(0.5, 9.5)` (shrinks towards 5 %), chosen for the short detection part
#'   with only about 2 catch trials; the single-task detection test uses
#'   `c(0.5, 0.5)`. See `docs/combined_mode.md`.
#' @param training If `TRUE`, run the combined [run_training()] first
#'   (detection examples, then recognition examples).
#' @return A list with `detection` and `recognition` (each with `summary`,
#'   `history`, `files`), `priors`, `run_id` and `training`.
#' @examples
#' res <- run_test_combined(
#'   "S01", "progA", samples = c("a", "b"),
#'   observer = list(
#'     detection = simulate_detection_observer(true_threshold = -28),
#'     recognition = simulate_observer(true_threshold = -24)),
#'   output_dir = tempdir())
#' res$recognition$summary[, c("sample", "threshold_db", "prior_centre_db")]
#' @seealso [musper_recognition_prior()], [run_test()], [run_app()]
#' @export
run_test_combined <- function(subject_id, condition, samples = NULL,
                              observer = NULL, calibration = NULL,
                              output_dir = ".", n_detection = 10,
                              n_recognition = 30, catch_rate = 0.2,
                              use_prior = TRUE, prior_offset = 4,
                              prior_sd = 8, max_detection_sd = 6,
                              fa_prior = c(0.5, 9.5),
                              extdata_dir = NULL, stimulus_loader = NULL,
                              playback = NULL, responder = NULL, gap_ms = 0,
                              interleave = TRUE, language = "en",
                              training = FALSE, training_level_db = -5) {
  if (is.null(extdata_dir)) {
    extdata_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (is.null(samples) && nzchar(extdata_dir) && dir.exists(extdata_dir)) {
    samples <- list.dirs(extdata_dir, full.names = FALSE, recursive = FALSE)
  }
  if (length(samples) == 0) {
    stop("No samples to test. Provide `samples` or a valid `extdata_dir`.",
         call. = FALSE)
  }
  if (is.null(stimulus_loader)) {
    stimulus_loader <- if (nzchar(extdata_dir) && dir.exists(extdata_dir)) {
      .default_stimulus_loader(extdata_dir)
    } else {
      function(id, type) NULL
    }
  }
  if (!is.null(observer)) {
    ok <- is.list(observer) && all(c("detection", "recognition") %in%
                                     names(observer))
    if (!ok) {
      stop("`observer` must be list(detection = ..., recognition = ...).",
           call. = FALSE)
    }
  } else if (is.null(responder)) {
    responder <- console_responder
  }

  cmb <- combined_new(
    subject_id, condition, samples, n_detection = n_detection,
    n_recognition = n_recognition, catch_rate = catch_rate,
    calibration = calibration,
    playback = if (is.null(observer)) playback else NULL,
    stimulus_loader = stimulus_loader, gap_ms = gap_ms,
    interleave = interleave, language = language, use_prior = use_prior,
    prior_offset = prior_offset, prior_sd = prior_sd,
    max_detection_sd = max_detection_sd, fa_prior = fa_prior)

  train <- NULL
  if (isTRUE(training)) {
    train <- run_training(
      subject_id, condition, samples = samples, task = "combined",
      level_db = training_level_db, observer = observer,
      calibration = calibration, output_dir = output_dir,
      stimulus_loader = stimulus_loader, playback = playback,
      responder = responder, gap_ms = gap_ms, language = language)
  }

  repeat {
    s <- cmb$session
    task <- s$cfg$task
    while (!is.null(trial <- session_next(s))) {
      if (!is.null(observer)) {
        response <- .observer_response(observer[[task]], task, trial,
                                       s$cfg$labels)
      } else {
        session_play(s)
        response <- responder(task, s$cfg$labels, trial)
      }
      session_answer(s, response)
    }
    if (identical(combined_advance(cmb, output_dir), "done")) break
  }
  list(detection = cmb$results$detection, recognition = cmb$results$recognition,
       priors = cmb$priors, run_id = cmb$run_id, training = train)
}

#' Recognition prior from the detection threshold
#'
#' Builds the prior for the recognition threshold of one sample from its
#' detection result. The prior is a Gaussian over the threshold (flat over the
#' slope, as in the single-task mode) centred on `detection threshold +
#' offset`, truncated to the recognition level grid. Its SD combines the
#' assumed between-task spread `sd` with the posterior SD of the detection
#' threshold: `sqrt(sd^2 + detection_sd^2)`, so a less certain detection
#' threshold gives a wider prior.
#'
#' The defaults are based on the pilot (recognition minus detection threshold
#' about -3 to +11 dB): offset +4 dB, SD 8 dB. See `docs/combined_mode.md` for
#' the simulations behind them.
#'
#' The flat prior is used instead (`used = FALSE`, with the reason) if the
#' detection threshold is unreliable: no estimate (`"no_detection"`), fewer
#' than 5 signal trials (`"too_few_trials"`), posterior SD above
#' `max_detection_sd` (`"detection_uncertain"`), threshold within 3 dB of the
#' edge of the detection grid (`"grid_edge"`), or a prior centre outside the
#' recognition grid (`"outside_grid"`).
#'
#' @param detection_summary One row of the detection summary (needs
#'   `threshold_db`, `threshold_sd`, `n_trials`, `n_catch`), or `NULL`.
#' @param offset Expected recognition-minus-detection threshold difference
#'   (dB). Default 4.
#' @param sd Between-task SD (dB). Default 8.
#' @param max_detection_sd Largest detection posterior SD (dB) that is still
#'   trusted. Default 6.
#' @param min_signal_trials Minimum number of detection signal trials. Default 5.
#' @return A list: `used`, `centre`, `sd`, `offset`, `source_threshold`,
#'   `reason` (`"ok"` or the fallback reason).
#' @export
musper_recognition_prior <- function(detection_summary, offset = 4, sd = 8,
                                     max_detection_sd = 6,
                                     min_signal_trials = 5) {
  out <- function(used, reason, centre = NA_real_, sdv = NA_real_,
                  src = NA_real_) {
    list(used = used, centre = centre, sd = sdv, offset = offset,
         source_threshold = src, reason = reason)
  }
  d <- detection_summary
  if (is.null(d) || nrow(d) != 1 || is.na(d$threshold_db)) {
    return(out(FALSE, "no_detection"))
  }
  src <- d$threshold_db
  n_signal <- d$n_trials - d$n_catch
  if (n_signal < min_signal_trials) {
    return(out(FALSE, "too_few_trials", src = src))
  }
  det_sd <- d$threshold_sd
  if (is.na(det_sd) || det_sd > max_detection_sd) {
    return(out(FALSE, "detection_uncertain", src = src))
  }
  if (src <= -80 + 3 || src >= 20 - 3) {
    return(out(FALSE, "grid_edge", src = src))
  }
  centre <- src + offset
  if (centre < -60 || centre > 20) {
    return(out(FALSE, "outside_grid", src = src))
  }
  out(TRUE, "ok", centre = centre, sdv = sqrt(sd^2 + det_sd^2), src = src)
}

.prior_columns <- function(p) {
  data.frame(
    prior_used = isTRUE(p$used), prior_centre_db = p$centre,
    prior_sd_db = p$sd, prior_offset_db = p$offset,
    prior_source_threshold_db = p$source_threshold,
    prior_reason = p$reason, stringsAsFactors = FALSE)
}

# ---- Combined state machine (used by run_test_combined() and the app) -------

# Defaults of the combined mode (placeholders chosen by the user).
musper_combined_defaults <- function() {
  list(n_detection = 10, n_recognition = 30, catch_rate = 0.2,
       prior_offset = 4, prior_sd = 8, fa_prior = c(0.5, 9.5))
}

combined_new <- function(subject_id, condition, samples, n_detection = 10,
                         n_recognition = 30, catch_rate = 0.2,
                         calibration = NULL, playback = NULL,
                         stimulus_loader = NULL, gap_ms = 0,
                         interleave = TRUE, language = "en",
                         use_prior = TRUE, prior_offset = 4, prior_sd = 8,
                         max_detection_sd = 6, fa_prior = c(0.5, 9.5)) {
  if (!is.numeric(n_detection) || n_detection < 1 ||
      !is.numeric(n_recognition) || n_recognition < 1) {
    stop("`n_detection` and `n_recognition` must be >= 1.", call. = FALSE)
  }
  cmb <- new.env(parent = emptyenv())
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  cmb$run_id <- paste(subject_id, condition, stamp, sep = "_")
  cmb$cfg <- list(
    subject_id = subject_id, condition = condition, samples = unique(samples),
    n_detection = n_detection, n_recognition = n_recognition,
    catch_rate = catch_rate, calibration = calibration, playback = playback,
    stimulus_loader = stimulus_loader, gap_ms = gap_ms,
    interleave = interleave, language = language, use_prior = use_prior,
    prior_offset = prior_offset, prior_sd = prior_sd,
    max_detection_sd = max_detection_sd, fa_prior = fa_prior)
  cmb$part <- "detection"
  cmb$results <- list(detection = NULL, recognition = NULL)
  cmb$priors <- NULL
  cmb$session <- .combined_session(cmb, "detection")
  cmb
}

.combined_session <- function(cmb, task, priors = NULL) {
  cfg <- cmb$cfg
  session_new(
    cfg$subject_id, cfg$condition, cfg$samples, task = task,
    engine = "questplus",
    n_trials = if (task == "detection") cfg$n_detection else cfg$n_recognition,
    catch_rate = cfg$catch_rate, calibration = cfg$calibration,
    playback = cfg$playback, stimulus_loader = cfg$stimulus_loader,
    gap_ms = cfg$gap_ms, interleave = cfg$interleave, language = cfg$language,
    priors = priors, fa_prior = cfg$fa_prior,
    run_cols = list(run_id = cmb$run_id, mode = "detect_then_recognize"))
}

# Call when the active session has no more trials: writes its files and, after
# the detection part, builds the recognition session with the priors. Returns
# the new part ("recognition" or "done").
combined_advance <- function(cmb, output_dir) {
  s <- cmb$session
  task <- s$cfg$task
  res <- session_results(s)
  files <- session_write(s, output_dir, tag = task)
  cmb$results[[task]] <- list(summary = res$summary, history = res$history,
                              files = files)
  if (task == "recognition") {
    cmb$part <- "done"
    return("done")
  }
  cfg <- cmb$cfg
  det <- res$summary
  priors <- lapply(cfg$samples, function(id) {
    if (!cfg$use_prior) {
      p <- musper_recognition_prior(NULL, cfg$prior_offset, cfg$prior_sd)
      p$reason <- "disabled"
      return(p)
    }
    musper_recognition_prior(det[det$sample == id, ], cfg$prior_offset,
                             cfg$prior_sd, cfg$max_detection_sd)
  })
  names(priors) <- cfg$samples
  cmb$priors <- priors
  cmb$session <- .combined_session(cmb, "recognition", priors)
  cmb$part <- "recognition"
  "recognition"
}

# Write what exists of an aborted combined run (partial files).
combined_abort <- function(cmb, output_dir) {
  session_write(cmb$session, output_dir, partial = TRUE,
                tag = cmb$session$cfg$task)
}
