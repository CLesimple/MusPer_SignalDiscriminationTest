#' Combined test: detection first, then recognition with a prior and a floor
#'
#' Runs the **detection** task first and then the **recognition** (music vs
#' noise) task for the same samples. Design (see `docs/floor_release.md`):
#' by default 15 detection trials and 25 recognition trials per sample, with
#' **no catch trials** in the detection part (the listener is instructed to
#' answer "silence" when unsure; the false-alarm rate is therefore not
#' measured, a fixed guess rate `detection_guess` (default 0) is used instead and
#' reported as `guess_used`). Only samples A-C are used by default.
#'
#' For every sample the detection result is used twice in the recognition
#' part:
#' \itemize{
#'   \item a weakly informative **prior** on the recognition threshold (see
#'     [musper_recognition_prior()]);
#'   \item a **floor**: the recognition levels presented are restricted to
#'     `>=` the level where the soft part is heard `floor_heard` of the time
#'     (default 0.5, i.e. the detection threshold; 0.8 is also possible; see
#'     [musper_recognition_floor()]), because far below it most trials are
#'     uninformative. **Release rule:** if the listener answers at least
#'     `release_k` (12) of the first `release_n` (15) recognition items of a
#'     sample correctly (chance probability of that by guessing: 1.8 %), the
#'     floor of that sample is lowered by `release_step_db` (default 2 dB,
#'     roughly the test-retest SD of the detection threshold) for its
#'     remaining items. It is evaluated once, after exactly
#'     `release_n` items, on all of the sample's first `release_n` items (all
#'     of which were presented at or above the floor).
#' }
#' The two parts are separate sessions (QUEST+ engine, fixed trial numbers,
#' interleaved samples as in the single-task mode) and write separate
#' `*_history.csv` / `*_summary.csv` files in the usual format.
#'
#' Extra columns identify the link between the two parts: `run_id` (shared by
#' both parts, `<subject>_<condition>_<timestamp>`) and `mode`
#' (`"detect_then_recognize"`). The detection summary additionally has
#' `l80_db`, the 80 %-heard level, and `heard_inv_slope` (posterior mean of
#' 1 / slope, used to compute any heard level). The recognition summary has
#' `prior_used`, `prior_centre_db`, `prior_sd_db`, `prior_offset_db`,
#' `prior_source_threshold_db`, `prior_reason` and the floor flags
#' `floor_db` (initial floor, `NA` if none), `floor_applied`,
#' `floor_reason`, `floor_released`, `floor_release_trial`,
#' `floor_release_correct`, `floor_lowered_db`, `floor_final_db`,
#' `floor_hit` (threshold estimate within 1 dB of the final floor: the
#' estimate is then censored, the true threshold may be lower), `floor_heard`
#' (heard fraction that defines the floor), `floor_release_step_db` (dB the floor
#' is lowered by on release; `floor_lowered_db` is the resulting level) and
#' `floor_margin_db`; the
#' recognition history has `floor_db`, the floor in
#' force at each trial. The recognition threshold and credible interval in the
#' summary are **posterior** values (prior and data combined).
#'
#' Files are named `<subject>_<condition>_<timestamp>_detection_*.csv` and
#' `..._recognition_*.csv`.
#'
#' @inheritParams run_test
#' @param samples Sample IDs. Default `NULL`: `sampleA`-`sampleC` (sample D
#'   is available but not part of the default selection).
#' @param n_detection Trials per sample in the detection part, including catch
#'   trials. Default 15.
#' @param n_recognition Trials per sample in the recognition part. Default 25.
#' @param catch_rate Fraction of the detection trials without soft part.
#'   Default 0 (no catch trials).
#' @param observer Optional list `list(detection = ..., recognition = ...)` of
#'   simulated observers ([simulate_detection_observer()],
#'   [simulate_observer()]).
#' @param use_prior If `FALSE` the recognition part uses the flat prior (the
#'   detection part still runs first). Default `TRUE`.
#' @param prior_offset,prior_sd,max_detection_sd See
#'   [musper_recognition_prior()].
#' @param fa_prior Pseudo-counts `c(a, b)` for the false-alarm smoothing of
#'   the detection guess rate, `(n_fa + a) / (n_catch + a + b)`; only used if
#'   `catch_rate > 0`. Default `c(0.5, 9.5)` (shrinks towards 5 %); the
#'   single-task detection test uses `c(0.5, 0.5)`. See `docs/combined_mode.md`.
#' @param detection_guess Fixed guess (false-alarm) rate of the detection
#'   function, used by the engine and reported as `guess_used` when there are
#'   no catch trials. Default 0: the conservative instruction ("answer NO if
#'   unsure") makes a "yes" when nothing is heard very unlikely, and items are
#'   too precious for catch trials. With a guess of 0 a false "yes" at a
#'   very low level pulls the threshold estimate down, see
#'   `docs/release_mode.md`. Use e.g. 0.05 if listeners tend to guess "yes".
#' @param use_floor If `FALSE`, no floor (prior only). Default `TRUE`.
#' @param floor_heard Heard fraction that defines the floor: the level where
#'   the (logistic part of the) detection function reaches this value.
#'   Default 0.5 (detection threshold); 0.8 is the stricter floor of earlier
#'   versions.
#' @param floor_margin dB added to that level. Default 0.
#' @param release_k,release_n Release rule, see above. `release_k = NULL`
#'   disables the release (the floor then stays for the whole run).
#'   Defaults 12 of 15.
#' @param release_step_db dB the floor is lowered by when the release rule
#'   fires. Default 2.
#' @param training If `TRUE`, run the combined [run_training()] first
#'   (detection examples, then recognition examples).
#' @return A list with `detection` and `recognition` (each with `summary`,
#'   `history`, `files`), `priors`, `floors`, `run_id` and `training`.
#' @examples
#' res <- run_test_combined(
#'   "S01", "progA", samples = c("a", "b"),
#'   observer = list(
#'     detection = simulate_detection_observer(true_threshold = -28),
#'     recognition = simulate_observer(true_threshold = -24)),
#'   output_dir = tempdir())
#' res$recognition$summary[, c("sample", "threshold_db", "floor_db",
#'                             "floor_released")]
#' @seealso [musper_recognition_prior()], [musper_recognition_floor()],
#'   [run_test()], [run_app()]
#' @export
run_test_combined <- function(subject_id, condition, samples = NULL,
                              observer = NULL, calibration = NULL,
                              output_dir = ".", n_detection = 15,
                              n_recognition = 25, catch_rate = 0,
                              use_prior = TRUE, prior_offset = 4,
                              prior_sd = 8, max_detection_sd = 6,
                              fa_prior = c(0.5, 9.5), detection_guess = 0,
                              use_floor = TRUE, floor_heard = 0.5,
                              floor_margin = 0, release_k = 12,
                              release_n = 15, release_step_db = 2,
                              extdata_dir = NULL, stimulus_loader = NULL,
                              playback = NULL, responder = NULL, gap_ms = 0,
                              interleave = TRUE, language = "en",
                              training = FALSE, training_level_db = -5) {
  if (is.null(extdata_dir)) {
    extdata_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (is.null(samples) && nzchar(extdata_dir) && dir.exists(extdata_dir)) {
    samples <- .combined_default_samples(
      list.dirs(extdata_dir, full.names = FALSE, recursive = FALSE))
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
    max_detection_sd = max_detection_sd, fa_prior = fa_prior,
    detection_guess = detection_guess, use_floor = use_floor,
    floor_heard = floor_heard, floor_margin = floor_margin,
    release_k = release_k, release_n = release_n,
    release_step_db = release_step_db)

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
       priors = cmb$priors, floors = cmb$floors, run_id = cmb$run_id,
       training = train)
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
  reason <- .detection_reason(d, max_detection_sd, min_signal_trials)
  src <- if (is.null(d) || nrow(d) != 1) NA_real_ else d$threshold_db
  if (reason != "ok") {
    return(out(FALSE, reason, src = if (reason == "no_detection") NA_real_ else src))
  }
  centre <- src + offset
  if (centre < -60 || centre > 20) {
    return(out(FALSE, "outside_grid", src = src))
  }
  out(TRUE, "ok", centre = centre, sdv = sqrt(sd^2 + d$threshold_sd^2),
      src = src)
}

# Is the detection result of one sample reliable enough to build a prior or a
# floor from? "ok" or the reason why not.
.detection_reason <- function(d, max_detection_sd = 6, min_signal_trials = 5) {
  if (is.null(d) || nrow(d) != 1 || is.na(d$threshold_db)) {
    return("no_detection")
  }
  if (d$n_trials - d$n_catch < min_signal_trials) return("too_few_trials")
  if (is.na(d$threshold_sd) || d$threshold_sd > max_detection_sd) {
    return("detection_uncertain")
  }
  if (d$threshold_db <= -80 + 3 || d$threshold_db >= 20 - 3) {
    return("grid_edge")
  }
  "ok"
}

# Posterior-mean level at which the heard function (the logistic part of the
# detection function, without guess and lapse) reaches 80 %:
# threshold + log(4) / slope.
.heard_l80 <- function(engine) {
  post <- exp(engine$log_post - max(engine$log_post))
  post <- post / sum(post)
  sum(post * (engine$grid$threshold + log(4) / engine$grid$slope))
}

# Posterior mean of 1 / slope: with the posterior mean threshold it gives the
# level of any heard fraction h as threshold + qlogis(h) * inv_slope.
.heard_inv_slope <- function(engine) {
  post <- exp(engine$log_post - max(engine$log_post))
  post <- post / sum(post)
  sum(post / engine$grid$slope)
}

#' Recognition floor from the detection result
#'
#' Lowest level at which the recognition part presents the soft signal of one
#' sample: the level where the (logistic part of the) detection function
#' reaches `heard` (`threshold + qlogis(heard) / slope`; posterior mean over
#' the detection posterior, computed from the detection summary columns
#' `threshold_db` and `heard_inv_slope`) plus `margin`, rounded up to the 1 dB
#' level grid. With `heard = 0.5` (default) that is the detection threshold,
#' with `heard = 0.8` the level heard 80 % of the time. Far below it most
#' recognition trials are uninformative because the soft part is not heard
#' (the listener then guesses). Same reliability rules as
#' [musper_recognition_prior()]; if the detection result is unreliable there
#' is no floor (`applied = FALSE`, with the reason).
#'
#' `lowered_db` is the level the floor drops to when the release rule fires
#' (see [run_test_combined()]): the floor minus `release_step_db`.
#'
#' @inheritParams musper_recognition_prior
#' @param margin dB added to the floor level. Default 0.
#' @param heard Heard fraction that defines the floor, in (0, 1). Default 0.5.
#' @param release_step_db dB the floor is lowered by when the release rule
#'   fires, `>= 0`. Default 2.
#' @return A list: `applied`, `db` (`NA` if none), `reason` (`"ok"` or the
#'   fallback reason), `level_db` (floor level before rounding and margin),
#'   `heard`, `release_step_db`, `lowered_db`, `margin`.
#' @export
musper_recognition_floor <- function(detection_summary, margin = 0,
                                     max_detection_sd = 6,
                                     min_signal_trials = 5, heard = 0.5,
                                     release_step_db = 2) {
  .check_heard(heard, release_step_db)
  d <- detection_summary
  reason <- .detection_reason(d, max_detection_sd, min_signal_trials)
  lvl <- if (reason == "ok") .heard_level(d, heard) else NA_real_
  if (reason == "ok" && is.na(lvl)) reason <- "no_detection"
  if (reason != "ok") {
    return(list(applied = FALSE, db = NA_real_, reason = reason,
                level_db = NA_real_, heard = heard,
                release_step_db = release_step_db, lowered_db = NA_real_,
                margin = margin))
  }
  db <- ceiling(lvl + margin)
  list(applied = TRUE, db = db, reason = "ok", level_db = lvl, heard = heard,
       release_step_db = release_step_db, lowered_db = db - release_step_db,
       margin = margin)
}

.check_heard <- function(heard, release_step_db) {
  ok <- is.numeric(heard) && length(heard) == 1 && !is.na(heard) &&
    heard > 0 && heard < 1 &&
    is.numeric(release_step_db) && length(release_step_db) == 1 &&
    !is.na(release_step_db) && release_step_db >= 0
  if (!ok) {
    stop("`floor_heard` must be in (0, 1) and `release_step_db` >= 0.",
         call. = FALSE)
  }
  invisible(TRUE)
}

# Level where the heard function reaches `h`, from a detection summary row.
.heard_level <- function(d, h) {
  if (isTRUE(all.equal(h, 0.5))) return(d$threshold_db)
  inv <- d$heard_inv_slope
  if (is.null(inv) || is.na(inv)) return(NA_real_)
  d$threshold_db + stats::qlogis(h) * inv
}

#' One-line overview of the floor flags per sample
#'
#' Turns the recognition summary of the combined mode into one short text line
#' per sample (floor applied / released / threshold at the floor), for a
#' quick overview at the end of a run (also shown in the app).
#'
#' @param summary Recognition summary (`run_test_combined()$recognition$summary`).
#' @return Character vector, one element per row; `character(0)` if the
#'   summary has no floor columns (single-task mode).
#' @examples
#' res <- run_test_combined(
#'   "S01", "progA", samples = c("a", "b"),
#'   observer = list(
#'     detection = simulate_detection_observer(true_threshold = -28),
#'     recognition = simulate_observer(true_threshold = -24)),
#'   output_dir = tempdir())
#' musper_floor_overview(res$recognition$summary)
#' @export
musper_floor_overview <- function(summary) {
  if (is.null(summary) || !"floor_applied" %in% names(summary)) {
    return(character(0))
  }
  vapply(seq_len(nrow(summary)), function(i) {
    r <- summary[i, ]
    fl <- if (!isTRUE(r$floor_applied)) {
      paste0("no floor (", r$floor_reason, ")")
    } else if (isTRUE(r$floor_released)) {
      sprintf("floor %g dB released to %g dB after %d items (%d correct)",
              r$floor_db, r$floor_final_db, r$floor_release_trial,
              r$floor_release_correct)
    } else {
      sprintf("floor %g dB kept%s", r$floor_db,
              if (is.na(r$floor_release_correct)) "" else
                sprintf(" (%d correct in the first items)",
                        r$floor_release_correct))
    }
    paste0(r$sample, ": threshold ", sprintf("%.1f", r$threshold_db),
           " dB; ", fl,
           if (isTRUE(r$floor_hit)) " - AT FLOOR (censored)" else "")
  }, character(1))
}

.floor_columns <- function(tr, threshold) {
  f <- tr$floor
  applied <- isTRUE(f$applied)
  final <- if (applied) tr$floor_now else NA_real_
  data.frame(
    floor_db = if (applied) f$db else NA_real_,
    floor_applied = applied,
    floor_reason = if (is.null(f)) "none" else f$reason,
    floor_released = tr$released,
    floor_release_trial = tr$release_trial,
    floor_release_correct = tr$release_correct,
    floor_lowered_db = if (tr$released) tr$floor_now else NA_real_,
    floor_final_db = final,
    floor_hit = applied && threshold <= final + 1,
    floor_heard = if (applied) f$heard else NA_real_,
    floor_release_step_db = if (applied) f$release_step_db else NA_real_,
    floor_margin_db = if (applied) f$margin else NA_real_,
    stringsAsFactors = FALSE)
}

.prior_columns <- function(p) {
  data.frame(
    prior_used = isTRUE(p$used), prior_centre_db = p$centre,
    prior_sd_db = p$sd, prior_offset_db = p$offset,
    prior_source_threshold_db = p$source_threshold,
    prior_reason = p$reason, stringsAsFactors = FALSE)
}

# ---- Combined state machine (used by run_test_combined() and the app) -------

# Defaults of the combined mode (see docs/floor_release.md).
musper_combined_defaults <- function() {
  list(n_detection = 15, n_recognition = 25, catch_rate = 0,
       detection_guess = 0, prior_offset = 4, prior_sd = 8,
       fa_prior = c(0.5, 9.5), use_floor = TRUE, floor_heard = 0.5,
       floor_margin = 0, release_k = 12, release_n = 15, release_step_db = 2,
       samples = c("sampleA", "sampleB", "sampleC"))
}

# Default samples of the combined mode: A-C if present (sample D stays
# selectable), otherwise all available.
.combined_default_samples <- function(available) {
  pick <- intersect(musper_combined_defaults()$samples, available)
  if (length(pick)) pick else available
}

combined_new <- function(subject_id, condition, samples, n_detection = 15,
                         n_recognition = 25, catch_rate = 0,
                         calibration = NULL, playback = NULL,
                         stimulus_loader = NULL, gap_ms = 0,
                         interleave = TRUE, language = "en",
                         use_prior = TRUE, prior_offset = 4, prior_sd = 8,
                         max_detection_sd = 6, fa_prior = c(0.5, 9.5),
                         detection_guess = 0, use_floor = TRUE,
                         floor_heard = 0.5, floor_margin = 0, release_k = 12,
                         release_n = 15, release_step_db = 2,
                         extra_cols = NULL) {
  .check_heard(floor_heard, release_step_db)
  if (!is.numeric(n_detection) || n_detection < 1 ||
      !is.numeric(n_recognition) || n_recognition < 1) {
    stop("`n_detection` and `n_recognition` must be >= 1.", call. = FALSE)
  }
  if (!is.numeric(detection_guess) || length(detection_guess) != 1 ||
      is.na(detection_guess) || detection_guess < 0 || detection_guess >= 0.5) {
    stop("`detection_guess` must be a number in [0, 0.5).", call. = FALSE)
  }
  if (!is.null(release_k) &&
      (!is.numeric(release_k) || !is.numeric(release_n) ||
       release_n < 1 || release_k < 1 || release_k > release_n)) {
    stop("`release_k` and `release_n` must satisfy 1 <= k <= n.",
         call. = FALSE)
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
    max_detection_sd = max_detection_sd, fa_prior = fa_prior,
    detection_guess = detection_guess, use_floor = isTRUE(use_floor),
    floor_heard = floor_heard, floor_margin = floor_margin,
    release_step_db = release_step_db, extra_cols = extra_cols,
    release = if (is.null(release_k)) NULL else
      list(k = release_k, n = release_n))
  cmb$part <- "detection"
  cmb$results <- list(detection = NULL, recognition = NULL)
  cmb$priors <- NULL
  cmb$floors <- NULL
  cmb$session <- .combined_session(cmb, "detection")
  cmb
}

.combined_session <- function(cmb, task, priors = NULL, floors = NULL) {
  cfg <- cmb$cfg
  session_new(
    cfg$subject_id, cfg$condition, cfg$samples, task = task,
    engine = "questplus",
    n_trials = if (task == "detection") cfg$n_detection else cfg$n_recognition,
    catch_rate = cfg$catch_rate, calibration = cfg$calibration,
    playback = cfg$playback, stimulus_loader = cfg$stimulus_loader,
    gap_ms = cfg$gap_ms, interleave = cfg$interleave, language = cfg$language,
    priors = priors, fa_prior = cfg$fa_prior,
    detection_guess = if (task == "detection") cfg$detection_guess,
    floors = floors, release = if (!is.null(floors)) cfg$release,
    run_cols = c(list(run_id = cmb$run_id, mode = "detect_then_recognize"),
                 cfg$extra_cols))
}

# Call when the active session has no more trials: writes its files and, after
# the detection part, builds the recognition session with the priors and
# floors. Returns the new part ("recognition" or "done").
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
  floors <- lapply(cfg$samples, function(id) {
    if (!cfg$use_floor) {
      f <- musper_recognition_floor(NULL)
      f$reason <- "disabled"
      return(f)
    }
    musper_recognition_floor(det[det$sample == id, ], cfg$floor_margin,
                             cfg$max_detection_sd, heard = cfg$floor_heard,
                             release_step_db = cfg$release_step_db)
  })
  names(floors) <- cfg$samples
  cmb$priors <- priors
  cmb$floors <- floors
  cmb$session <- .combined_session(cmb, "recognition", priors, floors)
  cmb$part <- "recognition"
  "recognition"
}

# Write what exists of an aborted combined run (partial files).
combined_abort <- function(cmb, output_dir) {
  session_write(cmb$session, output_dir, partial = TRUE,
                tag = cmb$session$cfg$task)
}
