#' Step-wise test session (shared by `run_test()` and the Shiny app)
#'
#' A session is a small mutable state machine that owns the adaptive engines,
#' the trial schedule and the trial history for one participant / condition /
#' task. It is driven one trial at a time:
#' \enumerate{
#'   \item `session_next()` proposes the next trial (sample, stimulus, level);
#'   \item `session_play()` presents it through the playback backend (skipped
#'     for simulated observers);
#'   \item `session_answer()` records the listener's response and updates the
#'     adaptive engine.
#' }
#'
#' Two tasks are supported:
#' \describe{
#'   \item{recognition}{Single-interval music-vs-noise discrimination. The
#'     loud part is followed by the soft part, which is either the music or its
#'     matched noise. Responses are `"music"` / `"noise"`; there are no catch
#'     trials.}
#'   \item{detection}{Single-interval yes/no detection. The loud part is
#'     followed by the soft music part, or - on catch trials - by silence.
#'     Responses are `"yes"` / `"no"`. Catch trials (`catch_rate` of all
#'     trials, never the first) estimate the false-alarm rate, which is used to
#'     correct the QUEST+ threshold (guess rate) after the run.}
#' }
#'
#' The adaptive level is the broadband gain in dB applied to the soft part
#' **relative to its level in the sample file**; the loud part is always
#' presented at its file level.
#'
#' @keywords internal
#' @name session
NULL

.musper_task_labels <- function(task, labels = c("music", "noise")) {
  if (identical(task, "detection")) c("yes", "no") else labels
}

.rms <- function(x) sqrt(mean(x^2))

# Convert a tuneR Wave (mono) to list(x = numeric in [-1, 1], sr = rate).
wave_to_numeric <- function(w) {
  if (is.null(w)) return(NULL)
  if (!inherits(w, "Wave")) {
    stop("Stimuli must be tuneR Wave objects (or NULL).", call. = FALSE)
  }
  if (isTRUE(w@stereo)) {
    stop("Stimuli must be mono WAV files.", call. = FALSE)
  }
  x <- as.numeric(w@left)
  if (isTRUE(w@pcm) && w@bit > 0) x <- x / (2^(w@bit - 1))
  list(x = x, sr = w@samp.rate)
}

.default_stimulus_loader <- function(samples_dir) {
  function(id, type) {
    suffix <- switch(type,
                     music = "_soft.wav", noise = "_noise.wav",
                     loud = "_loud.wav",
                     stop("Unknown stimulus type: ", type, call. = FALSE))
    path <- file.path(samples_dir, id, paste0(id, suffix))
    if (file.exists(path)) tuneR::readWave(path) else NULL
  }
}

#' Build the trial signal: loud part, optional gap, then the gain-scaled soft
#' part (all numeric vectors in [-1, 1]).
#' @keywords internal
build_trial_signal <- function(loud, soft, level_db, gap_ms = 0, sr) {
  gap <- numeric(round(gap_ms / 1000 * sr))
  c(loud, gap, soft * db_to_gain(level_db))
}

#' Default minimum number of trials before adaptive stopping
#'
#' With `adaptive_stop = TRUE` a sample may stop only after this many trials.
#' Recognition: 30. Detection: 40, i.e. with the default `n_trials = 40` the
#' detection run is effectively fixed-length, because stopping at 20 trials
#' leaves too few catch trials for a reliable false-alarm correction (see
#' `docs/QUESTplus_validation.md`).
#'
#' @param task `"recognition"` or `"detection"`.
#' @return A single number of trials.
#' @export
musper_default_min_trials <- function(task = c("recognition", "detection")) {
  task <- match.arg(task)
  if (identical(task, "detection")) 40 else 30
}

.plan_trial_types <- function(task, n_trials, catch_rate, labels,
                              blocked = FALSE) {
  if (identical(task, "recognition")) {
    types <- c(rep(labels[1], ceiling(n_trials / 2)),
               rep(labels[2], floor(n_trials / 2)))
    return(sample(types))
  }
  if (blocked) {
    # Catch trials spread evenly (blocks of 10), so an early stop still
    # leaves a usable false-alarm estimate.
    types <- character(0)
    for (start in seq(1, n_trials, by = 10)) {
      n_blk <- min(10, n_trials - start + 1)
      n_c <- round(n_blk * catch_rate)
      types <- c(types, sample(c(rep("music", n_blk - n_c), rep("none", n_c))))
    }
  } else {
    n_catch <- round(n_trials * catch_rate)
    types <- sample(c(rep("music", n_trials - n_catch), rep("none", n_catch)))
  }
  if (types[1] == "none") {
    swap <- which(types == "music")[1]
    types[c(1, swap)] <- types[c(swap, 1)]
  }
  types
}

#' @rdname session
#' @param subject_id,condition Identifiers written to the output files.
#' @param task `"recognition"` or `"detection"`.
#' @param engine `"questplus"` or `"levitt"`.
#' @param samples Character vector of sample IDs.
#' @param n_trials Trials per sample (including catch trials for detection).
#' @param catch_rate Fraction of detection trials that are catch trials.
#' @param calibration Optional [musper_calibration][calibrate_from_file()].
#' @param playback Optional playback object from [new_playback()].
#' @param stimulus_loader `function(id, type)` returning a [tuneR::Wave] or
#'   `NULL`; `type` is one of `"music"`, `"noise"`, `"loud"`.
#' @param labels Recognition response labels.
#' @param gap_ms Silence between loud and soft part (default 0: immediate jump).
#' @param interleave If `TRUE` (default) the trials of all samples are mixed:
#'   each sample keeps its own adaptive track and `n_trials`, but the samples
#'   are presented in random order, in rounds in which every sample occurs
#'   once, and the same sample is never presented twice in a row. If `FALSE`
#'   the samples are run one after another.
#' @param language Display language of the test screen, `"en"` or `"de"`; only
#'   recorded here (in the `language` output column), see [musper_text()].
#' @param adaptive_stop If `TRUE`, each sample's track stops as soon as its
#'   precision criterion is met (after at least `min_trials` trials);
#'   `n_trials` then acts as the maximum. Default `FALSE`: always `n_trials`.
#'   QUEST+ criterion: posterior SD of the threshold <= `stop_sd`. Levitt
#'   criterion: at least `stop_reversals` reversals. Finished samples drop out
#'   of the interleaved rounds; the session ends when all samples are done.
#'   In detection, catch trials count towards the trial total.
#' @param stop_sd Target posterior SD in dB (QUEST+). Default 2.
#' @param min_trials Minimum trials per sample (including catch trials)
#'   before the stopping criterion is checked. Default `NULL`: task-dependent,
#'   30 for recognition and 40 for detection (so the false-alarm correction
#'   always has about 8 catch trials), each capped at `n_trials`. See
#'   [musper_default_min_trials()].
#' @param stop_reversals Reversals required for the Levitt staircase. Default
#'   8 (the first 2 are discarded by the threshold estimate).
#' @param priors Optional named list (by sample ID) of recognition priors from
#'   [musper_recognition_prior()]; QUEST+ recognition only. Default `NULL`:
#'   flat prior as in the single-task mode.
#' @param run_cols Optional named list of extra columns (e.g. `run_id`)
#'   appended to every history and summary row. Default `NULL`.
#' @param fa_prior Length-2 numeric `c(a, b)` of the pseudo-counts used to
#'   smooth the detection false-alarm rate into the guess rate:
#'   `(n_fa + a) / (n_catch + a + b)`. Default `c(0.5, 0.5)` (the classic
#'   `(n_fa + 0.5) / (n_catch + 1)`).
#' @param detection_guess Fixed guess (false-alarm) rate of the detection
#'   task. Default `NULL`: 0.05 inside the engine and, without catch trials,
#'   `guess_used = NA` in the summary (single-task behaviour). If a number,
#'   it is used by the engine and reported as `guess_used` when there are no
#'   catch trials (combined mode).
#' @param floors Optional named list (by sample ID) of recognition floors
#'   from [musper_recognition_floor()]; QUEST+ recognition only. Presented
#'   levels are restricted to `>= floor`. Adds the `floor_*` columns.
#' @param release `list(k, n)` or `NULL`. With floors: if at least `k` of the
#'   first `n` recognition items of a sample are correct, its floor is lowered
#'   to the floor's `lowered_db` (floor minus the release step) for the
#'   remaining items (evaluated once).
#' @keywords internal
session_new <- function(subject_id, condition, samples,
                        task = c("recognition", "detection"),
                        engine = c("questplus", "levitt"),
                        n_trials = 40, catch_rate = 0.2,
                        calibration = NULL, playback = NULL,
                        stimulus_loader = NULL,
                        labels = c("music", "noise"), gap_ms = 0,
                        interleave = TRUE, language = "en",
                        adaptive_stop = FALSE, stop_sd = 2,
                        min_trials = NULL, stop_reversals = 8,
                        priors = NULL, run_cols = NULL,
                        fa_prior = c(0.5, 0.5), detection_guess = NULL,
                        floors = NULL, release = NULL) {
  task <- match.arg(task)
  engine <- match.arg(engine)
  language <- .check_language(language)
  if (!is.null(floors) && !(task == "recognition" && engine == "questplus")) {
    stop("Floors are only supported for the QUEST+ recognition task.",
         call. = FALSE)
  }
  if (!is.null(detection_guess) &&
      (!is.numeric(detection_guess) || length(detection_guess) != 1 ||
       is.na(detection_guess) || detection_guess <= 0 ||
       detection_guess >= 0.5)) {
    stop("`detection_guess` must be a number in (0, 0.5).", call. = FALSE)
  }
  if (!is.numeric(fa_prior) || length(fa_prior) != 2 || any(is.na(fa_prior)) ||
      any(fa_prior <= 0)) {
    stop("`fa_prior` must be two positive numbers c(a, b).", call. = FALSE)
  }
  if (!is.null(priors) && !(task == "recognition" && engine == "questplus")) {
    stop("Priors are only supported for the QUEST+ recognition task.",
         call. = FALSE)
  }
  if (is.null(min_trials)) {
    min_trials <- min(musper_default_min_trials(task), n_trials)
  }
  if (length(samples) == 0) {
    stop("No samples to test.", call. = FALSE)
  }
  if (!is.numeric(n_trials) || n_trials < 1) {
    stop("`n_trials` must be >= 1.", call. = FALSE)
  }
  adaptive_stop <- isTRUE(adaptive_stop)
  if (adaptive_stop) {
    if (!is.numeric(stop_sd) || length(stop_sd) != 1 || is.na(stop_sd) ||
        stop_sd <= 0) {
      stop("`stop_sd` must be a positive number of dB.", call. = FALSE)
    }
    if (!is.numeric(min_trials) || length(min_trials) != 1 ||
        is.na(min_trials) || min_trials < 1) {
      stop("`min_trials` must be >= 1.", call. = FALSE)
    }
    if (min_trials > n_trials) {
      stop("`min_trials` (", min_trials, ") cannot exceed `n_trials` (",
           n_trials, "), the maximum number of trials.", call. = FALSE)
    }
    if (!is.numeric(stop_reversals) || length(stop_reversals) != 1 ||
        is.na(stop_reversals) || stop_reversals < 1) {
      stop("`stop_reversals` must be >= 1.", call. = FALSE)
    }
  }
  if (!is.numeric(catch_rate) || catch_rate < 0 || catch_rate > 0.5) {
    stop("`catch_rate` must be between 0 and 0.5.", call. = FALSE)
  }
  if (is.null(stimulus_loader)) {
    stimulus_loader <- function(id, type) NULL
  }
  if (identical(task, "detection") && catch_rate == 0 &&
      is.null(detection_guess)) {
    warning("catch_rate = 0: detection threshold is NOT corrected for ",
            "false alarms.", call. = FALSE)
  }

  samples <- unique(samples)

  s <- new.env(parent = emptyenv())
  s$cfg <- list(subject_id = subject_id, condition = condition, task = task,
                engine = engine, n_trials = n_trials, catch_rate = catch_rate,
                labels = .musper_task_labels(task, labels), gap_ms = gap_ms,
                calibration_id = .calibration_id(calibration),
                language = language,
                interleave = isTRUE(interleave) && length(samples) > 1,
                adaptive_stop = adaptive_stop, stop_sd = stop_sd,
                min_trials = min_trials, stop_reversals = stop_reversals,
                fa_prior = fa_prior, run_cols = run_cols,
                detection_guess = detection_guess, release = release)
  s$priors <- priors
  s$floors <- floors
  s$samples <- samples
  s$calibration <- calibration
  s$playback <- playback
  s$loader <- stimulus_loader
  s$tracks <- stats::setNames(
    lapply(samples, function(id) .track_new(s, id)), samples)
  s$queue <- character(0)
  s$last <- NULL
  s$pos <- 1L
  s$history <- list()
  s$current <- NULL
  s$finished <- FALSE
  s$started <- Sys.time()
  s
}

# Next round of an interleaved session: every still-active sample once, in
# random order, never starting with the sample that was presented last.
.next_round <- function(active, last = NULL) {
  if (length(active) < 2) return(active)
  repeat {
    p <- sample(active)
    if (is.null(last) || p[1] != last) return(p)
  }
}

# Sample for the next trial; `NULL` when every track is finished. Finished
# samples drop out of the rounds.
.pick_sample <- function(s) {
  done <- vapply(s$tracks, function(tr) tr$done, logical(1))
  active <- s$samples[!done]
  if (length(active) == 0) return(NULL)
  if (!s$cfg$interleave) {
    id <- active[1]
  } else {
    s$queue <- s$queue[s$queue %in% active]
    if (length(s$queue) == 0) s$queue <- .next_round(active, s$last)
    id <- s$queue[1]
    s$queue <- s$queue[-1]
  }
  s$last <- id
  id
}

# Why (if at all) a track stops after its last answer: "criterion" (precision
# reached), "cap" (maximum trials with adaptive stopping), "fixed" (the fixed
# n_trials of the default mode) or `NULL` (keep going).
.track_stop_reason <- function(cfg, tr) {
  n <- length(tr$rows)
  if (cfg$adaptive_stop && n >= cfg$min_trials) {
    met <- if (inherits(tr$engine, "musper_questplus")) {
      questplus_sd(tr$engine) <= cfg$stop_sd
    } else {
      tr$engine$reversal_count >= cfg$stop_reversals
    }
    if (isTRUE(met)) return("criterion")
  }
  if (n >= cfg$n_trials) {
    return(if (cfg$adaptive_stop) "cap" else "fixed")
  }
  NULL
}

.calibration_id <- function(calibration) {
  if (is.null(calibration) || is.null(calibration$id)) {
    NA_character_
  } else {
    calibration$id
  }
}

# One adaptive track per sample: stimuli, engine, trial plan and its own rows.
.track_new <- function(s, id) {
  cfg <- s$cfg
  tr <- new.env(parent = emptyenv())
  tr$id <- id
  stim <- list(
    loud = wave_to_numeric(s$loader(id, "loud")),
    music = wave_to_numeric(s$loader(id, "music")),
    noise = if (cfg$task == "recognition") {
      wave_to_numeric(s$loader(id, "noise"))
    } else {
      NULL
    }
  )
  rates <- unique(vapply(Filter(Negate(is.null), stim), function(z) z$sr,
                         numeric(1)))
  if (length(rates) > 1) {
    stop("Sample '", id, "': stimuli have different sample rates.",
         call. = FALSE)
  }
  tr$stim <- stim
  tr$sr <- if (length(rates) == 1) rates else NA_real_

  # Headroom: never allow a level that would clip the soft part.
  peaks <- vapply(Filter(Negate(is.null), stim[c("music", "noise")]),
                  function(z) max(abs(z$x)), numeric(1))
  max_level <- if (length(peaks) > 0 && all(peaks > 0)) {
    floor(min(-20 * log10(peaks)))
  } else {
    Inf
  }
  tr$max_level <- max_level
  tr$native_spl <- if (!is.null(s$calibration) && !is.null(stim$music)) {
    s$calibration$offset_db + 20 * log10(.rms(stim$music$x))
  } else {
    NA_real_
  }

  lo <- if (cfg$task == "detection") -80 else -60
  hi <- max(lo + 10, min(20, max_level))
  tr$prior <- s$priors[[id]]
  tr$lo <- lo
  tr$hi <- hi
  tr$floor <- s$floors[[id]]
  tr$floor_now <- if (isTRUE(tr$floor$applied)) {
    min(max(tr$floor$db, lo), hi)
  } else {
    NA_real_
  }
  tr$released <- FALSE
  tr$release_trial <- NA_integer_
  tr$release_correct <- NA_integer_
  tr$engine <- if (cfg$engine == "questplus") {
    .track_engine(s, tr, tr$floor_now)
  } else {
    levitt_new(max_level = hi)
  }
  tr$plan <- .plan_trial_types(cfg$task, cfg$n_trials, cfg$catch_rate,
                               cfg$labels, blocked = cfg$adaptive_stop)
  tr$trial_idx <- 1L
  tr$rows <- list()
  tr$summary <- NULL
  tr$done <- FALSE
  tr
}

# QUEST+ engine of a track. `floor_db` (NA: none) restricts the presented
# levels; the threshold grid stays the full range, so estimates can lie below
# the floor.
.track_engine <- function(s, tr, floor_db = NA_real_) {
  cfg <- s$cfg
  from <- if (is.na(floor_db)) tr$lo else max(tr$lo, floor_db)
  lo_thr <- if (cfg$task == "detection") -80 else -60
  questplus_new(levels = seq(from, tr$hi, by = 1),
                thresholds = seq(lo_thr, 20, by = 1),
                guess = if (cfg$task == "detection") {
                  if (is.null(cfg$detection_guess)) 0.05 else cfg$detection_guess
                } else {
                  0.5
                },
                threshold_prior = if (isTRUE(tr$prior$used)) {
                  list(centre = tr$prior$centre, sd = tr$prior$sd)
                })
}

# Release rule, evaluated once per sample after its first `release$n`
# recognition items: >= `release$k` correct lowers the floor to the floor's
# `lowered_db` for the remaining items; the posterior is rebuilt from the
# history on the wider level grid.
.check_release <- function(s, tr) {
  rel <- s$cfg$release
  if (is.null(rel) || !is.finite(tr$floor_now) || length(tr$rows) != rel$n) {
    return(invisible(FALSE))
  }
  n_ok <- sum(vapply(tr$rows, function(r) isTRUE(r$response_correct),
                     logical(1)))
  tr$release_correct <- as.integer(n_ok)
  if (n_ok < rel$k) return(invisible(FALSE))
  lowered <- max(tr$lo, min(tr$floor$lowered_db, tr$floor_now))
  tr$floor_now <- lowered
  tr$released <- TRUE
  tr$release_trial <- as.integer(rel$n)
  old <- tr$engine
  eng <- .track_engine(s, tr, lowered)
  for (i in seq_along(old$history_levels)) {
    eng <- questplus_update(eng, old$history_levels[i], old$history_correct[i])
  }
  tr$engine <- eng
  invisible(TRUE)
}

#' @rdname session
#' @param s A session from `session_new()`.
#' @keywords internal
session_next <- function(s) {
  if (!is.null(s$current)) return(s$current)
  if (s$finished) return(NULL)
  id <- .pick_sample(s)
  if (is.null(id)) {
    s$finished <- TRUE
    return(NULL)
  }
  tr <- s$tracks[[id]]
  type <- tr$plan[tr$trial_idx]
  catch <- identical(type, "none")
  s$current <- list(
    sample = id, trial = tr$trial_idx, trial_overall = s$pos, stimulus = type,
    level_db = if (catch) NA_real_ else engine_next_level(tr$engine),
    catch = catch
  )
  s$current
}

#' @rdname session
#' @keywords internal
session_play <- function(s) {
  cur <- s$current
  if (is.null(cur)) stop("No pending trial.", call. = FALSE)
  if (is.null(s$playback)) return(invisible(FALSE))
  stim <- s$tracks[[cur$sample]]$stim
  loud <- stim$loud
  soft <- if (cur$catch) NULL else stim[[cur$stimulus]]
  ref <- stim$music
  if (is.null(loud) || is.null(ref) || (!cur$catch && is.null(soft))) {
    stop("Stimulus WAV files missing for sample '", cur$sample, "'.",
         call. = FALSE)
  }
  x <- if (cur$catch) {
    c(loud$x, numeric(round(s$cfg$gap_ms / 1000 * loud$sr)),
      numeric(length(ref$x)))
  } else {
    build_trial_signal(loud$x, soft$x, cur$level_db, s$cfg$gap_ms, loud$sr)
  }
  s$playback$play(x, loud$sr)
  invisible(TRUE)
}

#' @rdname session
#' @param response One of the session's response labels.
#' @keywords internal
session_answer <- function(s, response) {
  cur <- s$current
  if (is.null(cur)) stop("No pending trial.", call. = FALSE)
  cfg <- s$cfg
  tr <- s$tracks[[cur$sample]]
  if (!response %in% cfg$labels) {
    stop("`response` must be one of: ", paste(cfg$labels, collapse = ", "),
         call. = FALSE)
  }

  if (cfg$task == "recognition") {
    correct <- identical(response, cur$stimulus)
    tr$engine <- engine_update(tr$engine, cur$level_db, correct)
  } else if (cur$catch) {
    correct <- identical(response, "no")
  } else {
    correct <- identical(response, "yes")
    tr$engine <- engine_update(tr$engine, cur$level_db, correct)
  }

  row <- data.frame(
    subject_id = cfg$subject_id, condition = cfg$condition, task = cfg$task,
    language = cfg$language,
    sample = cur$sample, trial = cur$trial, trial_overall = cur$trial_overall,
    stimulus = cur$stimulus,
    level_db = cur$level_db, response = response,
    response_correct = correct, catch = cur$catch, engine = cfg$engine,
    calibration_id = cfg$calibration_id, stringsAsFactors = FALSE
  )
  if (length(cfg$run_cols)) row <- cbind(row, as.data.frame(cfg$run_cols))
  if (!is.null(s$floors)) row$floor_db <- tr$floor_now
  tr$rows[[length(tr$rows) + 1L]] <- row
  s$history[[length(s$history) + 1L]] <- row
  s$current <- NULL

  tr$trial_idx <- tr$trial_idx + 1L
  if (cfg$task == "recognition" && !is.null(s$floors)) .check_release(s, tr)
  reason <- .track_stop_reason(cfg, tr)
  if (!is.null(reason)) .track_finish(s, tr, reason)
  s$pos <- s$pos + 1L
  if (all(vapply(s$tracks, function(x) x$done, logical(1)))) {
    s$finished <- TRUE
  }
  invisible(correct)
}

.track_finish <- function(s, tr, reason) {
  cfg <- s$cfg
  rows <- do.call(rbind, tr$rows)
  eng <- tr$engine
  hit_rate <- fa_rate <- NA_real_
  guess_used <- if (cfg$task == "recognition") 0.5 else NA_real_
  n_catch <- sum(rows$catch)

  if (cfg$task == "detection") {
    sig <- rows[!rows$catch, ]
    cat_rows <- rows[rows$catch, ]
    hit_rate <- mean(sig$response == "yes")
    if (n_catch > 0) {
      n_fa <- sum(cat_rows$response == "yes")
      fa_rate <- n_fa / n_catch
      # Log-linear correction keeps the guess rate strictly inside (0, 0.5).
      guess_used <- min(max((n_fa + cfg$fa_prior[1]) /
                              (n_catch + sum(cfg$fa_prior)), 0.01), 0.5)
      if (inherits(eng, "musper_questplus")) {
        eng <- questplus_refit(eng, guess_used)
      }
    } else if (!is.null(cfg$detection_guess)) {
      # No catch trials: the fixed guess the engine already used.
      guess_used <- cfg$detection_guess
    }
  }
  tr$final_engine <- eng
  est <- engine_threshold(eng)
  tr$summary <- data.frame(
    subject_id = cfg$subject_id, condition = cfg$condition, task = cfg$task,
    language = cfg$language,
    sample = tr$id, threshold_db = est$threshold,
    ci_lo = est$ci_lo, ci_hi = est$ci_hi, threshold_sd = engine_sd(eng),
    engine = cfg$engine,
    n_trials = nrow(rows), n_trials_max = cfg$n_trials,
    stop_reason = reason, n_catch = n_catch, hit_rate = hit_rate,
    fa_rate = fa_rate, guess_used = guess_used,
    threshold_spl_db = est$threshold + tr$native_spl,
    calibration_id = cfg$calibration_id, stringsAsFactors = FALSE
  )
  if (length(cfg$run_cols)) {
    tr$summary <- cbind(tr$summary, as.data.frame(cfg$run_cols))
    if (!is.null(tr$prior)) {
      tr$summary <- cbind(tr$summary, .prior_columns(tr$prior))
    }
  }
  if (cfg$task == "detection" && !is.null(cfg$detection_guess) &&
      inherits(eng, "musper_questplus")) {
    tr$summary$l80_db <- .heard_l80(eng)
    tr$summary$heard_inv_slope <- .heard_inv_slope(eng)
  }
  if (!is.null(s$floors)) {
    tr$summary <- cbind(tr$summary, .floor_columns(tr, est$threshold))
  }
  tr$done <- TRUE
  invisible(tr)
}

#' @rdname session
#' @keywords internal
session_progress <- function(s) {
  id <- if (!is.null(s$current)) s$current$sample else
    if (!is.null(s$last)) s$last else s$samples[1]
  n_samples <- length(s$samples)
  list(sample = id, sample_idx = match(id, s$samples),
       n_samples = n_samples,
       trial = s$tracks[[id]]$trial_idx, n_trials = s$cfg$n_trials,
       overall = min(s$pos, n_samples * s$cfg$n_trials),
       total = n_samples * s$cfg$n_trials, interleave = s$cfg$interleave,
       adaptive = s$cfg$adaptive_stop, finished = s$finished)
}

#' @rdname session
#' @keywords internal
session_results <- function(s) {
  sums <- Filter(Negate(is.null), lapply(s$tracks, function(tr) tr$summary))
  list(
    history = if (length(s$history)) do.call(rbind, s$history) else NULL,
    summary = if (length(sums)) {
      out <- do.call(rbind, unname(sums))
      rownames(out) <- NULL
      out
    } else {
      NULL
    }
  )
}

#' @rdname session
#' @param output_dir Output directory for the CSV files.
#' @param partial If `TRUE`, `_partial` is appended to the file names (used for
#'   aborted sessions).
#' @param tag Optional text (e.g. the task) inserted before the file suffix.
#' @keywords internal
session_write <- function(s, output_dir, partial = FALSE, tag = NULL) {
  res <- session_results(s)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  stamp <- format(s$started, "%Y%m%d_%H%M%S")
  base <- paste(s$cfg$subject_id, s$cfg$condition, stamp, sep = "_")
  if (!is.null(tag)) base <- paste(base, tag, sep = "_")
  if (partial) base <- paste0(base, "_partial")
  files <- c(history = file.path(output_dir, paste0(base, "_history.csv")),
             summary = file.path(output_dir, paste0(base, "_summary.csv")))
  if (!is.null(res$history)) {
    utils::write.csv(res$history, files[["history"]], row.names = FALSE)
  }
  if (!is.null(res$summary)) {
    utils::write.csv(res$summary, files[["summary"]], row.names = FALSE)
  }
  files
}
