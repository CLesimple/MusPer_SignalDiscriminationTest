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

.plan_trial_types <- function(task, n_trials, catch_rate, labels) {
  if (identical(task, "recognition")) {
    types <- c(rep(labels[1], ceiling(n_trials / 2)),
               rep(labels[2], floor(n_trials / 2)))
    return(sample(types))
  }
  n_catch <- round(n_trials * catch_rate)
  types <- sample(c(rep("music", n_trials - n_catch), rep("none", n_catch)))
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
#' @keywords internal
session_new <- function(subject_id, condition, samples,
                        task = c("recognition", "detection"),
                        engine = c("questplus", "levitt"),
                        n_trials = 40, catch_rate = 0.2,
                        calibration = NULL, playback = NULL,
                        stimulus_loader = NULL,
                        labels = c("music", "noise"), gap_ms = 0,
                        interleave = TRUE, language = "en") {
  task <- match.arg(task)
  engine <- match.arg(engine)
  language <- .check_language(language)
  if (length(samples) == 0) {
    stop("No samples to test.", call. = FALSE)
  }
  if (!is.numeric(n_trials) || n_trials < 1) {
    stop("`n_trials` must be >= 1.", call. = FALSE)
  }
  if (!is.numeric(catch_rate) || catch_rate < 0 || catch_rate > 0.5) {
    stop("`catch_rate` must be between 0 and 0.5.", call. = FALSE)
  }
  if (is.null(stimulus_loader)) {
    stimulus_loader <- function(id, type) NULL
  }
  if (identical(task, "detection") && catch_rate == 0) {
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
                interleave = isTRUE(interleave) && length(samples) > 1)
  s$samples <- samples
  s$calibration <- calibration
  s$playback <- playback
  s$loader <- stimulus_loader
  s$tracks <- stats::setNames(
    lapply(samples, function(id) .track_new(s, id)), samples)
  s$schedule <- .plan_schedule(samples, n_trials, s$cfg$interleave)
  s$pos <- 1L
  s$history <- list()
  s$current <- NULL
  s$finished <- FALSE
  s$started <- Sys.time()
  s
}

# Order in which samples are presented. Interleaved: rounds in which every
# sample occurs once in random order, never the same sample twice in a row.
.plan_schedule <- function(samples, n_trials, interleave) {
  if (!interleave || length(samples) < 2) {
    return(rep(samples, each = n_trials))
  }
  out <- character(0)
  prev <- NULL
  for (r in seq_len(n_trials)) {
    repeat {
      p <- sample(samples)
      if (is.null(prev) || p[1] != prev) break
    }
    out <- c(out, p)
    prev <- p[length(p)]
  }
  out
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
  tr$engine <- if (cfg$engine == "questplus") {
    questplus_new(levels = seq(lo, hi, by = 1),
                  thresholds = seq(lo, 20, by = 1),
                  guess = if (cfg$task == "detection") 0.05 else 0.5)
  } else {
    levitt_new(max_level = hi)
  }
  tr$plan <- .plan_trial_types(cfg$task, cfg$n_trials, cfg$catch_rate,
                               cfg$labels)
  tr$trial_idx <- 1L
  tr$rows <- list()
  tr$summary <- NULL
  tr
}

#' @rdname session
#' @param s A session from `session_new()`.
#' @keywords internal
session_next <- function(s) {
  if (!is.null(s$current)) return(s$current)
  if (s$finished) return(NULL)
  id <- s$schedule[s$pos]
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
  tr$rows[[length(tr$rows) + 1L]] <- row
  s$history[[length(s$history) + 1L]] <- row
  s$current <- NULL

  if (tr$trial_idx >= cfg$n_trials) {
    .track_finish(s, tr)
  } else {
    tr$trial_idx <- tr$trial_idx + 1L
  }
  s$pos <- s$pos + 1L
  if (s$pos > length(s$schedule)) s$finished <- TRUE
  invisible(correct)
}

.track_finish <- function(s, tr) {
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
      guess_used <- min(max((n_fa + 0.5) / (n_catch + 1), 0.01), 0.5)
      if (inherits(eng, "musper_questplus")) {
        eng <- questplus_refit(eng, guess_used)
      }
    }
  }
  est <- engine_threshold(eng)
  tr$summary <- data.frame(
    subject_id = cfg$subject_id, condition = cfg$condition, task = cfg$task,
    language = cfg$language,
    sample = tr$id, threshold_db = est$threshold,
    ci_lo = est$ci_lo, ci_hi = est$ci_hi, engine = cfg$engine,
    n_trials = cfg$n_trials, n_catch = n_catch, hit_rate = hit_rate,
    fa_rate = fa_rate, guess_used = guess_used,
    threshold_spl_db = est$threshold + tr$native_spl,
    calibration_id = cfg$calibration_id, stringsAsFactors = FALSE
  )
  invisible(tr)
}

#' @rdname session
#' @keywords internal
session_progress <- function(s) {
  idx <- min(s$pos, length(s$schedule))
  id <- s$schedule[idx]
  list(sample = id, sample_idx = match(id, s$samples),
       n_samples = length(s$samples),
       trial = s$tracks[[id]]$trial_idx, n_trials = s$cfg$n_trials,
       overall = min(s$pos, length(s$schedule)),
       total = length(s$schedule), interleave = s$cfg$interleave,
       finished = s$finished)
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
#' @keywords internal
session_write <- function(s, output_dir, partial = FALSE) {
  res <- session_results(s)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  stamp <- format(s$started, "%Y%m%d_%H%M%S")
  base <- paste(s$cfg$subject_id, s$cfg$condition, stamp, sep = "_")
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
