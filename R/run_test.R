#' Run an adaptive single-interval music-vs-noise discrimination test
#'
#' Drives the full test for one subject and one condition. On each trial a
#' **single** stimulus is presented - either the real music soft part or its
#' spectrally/temporally matched noise-vocoded counterpart (chosen at random) -
#' and the listener responds "music" or "noise". The adaptive variable is a
#' broadband gain in dB applied to the soft part; the reported threshold is in
#' dB. There are no catch trials (a forced music/noise choice has no valid
#' answer for a silent trial).
#'
#' Samples are treated as fixed effects and the number of samples is
#' configurable via `samples` so it can be reduced after piloting. Two CSV files
#' are written to `output_dir`: a full per-trial history across all samples and
#' a per-sample summary of final thresholds.
#'
#' When an `observer` is supplied (see [simulate_observer()]) the test runs
#' fully automatically with no audio playback, which is the path exercised by
#' the package tests. When `observer` is `NULL` the real-subject path is used:
#' stimulus playback and keypress collection are delegated to an internal
#' `present_trial()` that must be completed for the hardware in use.
#'
#' @param subject_id Subject identifier (used in output filenames).
#' @param condition Condition label (used in output filenames).
#' @param samples Optional character vector of sample IDs to test. Defaults to
#'   the sample folders found under `extdata_dir` (or the installed
#'   `inst/extdata/samples`). Reduce this to shorten piloting sessions.
#' @param engine Adaptive engine: `"questplus"` (default) or `"levitt"`.
#' @param observer Optional simulated observer closure from
#'   [simulate_observer()]. If `NULL`, the interactive real-subject path is used.
#' @param calibration Optional calibration object from [calibrate_from_file()].
#' @param output_dir Directory for the output CSV files. Defaults to ".".
#' @param n_trials Number of trials per sample. Defaults to 40.
#' @param labels Length-2 response labels. Defaults to `c("music", "noise")`.
#' @param extdata_dir Optional override for the samples directory (used for
#'   testing with synthetic stimuli).
#' @param stimulus_loader Optional function `function(id, type)` returning a
#'   stimulus for sample `id` and `type` in `c("music", "noise")`. Lets tests
#'   inject in-memory stimuli without any WAV files. When `NULL`, stimuli are
#'   loaded from the sample folders.
#'
#' @return A list with `summary` (one row per sample), `history` (one row per
#'   trial) and `files` (paths to the two written CSVs).
#'
#' @examples
#' res <- run_test(
#'   subject_id = "S01",
#'   condition  = "progA",
#'   samples    = c("sampleA", "sampleB"),
#'   engine     = "questplus",
#'   observer   = simulate_observer(true_threshold = -12, slope = 0.5),
#'   output_dir = tempdir(),
#'   n_trials   = 30,
#'   stimulus_loader = function(id, type) NULL  # no audio needed for sim path
#' )
#' res$summary
#'
#' @seealso [simulate_observer()], [calibrate_from_file()], [make_matched_noise()]
#' @export
run_test <- function(subject_id, condition, samples = NULL,
                     engine = c("questplus", "levitt"),
                     observer = NULL, calibration = NULL,
                     output_dir = ".", n_trials = 40,
                     labels = c("music", "noise"),
                     extdata_dir = NULL, stimulus_loader = NULL) {
  engine <- match.arg(engine)

  # --- Resolve sample list ---------------------------------------------------
  if (is.null(samples)) {
    if (is.null(extdata_dir)) {
      extdata_dir <- system.file("extdata", "samples",
                                 package = "MusPerDiscrimination")
    }
    if (nzchar(extdata_dir) && dir.exists(extdata_dir)) {
      samples <- list.dirs(extdata_dir, full.names = FALSE, recursive = FALSE)
    }
  }
  if (length(samples) == 0) {
    stop("No samples to test. Provide `samples` or a valid `extdata_dir`.",
         call. = FALSE)
  }

  # --- Default stimulus loader (reads WAVs from the sample folders) ----------
  if (is.null(stimulus_loader)) {
    stimulus_loader <- function(id, type) {
      if (is.null(extdata_dir)) return(NULL)
      suffix <- if (identical(type, "music")) "_soft.wav" else "_noise.wav"
      path <- file.path(extdata_dir, id, paste0(id, suffix))
      if (file.exists(path)) tuneR::readWave(path) else NULL
    }
  }

  # --- Internal: present one trial and collect a response --------------------
  # Returns a logical: was the "music"/"noise" judgement correct?
  present_trial <- function(id, true_type, level) {
    if (!is.null(observer)) {
      # Simulated path: response correctness is governed by the observer's
      # psychometric function at the presented level; stimulus content is
      # irrelevant to the simulation.
      return(isTRUE(observer(level)))
    }
    # Real-subject path: load + scale + play, then read a keypress.
    stim <- stimulus_loader(id, true_type)             # nolint
    gain <- db_to_gain(level, calibration)             # nolint
    # TODO(hardware): play `stim * gain` through the calibrated output and
    # collect the listener's "music"/"noise" keypress. The stub below keeps the
    # package installable and must be completed before real data collection.
    ans <- readline(sprintf("[%s] music(m)/noise(n)? ", id))
    chosen <- if (tolower(substr(ans, 1, 1)) == "m") labels[1] else labels[2]
    identical(chosen, true_type)
  }

  # --- Engine factory --------------------------------------------------------
  new_engine <- function() {
    if (engine == "questplus") questplus_new() else levitt_new()
  }

  # --- Run every sample ------------------------------------------------------
  history <- list()
  summary_rows <- list()
  for (id in samples) {
    eng <- new_engine()
    for (trial in seq_len(n_trials)) {
      level <- engine_next_level(eng)
      true_type <- if (stats::runif(1) < 0.5) labels[1] else labels[2]
      correct <- present_trial(id, true_type, level)
      eng <- engine_update(eng, level, correct)
      history[[length(history) + 1L]] <- data.frame(
        sample = id, trial = trial, stimulus = true_type,
        level_db = level, response_correct = correct,
        engine = engine, stringsAsFactors = FALSE
      )
    }
    est <- engine_threshold(eng)
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      sample = id, threshold_db = est$threshold,
      ci_lo = est$ci_lo, ci_hi = est$ci_hi,
      engine = engine, n_trials = n_trials, stringsAsFactors = FALSE
    )
  }
  history_df <- do.call(rbind, history)
  summary_df <- do.call(rbind, summary_rows)

  # --- Write output CSVs -----------------------------------------------------
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  base <- paste(subject_id, condition, stamp, sep = "_")
  hist_file <- file.path(output_dir, paste0(base, "_history.csv"))
  summ_file <- file.path(output_dir, paste0(base, "_summary.csv"))
  utils::write.csv(history_df, hist_file, row.names = FALSE)
  utils::write.csv(summary_df, summ_file, row.names = FALSE)

  list(summary = summary_df, history = history_df,
       files = c(history = hist_file, summary = summ_file))
}
