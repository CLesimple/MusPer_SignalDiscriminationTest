#' Run an adaptive single-interval test (recognition or detection)
#'
#' Drives the full test for one subject and one condition.
#'
#' **Recognition task** (`task = "recognition"`, default): on each trial the
#' loud part is followed by a **single** soft stimulus - the real music soft
#' part or its spectrally/temporally matched noise-vocoded counterpart (random)
#' - and the listener responds "music" or "noise". No catch trials.
#'
#' **Detection task** (`task = "detection"`): the loud part is followed by the
#' soft music part, or, on `catch_rate` of the trials, by silence. The listener
#' answers "yes" (heard the soft part) or "no". The yes-rate on catch trials
#' gives the false-alarm rate, which is used as the guess rate of the QUEST+
#' psychometric function so that the **detection threshold** is corrected for
#' guessing. (With the Levitt engine the threshold is uncorrected and the
#' false-alarm rate is reported alongside it.)
#'
#' The adaptive variable is a broadband gain in dB applied to the soft part
#' relative to its level in the sample file; the threshold is reported in dB
#' (and in dB SPL as `threshold_spl_db` when a calibration is supplied).
#'
#' Samples are treated as fixed effects and the number of samples is
#' configurable via `samples` so it can be reduced after piloting. Two CSV files
#' are written to `output_dir`: a full per-trial history across all samples and
#' a per-sample summary of final thresholds. Both record the task and the
#' calibration ID.
#'
#' When an `observer` is supplied ([simulate_observer()] or
#' [simulate_detection_observer()]) the test runs fully automatically with no
#' audio playback. Otherwise each trial is played through `playback` (see
#' [new_playback()]) and the response is collected with `responder`
#' (a console prompt by default; the Shiny app, [run_app()], uses a touch UI).
#'
#' @param subject_id Subject identifier (used in output filenames).
#' @param condition Condition label (used in output filenames).
#' @param samples Optional character vector of sample IDs to test. Defaults to
#'   the sample folders found under `extdata_dir` (or the installed
#'   `inst/extdata/samples`). Reduce this to shorten piloting sessions.
#' @param engine Adaptive engine: `"questplus"` (default) or `"levitt"`.
#' @param observer Optional simulated observer closure. If `NULL`, the
#'   real-subject path is used.
#' @param calibration Optional calibration object (see
#'   [create_calibration()] / [load_calibration()]).
#' @param output_dir Directory for the output CSV files. Defaults to ".".
#' @param n_trials Number of trials per sample (including catch trials); the
#'   maximum (cap) when `adaptive_stop = TRUE`.
#'   Defaults to 40.
#' @param labels Length-2 recognition response labels. Defaults to
#'   `c("music", "noise")`. Ignored for detection (`"yes"`/`"no"`).
#' @param extdata_dir Optional override for the samples directory (used for
#'   testing with synthetic stimuli).
#' @param stimulus_loader Optional function `function(id, type)` returning a
#'   mono [tuneR::Wave] (or `NULL`) for sample `id` and `type` in
#'   `c("music", "noise", "loud")`. Lets tests inject in-memory stimuli. When
#'   `NULL`, stimuli are loaded from the sample folders.
#' @param task `"recognition"` (default) or `"detection"`.
#' @param catch_rate Fraction of detection trials without a signal. Defaults
#'   to 0.2.
#' @param playback Playback object from [new_playback()] for real listeners.
#' @param responder `function(task, labels, trial)` returning one of `labels`;
#'   defaults to a console prompt.
#' @param gap_ms Silence in ms between the loud and soft part. Defaults to 0.
#' @param interleave If `TRUE` (default) and several `samples` are tested, the
#'   trials of the samples are interleaved (random order in rounds where each
#'   sample occurs once, never the same sample twice in a row), each sample
#'   keeping its own adaptive track and `n_trials`. `FALSE` runs the samples
#'   one after another.
#' @param language Display language of the touch app's test screen, `"en"`
#'   (default) or `"de"` (German). Only displayed text changes; response labels
#'   in the output stay `music`/`noise` and `yes`/`no`. The language is stored
#'   in the `language` column of the output files. See [musper_text()].
#' @param adaptive_stop If `TRUE`, each sample stops as soon as its precision
#'   criterion is met (after at least `min_trials` trials), with `n_trials` as
#'   the maximum. Default `FALSE`: every sample gets exactly `n_trials`.
#'   QUEST+: posterior SD of the threshold <= `stop_sd`. Levitt: at least
#'   `stop_reversals` reversals. Finished samples drop out of the interleaved
#'   rounds. In detection, catch trials count towards the trial total but do
#'   not move the track. The stopping reason (`criterion`, `cap` or `fixed`)
#'   and the trials used are written to the summary file.
#' @param stop_sd Target posterior SD in dB (QUEST+). Defaults to 2.
#' @param min_trials Minimum number of trials per sample (including catch
#'   trials) before the criterion is checked. Default `NULL`: task-dependent,
#'   30 for recognition and 40 for detection (capped at `n_trials`); see
#'   [musper_default_min_trials()].
#' @param stop_reversals Reversals needed by the Levitt staircase. Defaults to
#'   8 (the first 2 reversals, at the coarse step size, are discarded by the
#'   threshold estimate).
#' @param training If `TRUE`, a short [run_training()] (practice trials with
#'   feedback, no adaptive engine) is run first for the same samples, task,
#'   language and playback. Its trials are saved separately in a
#'   `_training.csv` file and never enter the history or summary. Default
#'   `FALSE`.
#' @param training_level_db Gain (dB) of the soft part relative to its file
#'   level during training. Default -5.
#'
#' @return A list with `summary` (one row per sample), `history` (one row per
#'   trial), `files` (paths to the two written CSVs) and `training` (the
#'   [run_training()] result, or `NULL` if `training = FALSE`).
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
#' @seealso [simulate_observer()], [simulate_detection_observer()],
#'   [create_calibration()], [make_matched_noise()], [run_app()]
#' @export
run_test <- function(subject_id, condition, samples = NULL,
                     engine = c("questplus", "levitt"),
                     observer = NULL, calibration = NULL,
                     output_dir = ".", n_trials = 40,
                     labels = c("music", "noise"),
                     extdata_dir = NULL, stimulus_loader = NULL,
                     task = c("recognition", "detection"),
                     catch_rate = 0.2, playback = NULL, responder = NULL,
                     gap_ms = 0, interleave = TRUE, language = "en",
                     adaptive_stop = FALSE,                      stop_sd = 2, min_trials = NULL,
                     stop_reversals = 8, training = FALSE,
                     training_level_db = -5) {
  engine <- match.arg(engine)
  task <- match.arg(task)

  # --- Resolve sample list ---------------------------------------------------
  if (is.null(extdata_dir)) {
    extdata_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (is.null(samples)) {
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
    stimulus_loader <- if (nzchar(extdata_dir) && dir.exists(extdata_dir)) {
      .default_stimulus_loader(extdata_dir)
    } else {
      function(id, type) NULL
    }
  }

  if (!is.null(observer)) {
    obs_task <- attr(observer, "task")
    if (!is.null(obs_task) && !identical(obs_task, task)) {
      stop("Observer was built for the '", obs_task, "' task but task = '",
           task, "'.", call. = FALSE)
    }
  } else if (is.null(responder)) {
    responder <- console_responder
  }

  s <- session_new(subject_id, condition, samples, task = task,
                   engine = engine, n_trials = n_trials,
                   catch_rate = catch_rate, calibration = calibration,
                   playback = if (is.null(observer)) playback else NULL,
                   stimulus_loader = stimulus_loader, labels = labels,
                   gap_ms = gap_ms, interleave = interleave,
                   language = language, adaptive_stop = adaptive_stop,
                   stop_sd = stop_sd, min_trials = min_trials,
                   stop_reversals = stop_reversals)
  task_labels <- s$cfg$labels

  train <- NULL
  if (isTRUE(training)) {
    train <- run_training(
      subject_id, condition, samples = samples, task = task,
      level_db = training_level_db, observer = observer,
      calibration = calibration, output_dir = output_dir,
      stimulus_loader = stimulus_loader, playback = playback,
      responder = responder, gap_ms = gap_ms, language = language)
  }

  while (!is.null(trial <- session_next(s))) {
    if (!is.null(observer)) {
      response <- .observer_response(observer, task, trial, task_labels)
    } else {
      session_play(s)
      response <- responder(task, task_labels, trial)
    }
    session_answer(s, response)
  }

  res <- session_results(s)
  files <- session_write(s, output_dir)
  list(summary = res$summary, history = res$history, files = files,
       training = train)
}

# Translate a simulated observer's output into a response label.
.observer_response <- function(observer, task, trial, labels) {
  if (task == "recognition") {
    correct <- isTRUE(observer(trial$level_db))
    if (correct) trial$stimulus else setdiff(labels, trial$stimulus)[1]
  } else {
    yes <- isTRUE(observer(trial$level_db, present = !trial$catch))
    if (yes) "yes" else "no"
  }
}

#' Console response prompt (fallback for `run_test()` without a UI)
#' @param task,labels,trial See [run_test()].
#' @return One of `labels`.
#' @keywords internal
console_responder <- function(task, labels, trial) {
  prompt <- if (task == "detection") {
    sprintf("[%s #%d] heard the soft part? yes(y)/no(n): ", trial$sample,
            trial$trial)
  } else {
    sprintf("[%s #%d] music(m)/noise(n): ", trial$sample, trial$trial)
  }
  repeat {
    ans <- tolower(substr(readline(prompt), 1, 1))
    if (ans == "") next
    hit <- which(substr(labels, 1, 1) == ans)
    if (length(hit) == 1) return(labels[hit])
  }
}
