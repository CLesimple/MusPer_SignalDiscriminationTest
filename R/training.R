#' Training (practice) trials
#'
#' A short practice run that lets participants get used to the signal and the
#' task before the adaptive test. It **does not use an adaptive engine**: the
#' soft part is presented at a fixed, clearly audible level, and the listener
#' gets feedback (correct / not correct, and what the stimulus was) after every
#' trial.
#'
#' Trial plan:
#' \describe{
#'   \item{recognition}{One trial per selected sample (4 for the four default
#'     samples), in random order. Music and matched noise are balanced (a
#'     sample is presented either as music or as noise), so both occur. With a
#'     single sample two trials are used (music and noise).}
#'   \item{detection}{Two trials in fixed order: first one with the soft part
#'     ("cue"), then one without it (silence, i.e. a catch trial), so the
#'     participant knows what to listen for and what "nothing" sounds like.}
#'   \item{combined}{The detection trials followed by the recognition trials.}
#' }
#'
#' The training level `level_db` is the broadband gain in dB of the soft part
#' relative to its level in the sample file (the same variable as the adaptive
#' level of the test, default `-5`). With soft files 20 dB below the loud
#' files this equals a loud-to-soft level difference of 25 dB. It is capped
#' per sample so that the soft part never clips.
#'
#' Training results are **not** part of the threshold results: they are saved
#' separately, if at all, in `<subject>_<condition>_<timestamp>_training.csv`
#' with a `training = TRUE` column, which the app's run list and the
#' `_history.csv` / `_summary.csv` files never include.
#'
#' @param subject_id,condition Identifiers written to the training file.
#' @param samples Character vector of sample IDs.
#' @param task `"recognition"`, `"detection"` or `"combined"` (detection
#'   examples first, then recognition examples; used before
#'   [run_test_combined()]).
#' @param level_db Training gain (dB) of the soft part relative to its file
#'   level. Default -5.
#' @param calibration Optional calibration (only its ID is recorded).
#' @param playback Optional playback object from [new_playback()].
#' @param stimulus_loader `function(id, type)` returning a [tuneR::Wave] or
#'   `NULL`; `type` is one of `"music"`, `"noise"`, `"loud"`.
#' @param gap_ms Silence between loud and soft part (default 0).
#' @param language `"en"` or `"de"`; recorded and used for the console texts.
#' @param t A training object from `training_new()`.
#' @param response One of the training's response labels.
#' @param output_dir Directory for the training CSV.
#'
#' @return `training_new()`: a training object. `training_next()`: the next
#'   trial (list) or `NULL` when finished. `training_answer()`: list with
#'   `correct` and the text key `feedback`. `training_results()`: data frame
#'   of the trials answered so far.
#' @keywords internal
#' @name training
NULL

.training_plan <- function(task, samples) {
  if (identical(task, "combined")) {
    return(rbind(.training_plan("detection", samples),
                 .training_plan("recognition", samples)))
  }
  if (identical(task, "detection")) {
    ids <- sample(samples, 2, replace = length(samples) < 2)
    return(data.frame(sample = ids, stimulus = c("music", "none"),
                      catch = c(FALSE, TRUE), task = task,
                      stringsAsFactors = FALSE))
  }
  n <- length(samples)
  if (n == 1) {
    ids <- rep(samples, 2)
    types <- c("music", "noise")
  } else {
    ids <- sample(samples)
    types <- sample(c(rep("music", ceiling(n / 2)),
                      rep("noise", floor(n / 2))))
  }
  ord <- sample(length(ids))
  data.frame(sample = ids[ord], stimulus = types[ord], catch = FALSE,
             task = task, stringsAsFactors = FALSE)
}

#' @rdname training
#' @keywords internal
training_new <- function(subject_id, condition, samples,
                         task = c("recognition", "detection", "combined"),
                         level_db = -5, calibration = NULL, playback = NULL,
                         stimulus_loader = NULL, gap_ms = 0, language = "en") {
  task <- match.arg(task)
  language <- .check_language(language)
  if (length(samples) == 0) stop("No samples to train.", call. = FALSE)
  if (!is.numeric(level_db) || length(level_db) != 1 || is.na(level_db)) {
    stop("`level_db` must be a single number (dB).", call. = FALSE)
  }
  if (is.null(stimulus_loader)) stimulus_loader <- function(id, type) NULL
  samples <- unique(samples)

  t <- new.env(parent = emptyenv())
  t$cfg <- list(subject_id = subject_id, condition = condition, task = task,
                level_db = level_db, gap_ms = gap_ms, language = language,
                labels = if (task == "combined") NULL else .musper_task_labels(task),
                calibration_id = .calibration_id(calibration))
  t$plan <- .training_plan(task, samples)
  t$playback <- playback
  t$stim <- list()
  for (id in unique(t$plan$sample)) {
    needs_noise <- any(t$plan$sample == id & t$plan$task == "recognition")
    t$stim[[id]] <- list(
      loud = wave_to_numeric(stimulus_loader(id, "loud")),
      music = wave_to_numeric(stimulus_loader(id, "music")),
      noise = if (needs_noise) {
        wave_to_numeric(stimulus_loader(id, "noise"))
      } else {
        NULL
      }
    )
  }
  t$pos <- 1L
  t$current <- NULL
  t$history <- list()
  t$finished <- FALSE
  t$started <- Sys.time()
  t
}

# Highest gain that keeps the soft part of a sample from clipping.
.training_max_level <- function(stim) {
  peaks <- vapply(Filter(Negate(is.null), stim[c("music", "noise")]),
                  function(z) max(abs(z$x)), numeric(1))
  if (length(peaks) > 0 && all(peaks > 0)) {
    floor(min(-20 * log10(peaks)))
  } else {
    Inf
  }
}

#' @rdname training
#' @keywords internal
training_next <- function(t) {
  if (!is.null(t$current)) return(t$current)
  if (t$pos > nrow(t$plan)) {
    t$finished <- TRUE
    return(NULL)
  }
  p <- t$plan[t$pos, ]
  level <- if (p$catch) {
    NA_real_
  } else {
    min(t$cfg$level_db, .training_max_level(t$stim[[p$sample]]))
  }
  t$current <- list(sample = p$sample, trial = t$pos, n_trials = nrow(t$plan),
                    stimulus = p$stimulus, level_db = level, catch = p$catch,
                    training = TRUE, task = p$task,
                    part_start = t$pos == 1L || t$plan$task[t$pos - 1L] != p$task)
  t$current
}

#' @rdname training
#' @keywords internal
training_play <- function(t) {
  cur <- t$current
  if (is.null(cur)) stop("No pending trial.", call. = FALSE)
  if (is.null(t$playback)) return(invisible(FALSE))
  stim <- t$stim[[cur$sample]]
  loud <- stim$loud
  soft <- if (cur$catch) NULL else stim[[cur$stimulus]]
  ref <- stim$music
  if (is.null(loud) || is.null(ref) || (!cur$catch && is.null(soft))) {
    stop("Stimulus WAV files missing for sample '", cur$sample, "'.",
         call. = FALSE)
  }
  x <- if (cur$catch) {
    c(loud$x, numeric(round(t$cfg$gap_ms / 1000 * loud$sr)),
      numeric(length(ref$x)))
  } else {
    build_trial_signal(loud$x, soft$x, cur$level_db, t$cfg$gap_ms, loud$sr)
  }
  t$playback$play(x, loud$sr)
  invisible(TRUE)
}

#' @rdname training
#' @keywords internal
training_answer <- function(t, response) {
  cur <- t$current
  if (is.null(cur)) stop("No pending trial.", call. = FALSE)
  cfg <- t$cfg
  task <- cur$task
  labels <- .musper_task_labels(task)
  if (!response %in% labels) {
    stop("`response` must be one of: ", paste(labels, collapse = ", "),
         call. = FALSE)
  }
  if (task == "recognition") {
    correct <- identical(response, cur$stimulus)
    feedback <- paste0("training_fb_", cur$stimulus)
  } else {
    correct <- identical(response, if (cur$catch) "no" else "yes")
    feedback <- if (cur$catch) "training_fb_nocue" else "training_fb_cue"
  }
  t$history[[length(t$history) + 1L]] <- data.frame(
    subject_id = cfg$subject_id, condition = cfg$condition, task = task,
    language = cfg$language, training = TRUE, sample = cur$sample,
    trial = cur$trial, stimulus = cur$stimulus, level_db = cur$level_db,
    response = response, response_correct = correct, catch = cur$catch,
    calibration_id = cfg$calibration_id, stringsAsFactors = FALSE)
  t$current <- NULL
  t$pos <- t$pos + 1L
  if (t$pos > nrow(t$plan)) t$finished <- TRUE
  list(correct = correct, feedback = feedback)
}

#' @rdname training
#' @keywords internal
training_results <- function(t) {
  if (length(t$history) == 0) return(NULL)
  do.call(rbind, t$history)
}

#' @rdname training
#' @keywords internal
training_write <- function(t, output_dir) {
  res <- training_results(t)
  if (is.null(res)) return(NULL)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  stamp <- format(t$started, "%Y%m%d_%H%M%S")
  file <- file.path(output_dir, paste0(
    paste(t$cfg$subject_id, t$cfg$condition, stamp, sep = "_"),
    "_training.csv"))
  utils::write.csv(res, file, row.names = FALSE)
  file
}

#' Run the short training before the test
#'
#' Practice trials at a fixed, easy level with feedback after each trial, to
#' be run once before the detection and recognition tests (see
#' [training]). No adaptive engine is used and nothing is added to the
#' threshold histories or summaries; the trials are saved to a separate
#' `_training.csv` file with a `training` column.
#'
#' @inheritParams run_test
#' @param samples Sample IDs to practise with (default: the installed samples).
#' @param level_db Training gain in dB of the soft part relative to its file
#'   level. Default -5.
#' @param output_dir Directory for the training CSV. If `NULL` nothing is
#'   written.
#' @param observer Optional simulated observer (as for [run_test()]); the
#'   observer is queried at `level_db`.
#'
#' @return A list with `history` (one row per training trial) and `file`
#'   (path of the written CSV, or `NULL`).
#' @examples
#' res <- run_training("S01", "progA", samples = c("a", "b", "c", "d"),
#'                     observer = simulate_observer(seed = 1),
#'                     output_dir = tempdir())
#' res$history
#' @seealso [run_test()], [run_app()], [musper_text()]
#' @export
run_training <- function(subject_id, condition, samples = NULL,
                         task = c("recognition", "detection", "combined"),
                         level_db = -5, observer = NULL, calibration = NULL,
                         output_dir = ".", extdata_dir = NULL,
                         stimulus_loader = NULL, playback = NULL,
                         responder = NULL, gap_ms = 0, language = "en") {
  task <- match.arg(task)
  if (is.null(extdata_dir)) {
    extdata_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (is.null(samples) && nzchar(extdata_dir) && dir.exists(extdata_dir)) {
    samples <- list.dirs(extdata_dir, full.names = FALSE, recursive = FALSE)
  }
  if (length(samples) == 0) {
    stop("No samples to train. Provide `samples` or a valid `extdata_dir`.",
         call. = FALSE)
  }
  if (is.null(stimulus_loader)) {
    stimulus_loader <- if (nzchar(extdata_dir) && dir.exists(extdata_dir)) {
      .default_stimulus_loader(extdata_dir)
    } else {
      function(id, type) NULL
    }
  }
  if (is.null(observer) && is.null(responder)) responder <- console_responder

  t <- training_new(subject_id, condition, samples, task = task,
                    level_db = level_db, calibration = calibration,
                    playback = if (is.null(observer)) playback else NULL,
                    stimulus_loader = stimulus_loader, gap_ms = gap_ms,
                    language = language)
  lang <- t$cfg$language
  if (is.null(observer)) {
    message(musper_text(if (task == "combined") "training_intro_part1" else
      paste0("training_intro_", task), lang))
  }
  while (!is.null(trial <- training_next(t))) {
    if (is.null(observer) && task == "combined" && trial$part_start &&
        trial$trial > 1L) {
      message(musper_text("training_intro_part2", lang))
    }
    labels <- .musper_task_labels(trial$task)
    if (!is.null(observer)) {
      obs <- if (task == "combined" && is.list(observer) &&
                 all(c("detection", "recognition") %in% names(observer))) {
        observer[[trial$task]]
      } else {
        observer
      }
      response <- .observer_response(obs, trial$task, trial, labels)
    } else {
      training_play(t)
      response <- responder(trial$task, labels, trial)
    }
    fb <- training_answer(t, response)
    if (is.null(observer)) {
      message(musper_text(if (fb$correct) "training_correct" else
        "training_incorrect", lang), " ",
        musper_text(fb$feedback, lang))
    }
  }
  list(history = training_results(t),
       file = if (is.null(output_dir)) NULL else training_write(t, output_dir))
}
