# Run controller: the state machine of one test run (intro -> trials -> done),
# kept outside the Shiny reactive values so that it can be tested without a
# browser and shared between browser sessions (operator and participant
# window).
#
# Phases: idle -> [intro ->] next -> listen -> respond -> next ... -> idle.
# `error` is entered when the playback fails. The controller has no knowledge
# of the UI; the Shiny layer calls these functions and re-renders when the
# version counter (`ctl$ver`) changes. Exactly one session, the "driver",
# executes the automatic steps (advance, play) so no trial is processed twice.

run_ctl_new <- function(output_dir) {
  ctl <- new.env(parent = emptyenv())
  ctl$output_dir <- output_dir
  ctl$ver <- shiny::reactiveVal(0L)
  ctl$participants <- 0L
  .run_ctl_clear(ctl)
  ctl$status <- "idle"
  ctl
}

.run_ctl_clear <- function(ctl) {
  ctl$active <- FALSE
  ctl$phase <- "idle"
  ctl$driver <- NULL
  ctl$session <- NULL
  ctl$combined <- NULL
  ctl$trial <- NULL
  ctl$trial_id <- 0L
  ctl$ticks <- 0L
  ctl$error <- NULL
  ctl$summary <- NULL
  ctl$summary_det <- NULL
  invisible(ctl)
}

# Tell all sessions that the state changed.
run_ctl_touch <- function(ctl) {
  shiny::isolate(ctl$ver(ctl$ver() + 1L))
  invisible(ctl)
}

# Reactive dependency on the state (call inside reactive code).
run_ctl_depend <- function(ctl) {
  ctl$ver()
  invisible(ctl)
}

# Begin a run. Returns FALSE (and changes nothing) while another run is
# active: the run lock. `session` is a session_new() object, or the object of
# combined_new() when `combined` is given.
run_ctl_start <- function(ctl, token, session = NULL, combined = NULL) {
  if (isTRUE(ctl$active)) return(FALSE)
  .run_ctl_clear(ctl)
  ctl$active <- TRUE
  ctl$status <- "running"
  ctl$driver <- token
  ctl$combined <- combined
  ctl$session <- if (!is.null(combined)) combined$session else session
  ctl$phase <- if (!is.null(combined)) "intro" else "next"
  run_ctl_touch(ctl)
  TRUE
}

run_ctl_is_driver <- function(ctl, token) {
  isTRUE(ctl$active) && identical(ctl$driver, token)
}

# A session takes over the automatic steps of an active run that has no
# driver (e.g. after the operator window was closed and reopened).
run_ctl_claim <- function(ctl, token) {
  if (isTRUE(ctl$active) && is.null(ctl$driver)) {
    ctl$driver <- token
    return(TRUE)
  }
  FALSE
}

run_ctl_drop <- function(ctl, token) {
  if (identical(ctl$driver, token)) ctl$driver <- NULL
  invisible(ctl)
}

# Participant presses "Start" on the instruction screen.
run_ctl_begin_part <- function(ctl) {
  if (!isTRUE(ctl$active) || !identical(ctl$phase, "intro")) return(FALSE)
  ctl$phase <- "next"
  run_ctl_touch(ctl)
  TRUE
}

# Pick the next trial, move on to the recognition part or finish the run.
run_ctl_advance <- function(ctl) {
  if (!isTRUE(ctl$active) || !identical(ctl$phase, "next")) {
    return(invisible(ctl$phase))
  }
  s <- ctl$session
  trial <- session_next(s)
  if (is.null(trial)) {
    cmb <- ctl$combined
    if (!is.null(cmb)) {
      nxt <- combined_advance(cmb, ctl$output_dir)
      if (identical(nxt, "recognition")) {
        ctl$session <- cmb$session
        ctl$phase <- "intro"
        run_ctl_touch(ctl)
        return(invisible(ctl$phase))
      }
      ctl$summary_det <- cmb$results$detection$summary
      ctl$summary <- cmb$results$recognition$summary
    } else {
      session_write(s, ctl$output_dir)
      ctl$summary <- session_results(s)$summary
    }
    ctl$phase <- "idle"
    ctl$active <- FALSE
    ctl$driver <- NULL
    ctl$status <- "finished"
  } else {
    ctl$trial <- trial
    ctl$trial_id <- ctl$trial_id + 1L
    ctl$ticks <- 0L
    ctl$phase <- "listen"
  }
  run_ctl_touch(ctl)
  invisible(ctl$phase)
}

# One step of the "Listen..." phase: the first call only lets the screen
# update, the second plays the trial.
run_ctl_tick <- function(ctl) {
  if (!isTRUE(ctl$active) || !identical(ctl$phase, "listen")) return(FALSE)
  if (ctl$ticks < 1L) {
    ctl$ticks <- ctl$ticks + 1L
    return(FALSE)
  }
  ctl$ticks <- 0L
  ok <- tryCatch({
    session_play(ctl$session)
    TRUE
  }, error = function(e) {
    ctl$error <- conditionMessage(e)
    FALSE
  })
  ctl$phase <- if (ok) "respond" else "error"
  run_ctl_touch(ctl)
  ok
}

# Record an answer. `trial_id` (if given) must be the id of the trial the
# answer was given for; duplicate or stale answers are ignored. Returns TRUE
# only if the answer was recorded.
run_ctl_answer <- function(ctl, idx, trial_id = NULL) {
  if (!isTRUE(ctl$active) || !identical(ctl$phase, "respond")) return(FALSE)
  if (!is.null(trial_id) &&
      (length(trial_id) != 1 || is.na(suppressWarnings(as.integer(trial_id))) ||
       as.integer(trial_id) != ctl$trial_id)) {
    return(FALSE)
  }
  s <- ctl$session
  idx <- suppressWarnings(as.integer(idx))
  if (length(idx) != 1 || is.na(idx) || !idx %in% seq_along(s$cfg$labels)) {
    return(FALSE)
  }
  session_answer(s, s$cfg$labels[idx])
  ctl$phase <- "next"
  run_ctl_touch(ctl)
  TRUE
}

# Abort the active run; what exists so far is written as partial files.
run_ctl_abort <- function(ctl) {
  if (!isTRUE(ctl$active)) return(FALSE)
  if (!is.null(ctl$combined)) {
    combined_abort(ctl$combined, ctl$output_dir)
  } else {
    session_write(ctl$session, ctl$output_dir, partial = TRUE)
  }
  .run_ctl_clear(ctl)
  ctl$status <- "aborted"
  run_ctl_touch(ctl)
  TRUE
}

# Per-sample progress for the operator: trials done, planned trials and the
# floor state of each sample.
run_ctl_progress <- function(ctl) {
  s <- ctl$session
  if (is.null(s)) return(NULL)
  rows <- lapply(s$samples, function(id) {
    tr <- s$tracks[[id]]
    fl <- tr$floor_now
    data.frame(
      sample = id, done = length(tr$rows), n = s$cfg$n_trials,
      finished = isTRUE(tr$done),
      floor_db = if (is.null(fl) || !is.finite(fl)) NA_real_ else fl,
      released = isTRUE(tr$released), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
