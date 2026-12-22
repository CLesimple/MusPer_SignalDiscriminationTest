# Two-window mode: the operator window shows the progress of the run and the
# participant window (`?view=participant`) shows only the instructions and the
# answer buttons. Both are views of the shared run controller (run_state.R).

# View requested by the query string of the page address.
.musper_view_query <- function(query) {
  if (is.null(query) || length(query) != 1 || is.na(query)) return("operator")
  qs <- shiny::parseQueryString(query)
  if (identical(qs$view, "participant")) "participant" else "operator"
}

.musper_view <- function(session) {
  q <- suppressWarnings(
    tryCatch(session$request$QUERY_STRING, error = function(e) NULL))
  if (is.null(q) || !nzchar(q)) {
    q <- tryCatch(shiny::isolate(session$clientData$url_search),
                  error = function(e) NULL)
  }
  .musper_view_query(q)
}

.participant_server <- function(input, output, session, ctl, language) {
  ctl$participants <- ctl$participants + 1L
  run_ctl_touch(ctl)
  session$onSessionEnded(function() {
    ctl$participants <- max(0L, ctl$participants - 1L)
    tryCatch(run_ctl_touch(ctl), error = function(e) NULL)
  })

  # Rendered from the shared state on every (re)connect, so a reopened window
  # resumes at the current trial.
  output$participant_ui <- shiny::renderUI({
    run_ctl_depend(ctl)
    .participant_page(ctl, language)
  })

  shiny::observeEvent(input$part_begin, run_ctl_begin_part(ctl))
  # Answers carry the id of the trial they were given for; duplicates and
  # answers for an earlier trial are ignored by the controller.
  shiny::observeEvent(input$answer, {
    a <- input$answer
    run_ctl_answer(ctl, a$idx, a$trial)
  })
  invisible()
}

.participant_page <- function(ctl, language) {
  s <- ctl$session
  lang <- if (is.null(s)) language else s$cfg$language
  if (!isTRUE(ctl$active) || is.null(s)) {
    key <- if (identical(ctl$status, "finished")) "finished_thanks" else
      "wait_start"
    return(shiny::div(class = "card intro", shiny::p(musper_text(key, lang))))
  }
  task <- s$cfg$task
  part <- if (!is.null(ctl$combined)) {
    shiny::div(class = "progress-line",
               musper_text(if (task == "detection") "part1_short" else
                 "part2_short", lang))
  }
  switch(
    ctl$phase,
    intro = shiny::tagList(
      shiny::div(class = "progress-line",
                 musper_text(if (task == "detection") "part1_heading" else
                   "part2_heading", lang)),
      shiny::div(class = "card intro",
        shiny::p(musper_text(paste0("test_intro_", task), lang)),
        shiny::actionButton("part_begin", musper_text("part_begin", lang),
                            class = "btn-primary"))),
    respond = shiny::tagList(
      part,
      .response_buttons(
        c("resp_a", "resp_b"), response_button_text(task, lang),
        if (task == "detection") "big-btn long" else "big-btn",
        trial_id = ctl$trial_id)),
    error = shiny::tagList(
      part, shiny::div(class = "card bad",
                       musper_text("playback_error", lang))),
    shiny::tagList(part,
                   shiny::div(class = "listen", musper_text("listen", lang)))
  )
}

# What the operator sees during a run in two-window mode.
.operator_monitor <- function(ctl) {
  s <- ctl$session
  lang <- s$cfg$language
  ph <- ctl$phase
  part <- if (!is.null(ctl$combined)) {
    if (s$cfg$task == "detection") "Part 1 of 2: detection" else
      "Part 2 of 2: recognition"
  } else {
    paste("Task:", s$cfg$task)
  }
  state <- switch(
    ph,
    intro = "Waiting for the participant to press Start.",
    respond = "Waiting for the participant's answer.",
    error = paste("Playback error:", ctl$error),
    "Playing the next trial ...")
  pr <- session_progress(s)
  prog <- run_ctl_progress(ctl)
  rows <- lapply(seq_len(nrow(prog)), function(i) {
    p <- prog[i, ]
    txt <- sprintf("%s: %d / %d trials", sub("^sample", "", p$sample),
                   p$done, p$n)
    if (!is.na(p$floor_db)) {
      txt <- paste0(txt, sprintf(", floor %.1f dB%s", p$floor_db,
                                 if (p$released) " (released)" else ""))
    }
    shiny::tags$li(txt)
  })
  n_part <- ctl$participants
  shiny::tagList(
    shiny::div(class = "progress-line", part),
    shiny::div(class = "card",
      shiny::h4(sprintf("Trial %d of %d", pr$overall, pr$total)),
      shiny::p(state),
      shiny::tags$ul(rows)),
    shiny::div(class = "card",
      shiny::p(class = if (n_part > 0) "ok" else "bad",
               if (n_part > 0) "Participant window: connected" else
                 "Participant window: not connected"),
      shiny::tags$a(href = "?view=participant", target = "musper_participant",
                    class = "btn btn-primary btn-lg",
                    "Open participant window")),
    if (identical(ph, "error")) {
      shiny::actionButton("abort_yes", musper_text("back_setup", lang))
    },
    shiny::actionButton("abort", musper_text("abort", lang),
                        class = "btn-default"))
}
