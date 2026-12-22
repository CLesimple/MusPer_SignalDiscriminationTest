#' Touch-friendly Shiny app for running the test
#'
#' Starts the test application intended for the PC with the ASIO sound card
#' and a touch screen (open it full-screen in the browser). Audio is played
#' **server-side** through the ASIO backend (see [new_playback()]), not through
#' the browser.
#'
#' Screens:
#' \itemize{
#'   \item **Setup / management**: participant number, condition, test mode
#'     (default: detection followed by recognition with a prior from the
#'     detection threshold, see [run_test_combined()]; or a single task:
#'     recognition or detection with QUEST+ or Levitt), samples,
#'     number of trials, ASIO device and channel, calibration status and
#'     previous runs (release mode: reduced, see below).
#'   \item **Calibration**: play the calibration noise / 1 kHz check tone,
#'     enter the SPL meter reading, and store the calibration once. It is
#'     loaded automatically afterwards; the test is blocked if the device,
#'     channel or sample rate differ from the calibrated setup.
#'   \item **Training**: a short practice run (button on the setup screen) with
#'     feedback after each trial; see [run_training()].
#'   \item **Test**: large response buttons (music/noise or yes/no).
#' }
#'
#' @param output_dir Directory for the result CSVs. Defaults to
#'   `musper_results` in the working directory.
#' @param cal_dir Directory of the stored calibrations. Defaults to
#'   [calibration_dir()].
#' @param samples_dir Samples directory. Defaults to the installed samples.
#' @param python Python executable for the ASIO helper.
#' @param host,port,launch.browser Passed to [shiny::runApp()].
#' @param language Initially selected language of the test screen, `"en"` or
#'   `"de"`; it can be changed on the setup screen. Default `NULL`: `"de"` in
#'   release mode, `"en"` in developer mode. See [musper_text()].
#' @param developer If `TRUE`, start in **developer mode** (all parameters
#'   exposed, as in earlier versions). Default: the option `musper.developer`
#'   or `FALSE`, i.e. the **release mode** for clinical testing. See below.
#'
#' @section Release and developer mode:
#' The default **release mode** shows only participant (previous participants
#' drop-down and number), condition, language (default Deutsch), playback
#' device and channel, calibration, the training gain, the training button and
#' the start button, plus a confirmation text generated from the fixed
#' settings (test mode, items, catch trials, guess rate, floor). All other
#' parameters are fixed to [musper_release_settings()]: detection then
#' recognition with prior, samples A-C only, interleaved, 15 detection and 25
#' recognition items per sample, no catch trials, detection guess rate 0,
#' floor at the 50 %-heard level, released (lowered by 2 dB) if 12 of the
#' first 15 recognition items of a sample are correct. **Developer mode**
#' exposes every parameter (single-task mode, engines, adaptive stopping,
#' all samples, floor settings, ...). Start with `run_app(developer = TRUE)`,
#' set `options(musper.developer = TRUE)`, or tick "Developer mode" at the
#' bottom of the setup screen (it asks for confirmation and is only available
#' on the setup screen, never during a test). Combined-mode output files have
#' the columns `developer_mode` and `release_config` (`TRUE` if all protocol
#' parameters equal the release values).
#'
#' @section Participant window:
#' With `participant_window = TRUE` the test is shown in two browser windows.
#' The operator window (the one that opens at start) holds setup,
#' calibration, training and start, and during a test shows the progress
#' (per sample, floor flags) and the button "Open participant window". The
#' participant window (`?view=participant` after the app address, opened by
#' that button) shows only the instructions and the answer buttons. The state
#' of the run is kept by the R process, not by the browser: if the participant
#' window is closed by accident it can be reopened and resumes at the current
#' trial, and answers that arrive twice or for an earlier trial are ignored.
#' Only one run can be active at a time. The default (`FALSE`) is the
#' single-window flow of earlier versions. See `docs/participant_window.md`.
#'
#' @param participant_window If `TRUE`, use the two-window mode. Default: the
#'   option `musper.participant_window` or `FALSE` (single window).
#' @return Does not return until the app is stopped.
#' @export
run_app <- function(output_dir = file.path(getwd(), "musper_results"),
                    cal_dir = NULL,
                    samples_dir = NULL, python = NULL,
                    host = "127.0.0.1", port = NULL, launch.browser = TRUE,
                    language = NULL,
                    developer = getOption("musper.developer", FALSE),
                    participant_window =
                      getOption("musper.participant_window", FALSE)) {
  if (is.null(cal_dir)) cal_dir <- calibration_dir()
  developer <- isTRUE(developer)
  if (is.null(language)) language <- if (developer) "en" else "de"
  app <- build_app(output_dir, cal_dir, samples_dir, python, language,
                   developer, participant_window = isTRUE(participant_window))
  shiny::runApp(app, host = host, port = port, launch.browser = launch.browser)
}

#' Validate a participant / condition identifier (safe for file names)
#' @param x Character scalar.
#' @return `TRUE` if `x` is non-empty and uses only letters, digits, `.`, `-`.
#'   Underscores are rejected because they separate the output file name parts.
#' @keywords internal
valid_id <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) &&
    grepl("^[A-Za-z0-9.-]+$", x)
}

#' List previous runs found in an output directory
#' @param output_dir Directory with `*_summary.csv` files.
#' @return Data frame: `subject_id`, `condition`, `task`, `n_samples`, `file`.
#' @keywords internal
list_runs <- function(output_dir) {
  empty <- data.frame(subject_id = character(), condition = character(),
                      task = character(), n_samples = integer(),
                      file = character(), stringsAsFactors = FALSE)
  if (!dir.exists(output_dir)) return(empty)
  files <- list.files(output_dir, pattern = "_summary\\.csv$",
                      full.names = TRUE)
  files <- files[!grepl("_partial_summary\\.csv$", files)]
  if (length(files) == 0) return(empty)
  rows <- lapply(files, function(f) {
    d <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE),
                  error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0 || is.null(d$subject_id)) return(NULL)
    data.frame(subject_id = as.character(d$subject_id[1]),
               condition = as.character(d$condition[1]),
               task = as.character(d$task[1]), n_samples = nrow(d),
               file = basename(f), stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  out <- do.call(rbind, rows)
  out[order(out$file, decreasing = TRUE), , drop = FALSE]
}

.app_css <- "
body { background:#f4f6f8; font-size:22px; }
.btn { touch-action: manipulation; user-select:none; font-size:24px; padding:16px 28px; }
.big-btn { width:100%; height:260px; font-size:56px; font-weight:bold; border-radius:24px; white-space:normal; line-height:1.15; }
.big-btn.long { font-size:40px; }
.card { background:white; border-radius:12px; padding:18px; margin:12px 0; }
.ok { color:#1a7f37; font-weight:bold; } .bad { color:#c62828; font-weight:bold; }
.listen { text-align:center; font-size:64px; margin-top:120px; color:#555; }
.progress-line { text-align:center; color:#666; margin-bottom:16px; }
.fb { text-align:center; font-size:48px; margin-top:60px; }
.fb-text { text-align:center; font-size:36px; color:#444; margin:24px 0; }
.card.intro { font-size:30px; }
.key-hint { display:block; font-size:22px; font-weight:normal; opacity:.6; margin-top:6px; }
"

# Keyboard shortcuts: "a" presses the left and "l" the right response button
# (by on-screen position, so they follow the layout). Only visible response
# buttons (class `resp-btn`) are targeted, so the keys do nothing during
# playback, on the setup screen or while a dialog is open.
.shortcut_keys <- c(left = "a", right = "l")

.response_buttons <- function(ids, txt, cls, keys = .shortcut_keys,
                              trial_id = NULL) {
  btn <- function(id, idx, label, colour, key) {
    b <- shiny::actionButton(
      id, shiny::tagList(label, shiny::span(class = "key-hint", toupper(key))),
      class = paste(cls, "resp-btn", colour))
    # The participant window tags each button with the trial it belongs to,
    # so that an answer for an earlier trial can be recognised and ignored.
    if (!is.null(trial_id)) {
      b$attribs[["data-trial"]] <- trial_id
      b$attribs[["data-idx"]] <- idx
    }
    b
  }
  shiny::fluidRow(
    shiny::column(6, btn(ids[1], 1, txt[1], "btn-success", keys[["left"]])),
    shiny::column(6, btn(ids[2], 2, txt[2], "btn-danger", keys[["right"]])))
}

.shortcut_js <- function(keys = .shortcut_keys) {
  sprintf("
(function() {
  var keys = {left: '%s', right: '%s'};
  document.addEventListener('keydown', function(e) {
    if (e.repeat || e.ctrlKey || e.altKey || e.metaKey || e.shiftKey) return;
    if (e.defaultPrevented || typeof e.key !== 'string') return;
    var k = e.key.toLowerCase();
    if (k !== keys.left && k !== keys.right) return;
    var t = e.target;
    if (t && (t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return;
    if (document.body.classList.contains('modal-open')) return;
    var btns = Array.prototype.filter.call(
      document.querySelectorAll('.resp-btn'),
      function(b) { return b.offsetParent !== null && !b.disabled && !b.dataset.used; });
    if (btns.length < 2) return;
    btns.sort(function(a, b) {
      return a.getBoundingClientRect().left - b.getBoundingClientRect().left;
    });
    var btn = (k === keys.left) ? btns[0] : btns[btns.length - 1];
    e.preventDefault();
    btn.click();
  });
  document.addEventListener('click', function(e) {
    var b = e.target.closest ? e.target.closest('.resp-btn') : null;
    if (!b) return;
    if (b.dataset.used) { e.stopImmediatePropagation(); e.preventDefault(); return; }
    Array.prototype.forEach.call(document.querySelectorAll('.resp-btn'),
      function(x) { x.dataset.used = '1'; });
    if (b.dataset.trial && window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue('answer', {trial: parseInt(b.dataset.trial, 10),
        idx: parseInt(b.dataset.idx, 10), nonce: Math.random()},
        {priority: 'event'});
    }
  }, true);
})();
", keys[["left"]], keys[["right"]])
}

build_app <- function(output_dir, calibration_dir, samples_dir = NULL,
                      python = NULL, language = "en", developer = FALSE,
                      participant_window = FALSE) {
  language <- .check_language(language)
  developer <- isTRUE(developer)
  participant_window <- isTRUE(participant_window)
  # In two-window mode the run state is shared by all browser sessions; in the
  # single-window flow every session has its own (see server()).
  shared_ctl <- if (participant_window) run_ctl_new(output_dir) else NULL
  if (is.null(samples_dir)) {
    samples_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  sample_ids <- if (nzchar(samples_dir) && dir.exists(samples_dir)) {
    list.dirs(samples_dir, full.names = FALSE, recursive = FALSE)
  } else {
    character(0)
  }
  devices <- suppressWarnings(list_audio_devices(python))
  dev_names <- if (nrow(devices) > 0) {
    unique(devices$name[devices$asio | !any(devices$asio)])
  } else {
    character(0)
  }
  dev_choices <- c("None (dry run, no sound)" = "", stats::setNames(dev_names, dev_names))

  operator_ui <- shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$style(.app_css),
      shiny::tags$script(shiny::HTML(.shortcut_js())),
      shiny::tags$meta(name = "viewport",
                       content = "width=device-width, initial-scale=1")
    ),
    shiny::titlePanel("MusPer signal test"),
    shiny::actionButton("fullscreen", "Full screen",
                        onclick = "document.documentElement.requestFullscreen()"),
    shiny::conditionalPanel("output.screen == 'setup'", shiny::div(class = "card",
      shiny::h3("Participant and condition"),
      shiny::selectInput("prev_subject", "Previous participant", choices = "(new)"),
      shiny::textInput("subject", "Participant number"),
      shiny::textInput("condition", "Condition"),
      shiny::radioButtons("language", "Language / Sprache (test screen)",
                          inline = TRUE, choices = stats::setNames(
                            names(musper_languages()), musper_languages()),
                          selected = language),
      # Developer-only parameters (hidden, not removed, in release mode so the
      # values of the shared fields survive a switch).
      shiny::conditionalPanel("output.developer == 'yes'",
      shiny::radioButtons("mode", "Test mode", choices = c(
        "Detection, then recognition with prior from detection (recommended)" = "combined",
        "Single task (detection OR recognition)" = "single")),
      shiny::checkboxGroupInput("samples", "Samples", choices = sample_ids,
                                selected = .combined_default_samples(sample_ids),
                                inline = TRUE),
      shiny::checkboxInput("interleave",
                           "Interleave samples (mix trials of all samples)", TRUE),
      shiny::conditionalPanel("input.mode == 'combined'",
        shiny::numericInput("n_detection", "Detection: trials per sample (incl. catch trials)", 15, min = 5, max = 100),
        shiny::sliderInput("catch_rate_c", "Detection: catch trials (no soft part; 0 = none, then the fixed guess rate below is used)", 0, 0.5, 0, step = 0.05),
        shiny::numericInput("detection_guess", "Detection: fixed guess rate without catch trials (0 = answer yes only if sure)", 0, min = 0, max = 0.45, step = 0.01),
        shiny::numericInput("n_recognition", "Recognition: trials per sample", 25, min = 10, max = 200),
        shiny::checkboxInput("use_floor",
          "Floor: present recognition levels only at or above a heard level of the detection part", TRUE),
        shiny::conditionalPanel("input.use_floor",
          shiny::selectInput("floor_heard", "Floor level (heard fraction in the detection part)",
                             c("50 % heard (detection threshold)" = "0.5",
                               "80 % heard" = "0.8"), "0.5"),
          shiny::numericInput("release_k", "Release the floor if at least this many ...", 12, min = 1, max = 100),
          shiny::numericInput("release_n", "... of the first N recognition items of a sample are correct", 15, min = 1, max = 100),
          shiny::numericInput("release_step_db", "After release, lower the floor by (dB)", 2, min = 0, max = 20, step = 1)),
        shiny::p("Fixed trial numbers (QUEST+, no adaptive stopping). Detection runs first for all samples; its thresholds then set the prior and the floor of the recognition part.")),
      shiny::conditionalPanel("input.mode == 'single'",
      shiny::radioButtons("task", "Task", inline = TRUE, choices = c(
        "Recognition (music vs noise)" = "recognition",
        "Detection (heard the soft part? yes/no)" = "detection")),
      shiny::radioButtons("engine", "Adaptive engine", inline = TRUE, choices = c(
        "QUEST+" = "questplus", "Levitt staircase" = "levitt")),
      shiny::numericInput("n_trials", "Trials per sample (maximum if adaptive stopping)", 20, min = 5, max = 200),
      shiny::checkboxInput("adaptive_stop",
                           "Stop each sample early when precise enough", FALSE),
      shiny::conditionalPanel("input.adaptive_stop",
        shiny::conditionalPanel("input.engine == 'questplus'",
          shiny::numericInput("stop_sd", "Target posterior SD (dB)", 2, min = 0.5, max = 10, step = 0.5)),
        shiny::conditionalPanel("input.engine == 'levitt'",
          shiny::numericInput("stop_reversals", "Reversals to stop", 8, min = 4, max = 20)),
        shiny::numericInput("min_trials", "Minimum trials per sample (default: 30 recognition, 40 detection)",
                            musper_default_min_trials("recognition"), min = 5, max = 200)),
      shiny::conditionalPanel("input.task == 'detection'",
        shiny::sliderInput("catch_rate", "Catch trials (no soft part)", 0, 0.5, 0.0, step = 0.05)))),
      shiny::h3("Playback"),
      shiny::selectInput("device", "ASIO device", choices = dev_choices),
      shiny::numericInput("channel", "Output channel (1-based)", 1, min = 1, max = 64),
      shiny::uiOutput("cal_status"),
      shiny::actionButton("to_cal", "Calibration..."),
      shiny::numericInput("training_level", "Training: gain of the soft part (dB re file level)", -5, min = -20, max = 30, step = 1),
      shiny::actionButton("start_training", "Training (practice)"),
      shiny::conditionalPanel("output.developer != 'yes'",
                              shiny::uiOutput("release_summary")),
      shiny::actionButton("start", "Start test", class = "btn-primary"),
      shiny::h3("Previous runs"),
      shiny::tableOutput("runs"),
      shiny::hr(),
      shiny::checkboxInput("dev_toggle", "Developer mode (all parameters)",
                           developer)
    )),
    shiny::conditionalPanel("output.screen == 'calibration'", shiny::div(class = "card",
      shiny::h3("Calibration"),
      shiny::p("1. Play the calibration noise. 2. Adjust the RME output gain until the SPL meter reads 65 dB(A). 3. Enter the reading and save. The calibration is stored and re-used for all later tests."),
      shiny::actionButton("play_cal", "Play calibration noise"),
      shiny::actionButton("play_tone", "Play 1 kHz check tone"),
      shiny::textInput("operator", "Operator"),
      shiny::numericInput("meter_db", "SPL meter reading, dB(A)", 65, step = 0.1),
      shiny::textAreaInput("gain_notes", "RME gain / settings notes"),
      shiny::actionButton("save_cal", "Save calibration", class = "btn-primary"),
      shiny::actionButton("cal_back", "Back"),
      shiny::h4("Calibration history"),
      shiny::tableOutput("cal_history")
    )),
    shiny::conditionalPanel("output.screen == 'test'", shiny::uiOutput("test_ui")),
    shiny::conditionalPanel("output.screen == 'training'",
                            shiny::uiOutput("training_ui")),
    shiny::conditionalPanel("output.screen == 'done'",
                            shiny::uiOutput("done_ui"))
  )

  participant_ui <- shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$style(.app_css),
      shiny::tags$script(shiny::HTML(.shortcut_js())),
      shiny::tags$meta(name = "viewport",
                       content = "width=device-width, initial-scale=1")
    ),
    shiny::tags$title("MusPer participant"),
    shiny::actionButton(
      "fullscreen", "Full screen",
      onclick = "document.documentElement.requestFullscreen()"),
    shiny::uiOutput("participant_ui")
  )

  # The participant window is the same app with `?view=participant`. The
  # single-window flow keeps the plain static page.
  ui <- if (!participant_window) operator_ui else function(req) {
    if (identical(.musper_view_query(req$QUERY_STRING), "participant")) {
      participant_ui
    } else {
      operator_ui
    }
  }

  server <- function(input, output, session) {
    # Participant window of the two-window mode: only the participant view.
    if (identical(.musper_view(session), "participant")) {
      if (!is.null(shared_ctl)) {
        ctl <- shared_ctl
        .participant_server(input, output, session, ctl, language)
      }
      return(invisible())
    }
    ctl <- if (is.null(shared_ctl)) run_ctl_new(output_dir) else shared_ctl
    token <- session$token
    two_windows <- !is.null(shared_ctl)
    rv <- shiny::reactiveValues(
      screen = "setup", cal = load_calibration(calibration_dir),
      cal_tick = 0, runs = list_runs(output_dir),
      training = NULL, tphase = "idle", tticks = 0, ttrial = NULL,
      tfb = NULL, terror = NULL,
      tpart2_shown = FALSE, dev = developer
    )
    # An operator window opened while a run is active (e.g. reloaded) takes
    # over the run and shows the test screen again.
    if (two_windows && isTRUE(ctl$active)) {
      run_ctl_claim(ctl, token)
      rv$screen <- "test"
    }
    session$onSessionEnded(function() run_ctl_drop(ctl, token))
    output$screen <- shiny::renderText(rv$screen)
    shiny::outputOptions(output, "screen", suspendWhenHidden = FALSE)
    output$developer <- shiny::renderText(if (isTRUE(rv$dev)) "yes" else "no")
    shiny::outputOptions(output, "developer", suspendWhenHidden = FALSE)

    # Effective settings: the fixed release values, or (developer mode) the
    # values of the setup screen.
    app_settings <- function() {
      lang <- if (is.null(input$language)) language else input$language
      if (!isTRUE(rv$dev)) {
        st <- musper_release_settings()
        st$samples <- intersect(st$samples, sample_ids)
        st$language <- lang
        st$training_level_db <- input$training_level
        return(st)
      }
      has_floor <- isTRUE(input$use_floor)
      list(
        mode = if (identical(input$mode, "single")) "single" else "combined",
        samples = input$samples, interleave = isTRUE(input$interleave),
        n_detection = input$n_detection, n_recognition = input$n_recognition,
        catch_rate = input$catch_rate_c,
        detection_guess = if (is.null(input$detection_guess)) 0 else input$detection_guess,
        use_prior = TRUE, use_floor = has_floor,
        floor_heard = if (has_floor) as.numeric(input$floor_heard) else 0.5,
        floor_margin = 0,
        release_k = if (has_floor) input$release_k,
        release_n = if (has_floor) input$release_n else 15,
        release_step_db = if (has_floor) input$release_step_db else 2,
        language = lang, training_level_db = input$training_level)
    }

    output$release_summary <- shiny::renderUI({
      st <- musper_release_settings()
      st$samples <- intersect(st$samples, sample_ids)
      lang <- if (is.null(input$language)) language else input$language
      lines <- musper_release_summary(lang, st)
      shiny::div(class = "card",
                 shiny::h4(lines[1]),
                 shiny::tags$ul(lapply(lines[-1], shiny::tags$li)))
    })

    # Developer mode can only be switched on the setup screen (the checkbox is
    # not shown during calibration, training or a test) and switching it on
    # needs a confirmation.
    shiny::observeEvent(input$dev_toggle, {
      want <- isTRUE(input$dev_toggle)
      if (want == isTRUE(rv$dev) || rv$screen != "setup") return()
      if (want) {
        shiny::showModal(shiny::modalDialog(
          "Switch to developer mode? All parameters become editable and the fixed clinical settings no longer apply.",
          footer = shiny::tagList(
            shiny::actionButton("dev_no", "Cancel"),
            shiny::actionButton("dev_yes", "Developer mode",
                                class = "btn-warning")),
          easyClose = FALSE))
      } else {
        rv$dev <- FALSE
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$dev_yes, {
      shiny::removeModal()
      rv$dev <- TRUE
    })
    shiny::observeEvent(input$dev_no, {
      shiny::removeModal()
      shiny::updateCheckboxInput(session, "dev_toggle", value = FALSE)
    })

    sample_rate <- function() {
      for (id in app_settings()$samples) {
        f <- file.path(samples_dir, id, paste0(id, "_soft.wav"))
        if (file.exists(f)) {
          return(tryCatch(tuneR::readWave(f, to = 1)@samp.rate,
                          error = function(e) NA_real_))
        }
      }
      NA_real_
    }
    cal_check <- function() {
      check_calibration(rv$cal, device = input$device, channel = input$channel,
                        sample_rate = sample_rate())
    }
    make_playback <- function() {
      new_playback(if (nzchar(input$device)) "asio" else "null",
                   device = input$device, channel = input$channel,
                   python = python, sample_rate = sample_rate())
    }

    shiny::observe({
      ids <- unique(rv$runs$subject_id)
      shiny::updateSelectInput(session, "prev_subject",
                               choices = c("(new)", ids))
    })
    shiny::observeEvent(input$prev_subject, {
      if (input$prev_subject != "(new)") {
        shiny::updateTextInput(session, "subject", value = input$prev_subject)
      }
    })

    shiny::observeEvent(input$task, {
      shiny::updateNumericInput(session, "min_trials",
                                value = musper_default_min_trials(input$task))
    })

    output$runs <- shiny::renderTable(rv$runs)
    output$cal_history <- shiny::renderTable({
      rv$cal_tick
      list_calibrations(calibration_dir)[, c("id", "operator", "device",
                                             "channel", "meter_db")]
    })
    output$cal_status <- shiny::renderUI({
      chk <- cal_check()
      cal <- rv$cal
      if (chk$ok) {
        shiny::p(class = "ok", sprintf("Calibration OK: %s (%s, %s)", cal$id,
                                       cal$date, cal$operator))
      } else {
        shiny::p(class = "bad", paste(chk$problems, collapse = " "))
      }
    })

    shiny::observeEvent(input$to_cal, rv$screen <- "calibration")
    shiny::observeEvent(input$cal_back, rv$screen <- "setup")
    shiny::observeEvent(input$new_test, {
      rv$runs <- list_runs(output_dir)
      rv$screen <- "setup"
    })

    cal_play <- function(wave) {
      tryCatch({
        chk <- check_wave(wave)
        if (!chk$ok) stop(paste(chk$problems, collapse = " "))
        make_playback()$play(wave_to_numeric(wave)$x, wave@samp.rate,
                             wait = FALSE)
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
      })
    }
    shiny::observeEvent(input$play_cal, {
      cal_play(tuneR::readWave(calibration_wav_path(calibration_dir)))
    })
    shiny::observeEvent(input$play_tone, cal_play(make_check_tone()))

    shiny::observeEvent(input$save_cal, {
      if (!nzchar(trimws(input$operator)) || !is.numeric(input$meter_db) ||
          is.na(input$meter_db)) {
        shiny::showNotification("Enter operator and SPL meter reading.",
                                type = "error")
        return()
      }
      path <- calibration_wav_path(calibration_dir)
      cal <- create_calibration(
        path, meter_db = input$meter_db, operator = input$operator,
        device = input$device, channel = input$channel,
        sample_rate = tuneR::readWave(path, to = 1)@samp.rate,
        gain_notes = input$gain_notes)
      save_calibration(cal, calibration_dir)
      rv$cal <- cal
      rv$cal_tick <- rv$cal_tick + 1
      shiny::showNotification(paste("Calibration saved:", cal$id))
      rv$screen <- "setup"
    })

    # Checks shared by the test and the training: valid IDs, samples,
    # calibration (blocks real playback if device/channel/rate changed).
    precheck <- function(st) {
      if (!valid_id(input$subject) || !valid_id(input$condition)) {
        shiny::showNotification(
          "Participant and condition: letters, digits, '.' or '-' only.",
          type = "error")
        return(FALSE)
      }
      if (length(st$samples) == 0) {
        shiny::showNotification(
          if (isTRUE(rv$dev)) "Select at least one sample." else
            "Samples A-C not found in the samples folder.", type = "error")
        return(FALSE)
      }
      chk <- cal_check()
      if (nzchar(input$device) && !chk$ok) {
        shiny::showNotification(paste("Blocked:", paste(chk$problems, collapse = " ")),
                                type = "error", duration = 10)
        return(FALSE)
      }
      if (!nzchar(input$device)) {
        shiny::showNotification("Dry run: no sound will be played.",
                                type = "warning")
      }
      TRUE
    }

    shiny::observeEvent(input$start, {
      st <- app_settings()
      combined <- identical(st$mode, "combined")
      adaptive <- !combined && isTRUE(input$adaptive_stop)
      if (adaptive && isTRUE(input$min_trials > input$n_trials)) {
        shiny::showNotification(
          "Minimum trials cannot exceed the maximum number of trials.",
          type = "error")
        return()
      }
      if (combined) {
        ok_n <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1
        if (!ok_n(st$n_detection) || !ok_n(st$n_recognition)) {
          shiny::showNotification(
            "Enter the number of detection and recognition trials.",
            type = "error")
          return()
        }
        rel_ok <- !isTRUE(st$use_floor) ||
          (is.numeric(st$release_k) && is.numeric(st$release_n) &&
             !is.na(st$release_k) && !is.na(st$release_n) &&
             st$release_k >= 1 && st$release_k <= st$release_n)
        if (!rel_ok) {
          shiny::showNotification(
            "Release rule: k must be between 1 and N.", type = "error")
          return()
        }
        if (isTRUE(st$use_floor) &&
            (!is.numeric(st$release_step_db) || is.na(st$release_step_db) ||
             st$release_step_db < 0)) {
          shiny::showNotification(
            "The floor step after release must be >= 0 dB.", type = "error")
          return()
        }
        g <- st$detection_guess
        if (!is.numeric(g) || length(g) != 1 || is.na(g) || g < 0 || g >= 0.5) {
          shiny::showNotification(
            "The detection guess rate must be in [0, 0.5).", type = "error")
          return()
        }
        if (round(st$n_detection * st$catch_rate) < 1) {
          shiny::showNotification(
            sprintf("No catch trials: the false-alarm rate is not measured; a fixed detection guess rate of %s is used.",
                    format(g)),
            type = "message", duration = 8)
        }
      }
      if (isTRUE(ctl$active)) {
        shiny::showNotification(
          "A test is already running. Abort it first or finish it.",
          type = "error")
        return()
      }
      if (!precheck(st)) return()
      lang <- st$language
      if (combined) {
        cmb <- combined_new(
          input$subject, input$condition, st$samples,
          n_detection = st$n_detection,
          n_recognition = st$n_recognition,
          catch_rate = st$catch_rate, calibration = rv$cal,
          use_floor = isTRUE(st$use_floor),
          floor_heard = st$floor_heard,
          release_step_db = st$release_step_db,
          release_k = st$release_k, release_n = st$release_n,
          detection_guess = st$detection_guess,
          playback = make_playback(),
          stimulus_loader = .default_stimulus_loader(samples_dir),
          interleave = st$interleave, language = lang,
          extra_cols = list(developer_mode = isTRUE(rv$dev),
                            release_config = .is_release_config(st)))
        if (run_ctl_start(ctl, token, combined = cmb)) rv$screen <- "test"
        return()
      }
      s <- session_new(
        input$subject, input$condition, st$samples, task = input$task,
        engine = input$engine, n_trials = input$n_trials,
        catch_rate = input$catch_rate, calibration = rv$cal,
        interleave = st$interleave,
        language = lang,
        adaptive_stop = adaptive,
        stop_sd = if (is.null(input$stop_sd)) 2 else input$stop_sd,
        min_trials = if (is.null(input$min_trials)) NULL else input$min_trials,
        stop_reversals = if (is.null(input$stop_reversals)) 8 else input$stop_reversals,
        playback = make_playback(),
        stimulus_loader = .default_stimulus_loader(samples_dir))
      if (run_ctl_start(ctl, token, session = s)) rv$screen <- "test"
    })

    # Instruction screen shown before each part of the combined test.
    shiny::observeEvent(input$part_begin, run_ctl_begin_part(ctl))

    # Automatic steps of the run. Only the driver session executes them, so a
    # second window never processes a trial twice.
    shiny::observeEvent(ctl$ver(), {
      if (!run_ctl_is_driver(ctl, token) || ctl$phase != "next") return()
      run_ctl_advance(ctl)
      if (identical(ctl$status, "finished") && !ctl$active) {
        rv$runs <- list_runs(output_dir)
        rv$screen <- "done"
      }
    })

    # Show "Listen..." first, then play after a short pause (UI flush).
    shiny::observe({
      ctl$ver()
      if (run_ctl_is_driver(ctl, token) && ctl$phase == "listen") {
        shiny::invalidateLater(400, session)
        run_ctl_tick(ctl)
      }
    })

    # Single window: the answer buttons of this window. (In two-window mode
    # the operator window has none; answers come from the participant window.)
    shiny::observeEvent(input$resp_a, run_ctl_answer(ctl, 1))
    shiny::observeEvent(input$resp_b, run_ctl_answer(ctl, 2))

    shiny::observeEvent(input$abort, {
      lang <- ctl$session$cfg$language
      shiny::showModal(shiny::modalDialog(
        musper_text("abort_confirm", lang),
        footer = shiny::tagList(
          shiny::modalButton(musper_text("continue", lang)),
          shiny::actionButton("abort_yes", musper_text("abort", lang)))))
    })
    shiny::observeEvent(input$abort_yes, {
      shiny::removeModal()
      run_ctl_abort(ctl)
      rv$screen <- "setup"
    })

    # ---- Training (practice trials with feedback, no adaptive engine) -------
    shiny::observeEvent(input$start_training, {
      st <- app_settings()
      if (!precheck(st)) return()
      lvl <- input$training_level
      if (!is.numeric(lvl) || length(lvl) != 1 || is.na(lvl)) {
        shiny::showNotification("Enter the training gain in dB.", type = "error")
        return()
      }
      rv$training <- training_new(
        input$subject, input$condition, st$samples,
        task = if (identical(st$mode, "combined")) "combined" else input$task,
        level_db = lvl, calibration = rv$cal, playback = make_playback(),
        stimulus_loader = .default_stimulus_loader(samples_dir),
        language = st$language)
      rv$terror <- NULL
      rv$tfb <- NULL
      rv$tpart2_shown <- FALSE
      rv$tphase <- "intro"
      rv$screen <- "training"
    })
    shiny::observeEvent(input$t_start, {
      if (identical(rv$tphase, "intro")) rv$tphase <- "next"
    })
    # Transition screen between the detection and recognition examples.
    shiny::observeEvent(input$t_part2, {
      if (identical(rv$tphase, "part2")) rv$tphase <- "next"
    })
    shiny::observeEvent(rv$tphase, {
      if (rv$tphase != "next") return()
      t <- rv$training
      trial <- training_next(t)
      if (is.null(trial)) {
        training_write(t, output_dir)
        rv$tphase <- "done"
      } else if (isTRUE(trial$part_start) && trial$trial > 1L &&
                 !rv$tpart2_shown) {
        rv$tpart2_shown <- TRUE
        rv$ttrial <- trial
        rv$tphase <- "part2"
      } else {
        rv$ttrial <- trial
        rv$tticks <- 0
        rv$tphase <- "listen"
      }
    })
    shiny::observe({
      if (rv$tphase == "listen") {
        shiny::invalidateLater(400, session)
        n <- shiny::isolate(rv$tticks)
        if (n < 1) {
          rv$tticks <- n + 1
        } else {
          rv$tticks <- 0
          ok <- tryCatch({ training_play(shiny::isolate(rv$training)); TRUE },
                         error = function(e) {
                           rv$terror <- conditionMessage(e)
                           FALSE
                         })
          rv$tphase <- if (ok) "respond" else "error"
        }
      }
    })
    train_answer <- function(idx) {
      if (!identical(rv$tphase, "respond")) return()
      t <- rv$training
      rv$tfb <- training_answer(t, .musper_task_labels(rv$ttrial$task)[idx])
      rv$tphase <- "feedback"
    }
    shiny::observeEvent(input$tresp_a, train_answer(1))
    shiny::observeEvent(input$tresp_b, train_answer(2))
    shiny::observeEvent(input$t_next, {
      if (identical(rv$tphase, "feedback")) rv$tphase <- "next"
    })
    train_leave <- function() {
      rv$tphase <- "idle"
      rv$training <- NULL
      rv$screen <- "setup"
    }
    shiny::observeEvent(input$t_abort, train_leave())
    shiny::observeEvent(input$t_finish, train_leave())

    output$training_ui <- shiny::renderUI({
      t <- rv$training
      if (is.null(t)) return(NULL)
      lang <- t$cfg$language
      ph <- rv$tphase
      title <- musper_text("training", lang)
      if (ph %in% c("listen", "respond", "feedback", "error") &&
          !is.null(rv$ttrial)) {
        title <- paste(title, "-", sprintf(musper_text("training_example", lang),
                                           rv$ttrial$trial, nrow(t$plan)))
      }
      head <- shiny::div(class = "progress-line", title)
      body <- if (ph == "intro") {
        shiny::div(class = "card intro",
          shiny::p(musper_text(if (t$cfg$task == "combined")
            "training_intro_part1" else paste0("training_intro_", t$cfg$task),
            lang)),
          shiny::actionButton("t_start", musper_text("training_start", lang),
                              class = "btn-primary"))
      } else if (ph == "part2") {
        shiny::div(class = "card intro",
          shiny::p(musper_text("training_intro_part2", lang)),
          shiny::actionButton("t_part2", musper_text("part_begin", lang),
                              class = "btn-primary"))
      } else if (ph == "error") {
        shiny::div(class = "card bad",
                   paste(musper_text("playback_error", lang), rv$terror))
      } else if (ph == "respond") {
        ttask <- rv$ttrial$task
        txt <- response_button_text(ttask, lang)
        cls <- if (ttask == "detection") "big-btn long" else "big-btn"
        .response_buttons(c("tresp_a", "tresp_b"), txt, cls)
      } else if (ph == "feedback") {
        fb <- rv$tfb
        shiny::tagList(
          shiny::div(class = paste("fb", if (fb$correct) "ok" else "bad"),
                     musper_text(if (fb$correct) "training_correct" else
                       "training_incorrect", lang)),
          shiny::div(class = "fb-text", musper_text(fb$feedback, lang)),
          shiny::div(style = "text-align:center",
                     shiny::actionButton("t_next",
                                         musper_text("training_next", lang),
                                         class = "btn-primary")))
      } else if (ph == "done") {
        shiny::div(class = "card intro",
          shiny::h3(musper_text("training_done", lang)),
          shiny::p(musper_text("training_saved", lang)),
          shiny::actionButton("t_finish", musper_text("training_next", lang),
                              class = "btn-primary"))
      } else {
        shiny::div(class = "listen", musper_text("listen", lang))
      }
      shiny::tagList(head, body,
                     if (ph != "done") {
                       shiny::actionButton("t_abort", musper_text("abort", lang),
                                           class = "btn-default")
                     })
    })

    output$test_ui <- shiny::renderUI({
      run_ctl_depend(ctl)
      s <- ctl$session
      if (is.null(s)) return(NULL)
      lang <- s$cfg$language
      if (two_windows) return(.operator_monitor(ctl))
      part_label <- if (!is.null(ctl$combined)) {
        paste0(musper_text(if (s$cfg$task == "detection") "part1_short" else
          "part2_short", lang), " - ")
      } else {
        ""
      }
      if (identical(ctl$phase, "intro")) {
        return(shiny::tagList(
          shiny::div(class = "progress-line",
                     musper_text(if (s$cfg$task == "detection")
                       "part1_heading" else "part2_heading", lang)),
          shiny::div(class = "card intro",
            shiny::p(musper_text(paste0("test_intro_", s$cfg$task), lang)),
            shiny::actionButton("part_begin", musper_text("part_begin", lang),
                                class = "btn-primary")),
          shiny::actionButton("abort", musper_text("abort", lang),
                              class = "btn-default")))
      }
      pr <- session_progress(s)
      head <- shiny::div(class = "progress-line", part_label, if (pr$interleave) {
        if (pr$adaptive) {
          sprintf(musper_text("trial_open", lang), pr$overall)
        } else {
          sprintf(musper_text("trial", lang), pr$overall, pr$total)
        }
      } else if (pr$adaptive) {
        sprintf(musper_text("sample_trial_open", lang), pr$sample_idx,
                pr$n_samples, min(pr$trial, pr$n_trials))
      } else {
        sprintf(musper_text("sample_trial", lang), pr$sample_idx,
                pr$n_samples, min(pr$trial, pr$n_trials), pr$n_trials)
      })
      body <- if (ctl$phase == "error") {
        shiny::div(class = "card bad",
                   paste(musper_text("playback_error", lang), ctl$error),
                   shiny::actionButton("abort_yes",
                                       musper_text("back_setup", lang)))
      } else if (ctl$phase == "respond") {
        txt <- response_button_text(s$cfg$task, lang)
        cls <- if (s$cfg$task == "detection") "big-btn long" else "big-btn"
        .response_buttons(c("resp_a", "resp_b"), txt, cls)
      } else {
        shiny::div(class = "listen", musper_text("listen", lang))
      }
      shiny::tagList(head, body,
                     shiny::actionButton("abort", musper_text("abort", lang),
                                         class = "btn-default"))
    })

    output$done_ui <- shiny::renderUI({
      run_ctl_depend(ctl)
      lang <- if (is.null(ctl$session)) language else ctl$session$cfg$language
      shiny::div(class = "card",
        shiny::h3(musper_text("finished", lang)),
        if (!is.null(ctl$summary_det)) shiny::tagList(
          shiny::h4("Detection"), shiny::tableOutput("final_summary_det"),
          shiny::h4("Recognition")),
        shiny::tableOutput("final_summary"),
        if (length(ov <- musper_floor_overview(ctl$summary))) shiny::tagList(
          shiny::h4("Floor overview"),
          shiny::tags$ul(lapply(ov, shiny::tags$li))),
        shiny::actionButton("new_test", musper_text("new_test", lang),
                            class = "btn-primary"))
    })

    output$final_summary <- shiny::renderTable({
      run_ctl_depend(ctl)
      ctl$summary
    })
    output$final_summary_det <- shiny::renderTable({
      run_ctl_depend(ctl)
      ctl$summary_det
    })
  }

  app <- shiny::shinyApp(ui, server)
  # Kept so the generated UI can be inspected (tests, documentation).
  attr(app, "musper_ui") <- operator_ui
  app
}
