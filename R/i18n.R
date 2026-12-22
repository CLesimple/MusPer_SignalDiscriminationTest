#' Languages and participant-facing texts
#'
#' The test screen (prompt, response buttons, progress line, abort dialog and
#' the finished screen) can be shown in English (`"en"`, default) or German
#' (`"de"`). Only the **displayed text** changes: the response labels stored in
#' the output files stay canonical (`music`/`noise`, `yes`/`no`) so analyses do
#' not depend on the language. The chosen language is written to the `language`
#' column of the history and summary files.
#'
#' @param language `"en"` or `"de"`.
#' @param key Text key, e.g. `"listen"`, `"music"`, `"noise"`, `"yes"`, `"no"`.
#' @param task `"recognition"` or `"detection"`.
#' @return `musper_languages()`: named character vector (code = display name).
#'   `musper_text()`: a character string. `response_button_text()`: the text of
#'   the two response buttons (first = `music`/`yes`, second = `noise`/`no`).
#' @examples
#' musper_languages()
#' musper_text("listen", "de")
#' response_button_text("recognition", "de")
#' @name musper_language
#' @export
musper_languages <- function() {
  c(en = "English", de = "Deutsch")
}

.musper_texts <- list(
  en = list(
    listen = "Listen...",
    music = "MUSIC", noise = "NOISE",
    yes = "YES\nheard it", no = "NO\nnothing",
    trial = "Trial %d of %d",
    trial_open = "Trial %d",
    sample_trial = "Sample %d of %d - trial %d of %d",
    sample_trial_open = "Sample %d of %d - trial %d",
    abort = "Abort",
    abort_confirm = paste("Abort the test? Results so far are saved as",
                          "partial files."),
    continue = "Continue",
    back_setup = "Back to setup",
    playback_error = "Playback error:",
    finished = "Test finished",
    new_test = "New test",
    wait_start = "Please wait. The test has not started yet.",
    finished_thanks = "Thank you!",
    training = "Training",
    training_intro_recognition = paste(
      "You will hear a loud sound followed by a soft sound.",
      "The soft sound is either music or noise.",
      "Press MUSIC or NOISE, depending on what you heard.",
      "This is a short practice. After each trial you will be told whether",
      "your answer was correct."),
    training_intro_detection = paste(
      "You will hear a loud sound. Sometimes it is followed by a soft piece",
      "of music, sometimes by silence.",
      "Press YES if you heard the soft part, otherwise press NO.",
      "If you are guessing, or if you are not sure whether there is a soft",
      "sound, please answer NO (nothing / silence).",
      "This is a short practice. After each trial you will be told whether",
      "your answer was correct."),
    part1_heading = "Part 1 of 2: Is there a soft sound?",
    part2_heading = "Part 2 of 2: Music or noise?",
    test_intro_detection = paste(
      "You will hear a loud sound. Sometimes it is followed by a very soft",
      "piece of music, sometimes by silence.",
      "Press YES if you heard the soft part, otherwise press NO.",
      "If you are guessing, or if you are not sure whether there is a soft",
      "sound, please answer NO (nothing / silence)."),
    test_intro_recognition = paste(
      "You will hear a loud sound followed by a soft sound.",
      "The soft sound is either music or noise.",
      "Press MUSIC or NOISE, depending on what you heard.",
      "Please always give an answer, even if you are not sure."),
    part_begin = "Start",
    part1_short = "Part 1 of 2: soft sound?",
    part2_short = "Part 2 of 2: music or noise?",
    training_start = "Start training",
    training_example = "Practice trial %d of %d",
    training_correct = "Correct!",
    training_incorrect = "Not correct",
    training_fb_music = "That was music.",
    training_fb_noise = "That was noise.",
    training_fb_cue = "There was a soft part.",
    training_fb_nocue = "There was no soft part.",
    training_next = "Next",
    training_done = "Training finished",
    training_saved = "Training finished. Press the button to continue.",
    rel_title = "Test settings (fixed in release mode)",
    rel_mode = paste("Mode: detection, then recognition (music or noise) with",
                     "a prior from the detection result"),
    rel_samples = "Samples: %s (interleaved)",
    rel_samples_seq = "Samples: %s (one after the other)",
    rel_items = "Items per sample: detection %d, recognition %d (total %d)",
    rel_catch_none = "Catch trials: none",
    rel_catch = "Catch trials: %d %% of the detection items",
    rel_guess = "Guess rate of the detection part: %s (fixed, not measured)",
    rel_guess_est = "Guess rate of the detection part: estimated from catch trials",
    rel_floor = paste("Floor: recognition starts at the level where the soft",
                      "part is heard %d %% of the time; lowered by %s dB if %d",
                      "of the first %d items of a sample are correct"),
    rel_floor_off = "Floor: off (prior only)"
  ),
  de = list(
    listen = "Zuh\u00f6ren",
    music = "Musik", noise = "Rauschen",
    yes = "Ja, ich habe es geh\u00f6rt",
    no = "Nein, nichts zu h\u00f6ren",
    trial = "Durchgang %d von %d",
    trial_open = "Durchgang %d",
    sample_trial = "Beispiel %d von %d - Durchgang %d von %d",
    sample_trial_open = "Beispiel %d von %d - Durchgang %d",
    abort = "Abbrechen",
    abort_confirm = paste("Test abbrechen? Bisherige Ergebnisse werden als",
                          "Teildateien gespeichert."),
    continue = "Fortsetzen",
    back_setup = "Zur\u00fcck zum Setup",
    playback_error = "Wiedergabefehler:",
    finished = "Test beendet",
    new_test = "Neuer Test",
    wait_start = "Bitte warten. Der Test hat noch nicht begonnen.",
    finished_thanks = "Vielen Dank!",
    training = "Training",
    training_intro_recognition = paste(
      "Sie h\u00f6ren zuerst einen lauten Klang und danach einen leisen.",
      "Der leise Klang ist entweder Musik oder Rauschen.",
      "Dr\u00fccken Sie Musik oder Rauschen, je nachdem, was Sie geh\u00f6rt",
      "haben. Dies ist eine kurze \u00dcbung. Nach jedem Durchgang erfahren",
      "Sie, ob Ihre Antwort richtig war."),
    training_intro_detection = paste(
      "Sie h\u00f6ren einen lauten Klang. Manchmal folgt darauf ein leises",
      "St\u00fcck Musik, manchmal Stille.",
      "Dr\u00fccken Sie Ja, wenn Sie den leisen Teil geh\u00f6rt haben,",
      "sonst Nein. Wenn Sie raten oder nicht sicher sind, ob ein leiser",
      "Klang zu h\u00f6ren war, antworten Sie bitte mit Nein (nichts zu",
      "h\u00f6ren / Stille).",
      "Dies ist eine kurze \u00dcbung. Nach jedem Durchgang",
      "erfahren Sie, ob Ihre Antwort richtig war."),
    part1_heading = "Teil 1 von 2: Ist ein leiser Klang zu h\u00f6ren?",
    part2_heading = "Teil 2 von 2: Musik oder Rauschen?",
    test_intro_detection = paste(
      "Sie h\u00f6ren einen lauten Klang. Manchmal folgt darauf ein sehr",
      "leises St\u00fcck Musik, manchmal Stille.",
      "Dr\u00fccken Sie Ja, wenn Sie den leisen Teil geh\u00f6rt haben,",
      "sonst Nein. Wenn Sie raten oder nicht sicher sind, ob ein leiser",
      "Klang zu h\u00f6ren war, antworten Sie bitte mit Nein (nichts zu",
      "h\u00f6ren / Stille)."),
    test_intro_recognition = paste(
      "Sie h\u00f6ren zuerst einen lauten Klang und danach einen leisen.",
      "Der leise Klang ist entweder Musik oder Rauschen.",
      "Dr\u00fccken Sie Musik oder Rauschen, je nachdem, was Sie geh\u00f6rt",
      "haben. Bitte antworten Sie immer, auch wenn Sie unsicher sind."),
    part_begin = "Start",
    part1_short = "Teil 1 von 2: leiser Klang?",
    part2_short = "Teil 2 von 2: Musik oder Rauschen?",
    training_start = "Training starten",
    training_example = "\u00dcbungsdurchgang %d von %d",
    training_correct = "Richtig!",
    training_incorrect = "Leider falsch",
    training_fb_music = "Das war Musik.",
    training_fb_noise = "Das war Rauschen.",
    training_fb_cue = "Es gab einen leisen Teil.",
    training_fb_nocue = "Es gab keinen leisen Teil.",
    training_next = "Weiter",
    training_done = "Training beendet",
    training_saved = "Training beendet. Dr\u00fccken Sie die Taste zum Fortfahren.",
    rel_title = "Testeinstellungen (im Release-Modus fest)",
    rel_mode = paste("Modus: erst Detektion, dann Erkennung (Musik oder",
                     "Rauschen) mit Prior aus dem Detektionsergebnis"),
    rel_samples = "Beispiele: %s (gemischt)",
    rel_samples_seq = "Beispiele: %s (nacheinander)",
    rel_items = "Durchg\u00e4nge pro Beispiel: Detektion %d, Erkennung %d (gesamt %d)",
    rel_catch_none = "Catch-Trials: keine",
    rel_catch = "Catch-Trials: %d %% der Detektionsdurchg\u00e4nge",
    rel_guess = "Ratewahrscheinlichkeit der Detektion: %s (fest, nicht gemessen)",
    rel_guess_est = "Ratewahrscheinlichkeit der Detektion: aus Catch-Trials gesch\u00e4tzt",
    rel_floor = paste("Untergrenze: Erkennung beginnt bei dem Pegel, bei dem",
                      "der leise Teil zu %d %% geh\u00f6rt wird; um %s dB gesenkt,",
                      "wenn %d der ersten %d Durchg\u00e4nge eines Beispiels",
                      "richtig sind"),
    rel_floor_off = "Untergrenze: aus (nur Prior)"
  )
)

# Combined-mode training intros: part heading followed by the task intro.
for (.l in names(.musper_texts)) {
  .musper_texts[[.l]]$training_intro_part1 <- paste(
    .musper_texts[[.l]]$part1_heading,
    .musper_texts[[.l]]$training_intro_detection)
  .musper_texts[[.l]]$training_intro_part2 <- paste(
    .musper_texts[[.l]]$part2_heading,
    .musper_texts[[.l]]$training_intro_recognition)
}
rm(.l)

.check_language <- function(language) {
  if (!is.character(language) || length(language) != 1 ||
      !language %in% names(.musper_texts)) {
    stop("`language` must be one of: ",
         paste(names(.musper_texts), collapse = ", "), call. = FALSE)
  }
  language
}

#' @rdname musper_language
#' @export
musper_text <- function(key, language = "en") {
  language <- .check_language(language)
  txt <- .musper_texts[[language]][[key]]
  if (is.null(txt)) stop("Unknown text key: ", key, call. = FALSE)
  txt
}

#' @rdname musper_language
#' @export
response_button_text <- function(task = c("recognition", "detection"),
                                 language = "en") {
  task <- match.arg(task)
  keys <- if (task == "detection") c("yes", "no") else c("music", "noise")
  vapply(keys, musper_text, character(1), language = language,
         USE.NAMES = FALSE)
}
