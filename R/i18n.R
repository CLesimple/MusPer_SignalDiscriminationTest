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
    new_test = "New test"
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
    new_test = "Neuer Test"
  )
)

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
