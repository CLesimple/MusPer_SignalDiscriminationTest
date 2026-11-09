#' Audio playback backends
#'
#' `new_playback()` creates a playback object used by [run_test()] and the
#' Shiny app. Sounds are **mono** and are sent to one chosen output channel.
#'
#' Backends:
#' \describe{
#'   \item{`"asio"`}{Plays through an ASIO device (e.g. RME) using the Python
#'     helper `inst/python/asio_play.py` (PortAudio via the `sounddevice`
#'     package, which exposes ASIO on Windows). Requires Python with
#'     `pip install sounddevice numpy`. The trial signal is written as raw
#'     float32 so low levels keep full resolution, and is played gaplessly in
#'     a single call, at unity digital gain (the physical level is set once
#'     with the RME output gain during calibration).}
#'   \item{`"null"`}{Plays nothing and only logs the signals (dry runs and
#'     tests). `playback$log()` returns the logged signals.}
#' }
#'
#' @param backend `"asio"` or `"null"`.
#' @param device ASIO device name (substring match) or index. See
#'   [list_audio_devices()].
#' @param channel Output channel, 1-based. Defaults to 1.
#' @param python Python executable. Defaults to
#'   `getOption("musper.python", "python")`.
#' @param sample_rate Optional sample rate the setup is used at (stored in the
#'   object; the playback itself uses the rate of each signal).
#'
#' @return A list of class `"musper_playback"` with functions
#'   `play(x, sr, wait = TRUE)` and `log()`, and fields `backend`, `device`,
#'   `channel`, `sample_rate`.
#' @export
new_playback <- function(backend = c("null", "asio"), device = "",
                         channel = 1L, python = NULL, sample_rate = NA_real_) {
  backend <- match.arg(backend)
  channel <- as.integer(channel)
  if (is.na(channel) || channel < 1) {
    stop("`channel` must be a positive integer.", call. = FALSE)
  }
  logged <- list()

  play <- function(x, sr, wait = TRUE) {
    if (!is.numeric(x) || length(x) == 0) {
      stop("Signal must be a non-empty mono numeric vector.", call. = FALSE)
    }
    if (max(abs(x)) > 1) {
      stop("Signal would clip (peak > 1). Lower the level.", call. = FALSE)
    }
    if (backend == "null") {
      logged[[length(logged) + 1L]] <<- list(x = x, sr = sr)
      return(invisible(TRUE))
    }
    tmp <- tempfile(fileext = ".f32")
    on.exit(if (wait) unlink(tmp), add = TRUE)
    con <- file(tmp, "wb")
    writeBin(as.numeric(x), con, size = 4)
    close(con)
    args <- c(shQuote(.asio_script()), "play", "--raw", shQuote(tmp),
              "--rate", format(sr, scientific = FALSE),
              "--device", shQuote(device), "--channel", channel)
    status <- system2(.musper_python(python), args, wait = wait)
    if (wait && !identical(status, 0L)) {
      stop("ASIO playback failed (exit code ", status, ").", call. = FALSE)
    }
    invisible(TRUE)
  }

  structure(
    list(play = play, log = function() logged, backend = backend,
         device = device, channel = channel, sample_rate = sample_rate,
         python = python),
    class = "musper_playback"
  )
}

.musper_python <- function(python = NULL) {
  if (!is.null(python)) return(python)
  getOption("musper.python", "python")
}

.asio_script <- function() {
  path <- system.file("python", "asio_play.py", package = "MusPerDiscrimination")
  if (!nzchar(path)) stop("asio_play.py not found in the package.", call. = FALSE)
  path
}

#' List audio output devices
#'
#' Lists devices visible to PortAudio (via the Python helper), flagging ASIO
#' host APIs.
#'
#' @param python Python executable.
#' @return A data frame with `index`, `name`, `hostapi`, `max_output_channels`,
#'   `default_samplerate` and `asio` (logical). Empty if Python/sounddevice is
#'   unavailable (a warning is given).
#' @export
list_audio_devices <- function(python = NULL) {
  empty <- data.frame(index = integer(), name = character(),
                      hostapi = character(), max_output_channels = integer(),
                      default_samplerate = numeric(), asio = logical(),
                      stringsAsFactors = FALSE)
  out <- tryCatch(
    suppressWarnings(system2(.musper_python(python),
                             c(shQuote(.asio_script()), "list"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) NULL
  )
  if (is.null(out) || !is.null(attr(out, "status"))) {
    warning("Could not list audio devices. Is Python with `sounddevice` ",
            "installed?", call. = FALSE)
    return(empty)
  }
  parse_audio_devices(out)
}

#' @rdname list_audio_devices
#' @param lines JSON lines produced by `asio_play.py list`.
#' @export
parse_audio_devices <- function(lines) {
  df <- jsonlite::fromJSON(paste(lines, collapse = ""))
  if (length(df) == 0) {
    return(list_audio_devices_empty())
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$asio <- grepl("ASIO", df$hostapi, ignore.case = TRUE)
  df[df$max_output_channels > 0, , drop = FALSE]
}

list_audio_devices_empty <- function() {
  data.frame(index = integer(), name = character(), hostapi = character(),
             max_output_channels = integer(), default_samplerate = numeric(),
             asio = logical(), stringsAsFactors = FALSE)
}

#' Playback self-check
#'
#' Plays the 1 kHz check tone on the chosen channel so the operator can verify
#' routing and level on the SPL meter, after verifying the signal in software
#' (mono, sample rate, no clipping). Returns the software checks.
#'
#' @param playback A [new_playback()] object.
#' @param samp_rate Sample rate. Defaults to 44100.
#' @param play If `FALSE`, only the software checks are done.
#' @return A list with `ok` and `problems` (see [check_wave()]).
#' @export
playback_self_check <- function(playback, samp_rate = 44100, play = TRUE) {
  tone <- make_check_tone(samp_rate = samp_rate, duration = 3)
  res <- check_wave(tone, samp_rate = samp_rate, bit = 16)
  if (!is.na(playback$sample_rate) && playback$sample_rate != samp_rate) {
    res$problems <- c(res$problems, "Playback sample rate mismatch.")
    res$ok <- FALSE
  }
  if (res$ok && play) {
    playback$play(wave_to_numeric(tone)$x, samp_rate)
  }
  res
}
