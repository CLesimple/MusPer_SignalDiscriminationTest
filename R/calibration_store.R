#' Persistent calibration records
#'
#' The system calibration (SPL meter reading anchored to the digital RMS of
#' the calibration WAV) is done **once** and stored on disk, so it does not
#' have to be repeated for every test. Each calibration is saved as a JSON file
#' (`cal_<timestamp>.json`) in the calibration directory; older records are
#' kept as history and the newest one is the active calibration. There is no
#' expiry. At every test start the active calibration is loaded and checked
#' against the current playback setup (device, channel, sample rate); the
#' calibration ID is written to every output row.
#'
#' A record contains: `id`, `date`, `operator`, `device`, `channel`,
#' `sample_rate`, `gain_notes` (e.g. RME output gain / TotalMix settings),
#' `meter_db` (SPL meter reading, dB(A)), `ref_db`, `ref_rms`, `offset_db`
#' (digital dBFS -> dB(A) offset), `wav_file` and `wav_md5`.
#'
#' @param path Path of the calibration WAV that was played.
#' @param meter_db SPL meter reading in dB(A) while the WAV was played
#'   (defaults to the nominal 65).
#' @param operator Name/initials of the person calibrating.
#' @param device ASIO device name used for playback.
#' @param channel Output channel (1-based) used for playback.
#' @param sample_rate Playback sample rate (Hz).
#' @param gain_notes Free-text notes, e.g. RME gain settings.
#' @param dir Calibration directory. Defaults to [calibration_dir()].
#' @param cal A calibration object.
#'
#' @return `create_calibration()` returns a calibration object (class
#'   `"musper_calibration"`, usable with [db_to_gain()]); `save_calibration()`
#'   returns the written file path; `load_calibration()` returns the newest
#'   calibration or `NULL`; `list_calibrations()` returns a data frame (newest
#'   first); `check_calibration()` returns a list with `ok` and `problems`.
#' @name calibration_store
NULL

#' @rdname calibration_store
#' @details `calibration_dir()` resolves to `getOption("musper.calibration_dir")`
#'   or the per-user config directory (`tools::R_user_dir()`).
#' @export
calibration_dir <- function() {
  getOption("musper.calibration_dir",
            tools::R_user_dir("MusPerDiscrimination", "config"))
}

#' @rdname calibration_store
#' @export
create_calibration <- function(path, meter_db = 65, operator = "",
                               device = "", channel = 1L,
                               sample_rate = NA_real_, gain_notes = "") {
  cal <- calibrate_from_file(path, ref_db = meter_db)
  now <- Sys.time()
  cal$id <- format(now, "cal_%Y%m%d_%H%M%S")
  cal$date <- format(now, "%Y-%m-%dT%H:%M:%S%z")
  cal$operator <- operator
  cal$device <- device
  cal$channel <- as.integer(channel)
  cal$sample_rate <- as.numeric(sample_rate)
  cal$gain_notes <- gain_notes
  cal$meter_db <- meter_db
  cal$wav_file <- basename(path)
  cal$wav_md5 <- unname(tools::md5sum(path))
  cal
}

#' @rdname calibration_store
#' @export
save_calibration <- function(cal, dir = calibration_dir()) {
  if (!inherits(cal, "musper_calibration") || is.null(cal$id)) {
    stop("`cal` must come from create_calibration().", call. = FALSE)
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  file <- file.path(dir, paste0(cal$id, ".json"))
  if (file.exists(file)) {
    stop("Calibration record already exists: ", file, call. = FALSE)
  }
  jsonlite::write_json(unclass(cal), file, auto_unbox = TRUE, pretty = TRUE,
                       digits = NA, na = "null")
  invisible(file)
}

.read_calibration <- function(file) {
  rec <- jsonlite::read_json(file, simplifyVector = TRUE)
  needed <- c("id", "offset_db", "ref_rms", "ref_db")
  if (!all(needed %in% names(rec))) {
    stop("Invalid calibration file: ", file, call. = FALSE)
  }
  if (is.null(rec$sample_rate)) rec$sample_rate <- NA_real_
  structure(rec, class = "musper_calibration")
}

.calibration_files <- function(dir) {
  files <- list.files(dir, pattern = "^cal_.*\\.json$", full.names = TRUE)
  files[order(basename(files), decreasing = TRUE)]
}

#' @rdname calibration_store
#' @export
load_calibration <- function(dir = calibration_dir()) {
  if (!dir.exists(dir)) return(NULL)
  files <- .calibration_files(dir)
  if (length(files) == 0) return(NULL)
  .read_calibration(files[1])
}

#' @rdname calibration_store
#' @export
list_calibrations <- function(dir = calibration_dir()) {
  files <- if (dir.exists(dir)) .calibration_files(dir) else character(0)
  if (length(files) == 0) {
    return(data.frame(id = character(), date = character(),
                      operator = character(), device = character(),
                      channel = integer(), sample_rate = numeric(),
                      meter_db = numeric(), offset_db = numeric(),
                      stringsAsFactors = FALSE))
  }
  rows <- lapply(files, function(f) {
    r <- .read_calibration(f)
    data.frame(id = r$id, date = r$date %||% NA_character_,
               operator = r$operator %||% "", device = r$device %||% "",
               channel = r$channel %||% NA_integer_,
               sample_rate = r$sample_rate %||% NA_real_,
               meter_db = r$meter_db %||% NA_real_, offset_db = r$offset_db,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' @rdname calibration_store
#' @param wav_path Optional path of the calibration WAV currently in use; its
#'   MD5 is compared with the stored one.
#' @details `check_calibration()` reports a problem when there is no
#'   calibration, or the device, channel or sample rate differ from the ones
#'   used for calibration (or the calibration WAV has changed). Callers should
#'   block the test (or ask the operator to recalibrate) when `ok` is `FALSE`.
#' @export
check_calibration <- function(cal, device = NULL, channel = NULL,
                              sample_rate = NULL, wav_path = NULL) {
  if (is.null(cal)) {
    return(list(ok = FALSE, problems = "No calibration found. Calibrate first."))
  }
  problems <- character(0)
  if (!is.null(device) && nzchar(cal$device %||% "") &&
      !identical(as.character(device), cal$device)) {
    problems <- c(problems, sprintf("Device changed (calibrated: '%s', now: '%s').",
                                    cal$device, device))
  }
  if (!is.null(channel) && !is.na(cal$channel %||% NA) &&
      as.integer(channel) != as.integer(cal$channel)) {
    problems <- c(problems, sprintf("Channel changed (calibrated: %d, now: %d).",
                                    as.integer(cal$channel), as.integer(channel)))
  }
  if (!is.null(sample_rate) && !is.na(cal$sample_rate %||% NA) &&
      as.numeric(sample_rate) != as.numeric(cal$sample_rate)) {
    problems <- c(problems, sprintf("Sample rate changed (calibrated: %g Hz, now: %g Hz).",
                                    cal$sample_rate, sample_rate))
  }
  if (!is.null(wav_path) && file.exists(wav_path) && !is.null(cal$wav_md5) &&
      !identical(unname(tools::md5sum(wav_path)), cal$wav_md5)) {
    problems <- c(problems, "Calibration WAV differs from the one calibrated with.")
  }
  list(ok = length(problems) == 0, problems = problems)
}
