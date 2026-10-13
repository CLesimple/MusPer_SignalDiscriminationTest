#' Calibrate playback level from a reference WAV file
#'
#' Anchors the digital RMS level of a calibration recording to a known
#' sound-pressure level (SPL). This is a one-time system calibration: the
#' calibration file is played back, an external SPL meter is used to set the
#' physical level (e.g. 65 dB(A)), and the playback settings are then kept
#' fixed for the test. No A-weighting is applied in software; the dB(A)
#' reference is supplied by the external meter.
#'
#' The mapping uses the standard relationship `level_db = 20 * log10(RMS)` so
#' that, once anchored, any digital RMS can be expressed in dB SPL and any
#' desired dB SPL can be converted to the linear gain required to achieve it.
#'
#' @param path Path to the calibration WAV file (read with [tuneR::readWave()]).
#' @param ref_db Numeric SPL (dB) that the calibration file corresponds to when
#'   the external meter is correctly set. Defaults to 65.
#'
#' @return A calibration object: a list of class `"musper_calibration"` with
#'   elements `ref_db`, `ref_rms` (digital RMS of the calibration file) and
#'   `offset_db` (the constant that converts digital dBFS to dB SPL, i.e.
#'   `ref_db - 20*log10(ref_rms)`).
#'
#' @examples
#' \dontrun{
#' cal <- calibrate_from_file(
#'   system.file("extdata", "calibration", "calibration_65dBA.wav",
#'               package = "MusPerDiscrimination"),
#'   ref_db = 65
#' )
#' db_to_gain(55, cal)   # linear gain to present a 55 dB SPL soft part
#' }
#'
#' @seealso [db_to_gain()]
#' @export
calibrate_from_file <- function(path, ref_db = 65) {
  if (!file.exists(path)) {
    stop("Calibration file not found: ", path, call. = FALSE)
  }
  wav <- tuneR::readWave(path)
  x <- wav@left
  # Normalise integer PCM samples to the [-1, 1) range using the bit depth.
  if (wav@bit > 0) {
    x <- x / (2^(wav@bit - 1))
  }
  ref_rms <- sqrt(mean(x^2))
  if (!is.finite(ref_rms) || ref_rms <= 0) {
    stop("Calibration file has zero or invalid RMS.", call. = FALSE)
  }
  # offset_db maps digital dBFS (20*log10(rms)) onto dB SPL.
  offset_db <- ref_db - 20 * log10(ref_rms)
  structure(
    list(ref_db = ref_db, ref_rms = ref_rms, offset_db = offset_db),
    class = "musper_calibration"
  )
}

#' Convert a desired SPL (dB) to a linear gain factor
#'
#' Given a calibration object from [calibrate_from_file()], returns the linear
#' multiplier that, applied to a signal whose digital RMS equals the calibration
#' file's RMS, yields the requested SPL. If no calibration is supplied, the
#' value is interpreted as a relative level in dB and converted directly
#' (`10^(db/20)`), which is useful for the simulated/dry-run path.
#'
#' @param db Desired level in dB (SPL if `calibration` is supplied, otherwise
#'   relative dB).
#' @param calibration Optional calibration object from [calibrate_from_file()].
#'
#' @return A numeric linear gain factor.
#'
#' @examples
#' db_to_gain(-6)            # relative: ~0.5
#' db_to_gain(0)             # relative: 1
#'
#' @seealso [calibrate_from_file()]
#' @export
db_to_gain <- function(db, calibration = NULL) {
  if (is.null(calibration)) {
    return(10^(db / 20))
  }
  if (!inherits(calibration, "musper_calibration")) {
    stop("`calibration` must be a musper_calibration object.", call. = FALSE)
  }
  # Target digital dBFS that corresponds to the requested SPL.
  target_dbfs <- db - calibration$offset_db
  target_rms <- 10^(target_dbfs / 20)
  target_rms / calibration$ref_rms
}
