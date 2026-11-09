#' Generate the calibration signal
#'
#' Creates the noise used to calibrate the playback chain with an external SPL
#' meter. The noise has the **long-term spectrum of the music samples** (so the
#' dB(A) reading is representative of the test stimuli) and a fixed, known
#' digital RMS (`rms_dbfs`). When no sample WAVs are found a pink (1/f)
#' spectrum is used.
#'
#' Play the file, adjust the RME output gain until the SPL meter reads 65 dB(A)
#' and enter the reading in the calibration dialog / [create_calibration()].
#'
#' @param samples_dir Directory with `<id>/<id>_loud.wav` and `_soft.wav` files
#'   used to derive the long-term spectrum. Defaults to the installed samples.
#' @param duration Duration in seconds. Defaults to 30.
#' @param samp_rate Sample rate in Hz. Defaults to 44100.
#' @param rms_dbfs Digital RMS in dBFS. Defaults to -20 (leaves headroom for
#'   noise crest factor and for the loud music parts).
#' @param output Optional output path (mono 16-bit WAV). If `NULL` the
#'   [tuneR::Wave] is returned.
#' @param seed Integer seed for the random phases. Defaults to 1 so the signal
#'   is reproducible.
#'
#' @return A [tuneR::Wave] (or the output path, invisibly, if `output` is set).
#' @examples
#' w <- make_calibration_signal(samples_dir = tempdir(), duration = 1)
#' length(w@left)
#' @export
make_calibration_signal <- function(samples_dir = NULL, duration = 30,
                                    samp_rate = 44100, rms_dbfs = -20,
                                    output = NULL, seed = 1) {
  if (is.null(samples_dir)) {
    samples_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  n <- round(duration * samp_rate)
  fk <- (0:(n %/% 2)) * samp_rate / n

  ref <- .long_term_spectrum(samples_dir)
  power <- if (is.null(ref)) {
    1 / pmax(fk, 20)
  } else {
    stats::approx(ref$freq, ref$power, xout = fk, rule = 2)$y
  }
  mag <- sqrt(power)
  mag[1] <- 0

  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  }
  set.seed(seed)
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  half <- length(fk)
  phase <- stats::runif(half, 0, 2 * pi)
  spec_half <- mag * exp(1i * phase)
  if (n %% 2 == 0) spec_half[half] <- Re(spec_half[half])
  idx <- if (n %% 2 == 0) (half - 1):2 else half:2
  full <- c(spec_half, Conj(spec_half[idx]))
  x <- Re(stats::fft(full, inverse = TRUE))

  x <- x / .rms(x) * 10^(rms_dbfs / 20)
  .wave_from_numeric(x, samp_rate, output)
}

#' @rdname make_calibration_signal
#' @param freq Tone frequency (Hz) for `make_check_tone()`.
#' @export
make_check_tone <- function(freq = 1000, duration = 10, samp_rate = 44100,
                            rms_dbfs = -20, output = NULL) {
  t <- (seq_len(round(duration * samp_rate)) - 1) / samp_rate
  x <- sin(2 * pi * freq * t)
  x <- x / .rms(x) * 10^(rms_dbfs / 20)
  .wave_from_numeric(x, samp_rate, output)
}

.wave_from_numeric <- function(x, samp_rate, output = NULL) {
  if (max(abs(x)) >= 1) {
    stop("Calibration signal would clip; lower `rms_dbfs`.", call. = FALSE)
  }
  w <- tuneR::Wave(left = as.integer(round(x * (2^15 - 1))),
                   samp.rate = samp_rate, bit = 16)
  if (is.null(output)) return(w)
  tuneR::writeWave(w, output)
  invisible(output)
}

# Average power spectrum (Hann frames) across all loud/soft sample WAVs.
.long_term_spectrum <- function(samples_dir, frame = 8192) {
  if (!nzchar(samples_dir) || !dir.exists(samples_dir)) return(NULL)
  files <- list.files(samples_dir, pattern = "_(loud|soft)\\.wav$",
                      recursive = TRUE, full.names = TRUE)
  total <- NULL
  count <- 0
  sr <- NULL
  win <- 0.5 - 0.5 * cos(2 * pi * (0:(frame - 1)) / frame)
  for (f in files) {
    w <- tryCatch(wave_to_numeric(tuneR::readWave(f)), error = function(e) NULL)
    if (is.null(w) || length(w$x) < frame) next
    if (is.null(sr)) sr <- w$sr
    if (w$sr != sr) next
    starts <- seq(1, length(w$x) - frame + 1, by = frame / 2)
    for (s0 in starts) {
      seg <- w$x[s0:(s0 + frame - 1)] * win
      p <- Mod(stats::fft(seg))[1:(frame / 2 + 1)]^2
      total <- if (is.null(total)) p else total + p
      count <- count + 1
    }
  }
  if (count == 0) return(NULL)
  list(freq = (0:(frame / 2)) * sr / frame, power = total / count + 1e-12)
}

#' Check a WAV against the playback requirements
#'
#' Software self-check for calibration/stimulus files: mono, expected sample
#' rate and bit depth, and no clipping.
#'
#' @param wave A [tuneR::Wave].
#' @param samp_rate Expected sample rate (Hz) or `NULL`.
#' @param bit Expected bit depth or `NULL`.
#' @return A list with `ok` (logical) and `problems` (character).
#' @export
check_wave <- function(wave, samp_rate = NULL, bit = NULL) {
  problems <- character(0)
  if (isTRUE(wave@stereo)) problems <- c(problems, "File is not mono.")
  if (!is.null(samp_rate) && wave@samp.rate != samp_rate) {
    problems <- c(problems, sprintf("Sample rate is %d Hz, expected %g Hz.",
                                    wave@samp.rate, samp_rate))
  }
  if (!is.null(bit) && wave@bit != bit) {
    problems <- c(problems, sprintf("Bit depth is %d, expected %d.",
                                    wave@bit, as.integer(bit)))
  }
  x <- wave_to_numeric(if (isTRUE(wave@stereo)) tuneR::mono(wave) else wave)$x
  if (max(abs(x)) >= 0.999) problems <- c(problems, "Signal is clipping.")
  list(ok = length(problems) == 0, problems = problems)
}

#' Path of the calibration WAV in use
#'
#' Returns the installed `calibration_65dBA.wav` if it is a valid file;
#' otherwise generates it once into `dir` with [make_calibration_signal()] and
#' reuses it afterwards (so its hash stays stable between sessions).
#'
#' @param dir Directory for the generated file. Defaults to
#'   [calibration_dir()].
#' @return The file path.
#' @export
calibration_wav_path <- function(dir = calibration_dir()) {
  pkg <- system.file("extdata", "calibration", "calibration_65dBA.wav",
                     package = "MusPerDiscrimination")
  if (nzchar(pkg) && .valid_wav(pkg)) return(pkg)
  path <- file.path(dir, "calibration_65dBA.wav")
  if (!file.exists(path) || !.valid_wav(path)) {
    if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
    make_calibration_signal(output = path)
  }
  path
}

.valid_wav <- function(path) {
  isTRUE(file.size(path) > 44) &&
    !inherits(try(tuneR::readWave(path, to = 1), silent = TRUE), "try-error")
}
