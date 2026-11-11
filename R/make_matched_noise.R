#' Generate spectrum- and envelope-matched noise by noise vocoding
#'
#' Builds a noise signal that shares the input's long-term spectrum and
#' temporal envelope, leaving fine structure / harmonicity as the only cue that
#' distinguishes it from the original music. This is the matched "noise"
#' stimulus for the single-interval music-vs-noise discrimination task.
#'
#' Algorithm (channel / noise vocoder):
#' \enumerate{
#'   \item Split the signal into `n_bands` band-pass bands spaced on an ERB
#'     scale across `freq_range` (default 64-10000 Hz).
#'   \item In each band, extract the temporal envelope via the Hilbert magnitude
#'     and low-pass smooth it at `env_cutoff` Hz.
#'   \item Band-pass white noise with the same band filter and multiply it by
#'     that band's envelope.
#'   \item Sum the bands and normalise (optionally RMS-matching the input).
#' }
#'
#' Filtering is implemented in the frequency domain (FFT) so the package needs
#' no additional DSP dependency beyond base R and \pkg{tuneR}.
#'
#' @param input A file path to a WAV, a [tuneR::Wave] object, or a numeric
#'   vector (mono samples). When `input` is a numeric vector, `samp_rate` must
#'   be supplied.
#' @param output Optional output WAV path. If supplied, the result is written
#'   with [tuneR::writeWave()] and the path is returned invisibly; otherwise the
#'   matched-noise object is returned.
#' @param n_bands Number of vocoder bands. Defaults to 16.
#' @param freq_range Length-2 numeric lower/upper band-edge in Hz. Defaults to
#'   `c(64, 10000)`. The upper edge is capped just below the Nyquist frequency.
#' @param env_cutoff Envelope low-pass cutoff in Hz. Defaults to 50.
#' @param samp_rate Sample rate (Hz), required only when `input` is a numeric
#'   vector.
#' @param rms_match If `TRUE` (default) the output RMS is matched to the input.
#' @param seed Optional integer seed for the noise carrier (reproducibility).
#'
#' @return If `output` is `NULL`, a [tuneR::Wave] object when `input` was a
#'   file path or Wave, or a numeric vector when `input` was numeric;
#'   otherwise the output path (invisibly).
#'
#' @examples
#' sr <- 16000
#' t  <- seq_len(sr) / sr
#' tone <- 0.3 * sin(2 * pi * 220 * t)          # 220 Hz tone, 1 s
#' noise <- make_matched_noise(tone, samp_rate = sr, seed = 1)
#' length(noise)                                 # same length as input
#'
#' @seealso [make_all_matched_noise()]
#' @export
make_matched_noise <- function(input, output = NULL, n_bands = 16,
                               freq_range = c(64, 10000), env_cutoff = 50,
                               samp_rate = NULL, rms_match = TRUE,
                               seed = NULL) {
  # --- Resolve input to a numeric vector + sample rate -----------------------
  bit <- 16
  if (is.character(input)) {
    wav <- tuneR::readWave(input)
    x <- wav@left
    samp_rate <- wav@samp.rate
    bit <- wav@bit
    if (bit > 0) x <- x / (2^(bit - 1))
  } else if (inherits(input, "Wave")) {
    x <- input@left
    samp_rate <- input@samp.rate
    bit <- input@bit
    if (bit > 0) x <- x / (2^(bit - 1))
  } else if (is.numeric(input)) {
    if (is.null(samp_rate)) {
      stop("`samp_rate` must be supplied when `input` is numeric.",
           call. = FALSE)
    }
    x <- input
  } else {
    stop("`input` must be a file path, Wave object, or numeric vector.",
         call. = FALSE)
  }

  if (!is.null(seed)) set.seed(seed)

  n <- length(x)
  nyq <- samp_rate / 2
  hi <- min(freq_range[2], nyq * 0.999)
  lo <- max(freq_range[1], 1)

  # --- ERB-spaced band edges -------------------------------------------------
  # Glasberg & Moore (1990) ERB-rate scale.
  hz_to_erb <- function(f) 21.4 * log10(4.37 * f / 1000 + 1)
  erb_to_hz <- function(e) (10^(e / 21.4) - 1) / 4.37 * 1000
  edges <- erb_to_hz(seq(hz_to_erb(lo), hz_to_erb(hi), length.out = n_bands + 1))

  # --- FFT machinery ---------------------------------------------------------
  X <- stats::fft(x)
  freqs <- (seq_len(n) - 1) / n * samp_rate
  # Map each FFT bin to its (folded) analysis frequency in [0, nyq].
  f_fold <- pmin(freqs, samp_rate - freqs)

  # Pre-compute an independent white-noise spectrum (shared carrier source).
  noise <- stats::rnorm(n)
  N <- stats::fft(noise)

  # Analytic-signal helper for Hilbert envelope (base-R FFT implementation).
  hilbert_env <- function(sig) {
    m <- length(sig)
    S <- stats::fft(sig)
    h <- numeric(m)
    if (m %% 2 == 0) {
      h[1] <- 1; h[m / 2 + 1] <- 1
      h[2:(m / 2)] <- 2
    } else {
      h[1] <- 1
      h[2:((m + 1) / 2)] <- 2
    }
    analytic <- stats::fft(S * h, inverse = TRUE) / m
    Mod(analytic)
  }

  # Simple one-pole-style envelope smoothing via FFT low-pass.
  lowpass <- function(sig, cutoff) {
    S <- stats::fft(sig)
    keep <- f_fold <= cutoff
    Re(stats::fft(S * keep, inverse = TRUE) / length(sig))
  }

  out <- numeric(n)
  for (b in seq_len(n_bands)) {
    f1 <- edges[b]
    f2 <- edges[b + 1]
    band_mask <- (f_fold >= f1) & (f_fold < f2)

    # Band-limited music -> envelope.
    band_sig <- Re(stats::fft(X * band_mask, inverse = TRUE) / n)
    env <- hilbert_env(band_sig)
    env <- lowpass(env, env_cutoff)
    env[env < 0] <- 0

    # Band-limited noise carrier -> apply envelope.
    band_noise <- Re(stats::fft(N * band_mask, inverse = TRUE) / n)
    out <- out + env * band_noise
  }

  # --- Normalise / RMS-match -------------------------------------------------
  if (rms_match) {
    in_rms <- sqrt(mean(x^2))
    out_rms <- sqrt(mean(out^2))
    if (out_rms > 0) out <- out * (in_rms / out_rms)
  }
  peak <- max(abs(out))
  if (peak >= 1) out <- out / peak * 0.999  # guard against clipping

  # --- Return / write --------------------------------------------------------
  numeric_input <- is.numeric(input) && !inherits(input, "Wave")
  if (is.null(output)) {
    if (!numeric_input) {
      wobj <- tuneR::Wave(
        left = round(out * (2^(bit - 1) - 1)),
        samp.rate = samp_rate, bit = bit
      )
      return(wobj)
    }
    return(out)
  }

  wobj <- tuneR::Wave(
    left = round(out * (2^(bit - 1) - 1)),
    samp.rate = samp_rate, bit = bit
  )
  tuneR::writeWave(wobj, filename = output)
  invisible(output)
}

#' Generate matched noise for every sample folder
#'
#' Walks a samples directory laid out as `<samples_dir>/<id>/<id>_soft.wav` and
#' writes a matched-noise file `<id>_noise.wav` next to each soft file using
#' [make_matched_noise()].
#'
#' @param samples_dir Directory containing one sub-folder per sample. Defaults
#'   to the installed `inst/extdata/samples` folder.
#' @param ... Additional arguments passed to [make_matched_noise()] (e.g.
#'   `n_bands`, `freq_range`, `env_cutoff`, `seed`).
#'
#' @return A character vector of the written `<id>_noise.wav` paths (invisibly).
#'
#' @examples
#' \dontrun{
#' make_all_matched_noise(
#'   system.file("extdata", "samples", package = "MusPerDiscrimination"),
#'   seed = 1
#' )
#' }
#'
#' @seealso [make_matched_noise()]
#' @export
make_all_matched_noise <- function(samples_dir = NULL, ...) {
  if (is.null(samples_dir)) {
    samples_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (!dir.exists(samples_dir)) {
    stop("Samples directory not found: ", samples_dir, call. = FALSE)
  }
  ids <- list.dirs(samples_dir, full.names = FALSE, recursive = FALSE)
  written <- character(0)
  for (id in ids) {
    soft <- file.path(samples_dir, id, paste0(id, "_soft.wav"))
    if (!file.exists(soft)) {
      warning("No soft file for sample '", id, "'; skipping.", call. = FALSE)
      next
    }
    out <- file.path(samples_dir, id, paste0(id, "_noise.wav"))
    make_matched_noise(soft, output = out, ...)
    written <- c(written, out)
  }
  invisible(written)
}
