#' Spectra of the test stimuli (loud, soft, matched noise)
#'
#' Documents the stimuli: for every sample `<id>` the files `<id>_loud.wav`,
#' `<id>_soft.wav` and `<id>_noise.wav` are analysed **at their original file
#' levels** (no gain applied), so the level difference between the loud and the
#' soft part is visible, and the match between the soft part and its
#' noise-vocoded counterpart can be judged.
#'
#' For each sample one figure with four panels is produced:
#' 1. long-term average spectrum (Welch power spectral density in dB re
#'    full scale per Hz, smoothed in 1/12-octave bands, log frequency axis,
#'    20 Hz - 20 kHz) of loud, soft and noise;
#' 2. 1/3-octave band levels (dB re full scale) of soft and noise (loud
#'    in grey);
#' 3. band-by-band difference noise minus soft (dB), with the 64 Hz - 10 kHz
#'    vocoder range shaded;
#' 4. temporal envelope (RMS in 10 ms frames, dB re full scale) of soft and
#'    noise.
#'
#' In addition an overview figure (`all_samples_spectra`) shows the long-term
#' spectra of all samples, and `stimulus_match_summary.csv` holds the numeric
#' summary.
#'
#' Bands are 1/3 octave (base-2, centred on 1 kHz); the summary uses bands from
#' 50 Hz up to 16 kHz (or the Nyquist frequency) that contain at least three
#' spectral lines.
#'
#' @param samples_dir Directory with one sub-folder per sample. Defaults to
#'   the samples shipped with the package.
#' @param output_dir Folder for the figures and the summary CSV (created if
#'   needed). If `NULL`, the figures are drawn on the current graphics device
#'   and nothing is written.
#' @param ids Sample ids to use (default: all sub-folders).
#' @param formats `"png"` and/or `"pdf"`.
#' @param nfft Welch frame length (power of two; shortened for very short
#'   files). Default 16384 (2.7 Hz resolution at 44.1 kHz).
#' @param width,height Figure size in inches. The PNG resolution is 150 dpi.
#'
#' @return Invisibly a list with `summary` (data frame, one row per sample),
#'   `analysis` (named list with the spectra, band levels and envelopes) and
#'   `files` (paths written).
#'
#'   The summary columns are `sample`; `rms_loud_dbfs`, `rms_soft_dbfs`,
#'   `rms_noise_dbfs` and `peak_*_dbfs` (per file); `loud_minus_soft_db` and
#'   `noise_minus_soft_db` (RMS level differences); `mean_abs_dev_db`,
#'   `max_abs_dev_db`, `max_dev_hz` (noise vs soft, all 1/3-octave bands);
#'   `inrange_mean_abs_dev_db`, `inrange_max_abs_dev_db` (bands within the
#'   64 Hz - 10 kHz vocoder range); `shape_mean_abs_dev_db` (in range, after
#'   removing the overall level difference, i.e. the spectral *shape* match);
#'   and `env_cor` (correlation of the dB envelopes of soft and noise);
#'   `env_cor_ex_edges` (the same, excluding the first and last 100 ms);
#'   `first10_/last10_/first100_/last100_noise_minus_soft_db` (RMS level
#'   difference noise minus soft in the first/last 10 ms and 100 ms, which
#'   shows onset/offset cues); and `first_sample_*` / `last_sample_*` (absolute
#'   amplitude of the first and last sample, full scale = 1).
#' @examples
#' \dontrun{
#' res <- plot_stimulus_spectra(output_dir = "stimulus_spectra")
#' res$summary
#' }
#' @export
plot_stimulus_spectra <- function(samples_dir = NULL, output_dir = NULL,
                                  ids = NULL, formats = "png",
                                  nfft = 16384, width = 11, height = 8) {
  formats <- match.arg(formats, c("png", "pdf"), several.ok = TRUE)
  files <- .stimulus_files(samples_dir, ids)
  analysis <- lapply(files, .analyse_stimulus, nfft = nfft)
  names(analysis) <- names(files)
  summary <- do.call(rbind, lapply(names(analysis), function(id) {
    .stimulus_summary(id, analysis[[id]])
  }))
  rownames(summary) <- NULL

  written <- character(0)
  if (is.null(output_dir)) {
    for (id in names(analysis)) .draw_sample_figure(analysis[[id]], id)
    .draw_overview(analysis)
  } else {
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    figs <- c(stats::setNames(names(analysis), paste0(names(analysis), "_spectra")),
              all_samples_spectra = NA_character_)
    for (name in names(figs)) {
      for (fmt in formats) {
        path <- file.path(output_dir, paste0(name, ".", fmt))
        .open_device(path, fmt, width, height)
        tryCatch({
          if (is.na(figs[[name]])) .draw_overview(analysis) else
            .draw_sample_figure(analysis[[figs[[name]]]], figs[[name]])
        }, finally = grDevices::dev.off())
        written <- c(written, path)
      }
    }
    csv <- file.path(output_dir, "stimulus_match_summary.csv")
    utils::write.csv(summary, csv, row.names = FALSE)
    written <- c(written, csv)
  }
  invisible(list(summary = summary, analysis = analysis, files = written))
}

# ---- analysis -------------------------------------------------------------

.stimulus_files <- function(samples_dir, ids) {
  if (is.null(samples_dir)) {
    samples_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  if (!nzchar(samples_dir) || !dir.exists(samples_dir)) {
    stop("Samples directory not found.", call. = FALSE)
  }
  if (is.null(ids)) {
    ids <- list.dirs(samples_dir, full.names = FALSE, recursive = FALSE)
  }
  if (length(ids) == 0) stop("No sample folders found.", call. = FALSE)
  out <- lapply(ids, function(id) {
    p <- file.path(samples_dir, id,
                   paste0(id, c("_loud.wav", "_soft.wav", "_noise.wav")))
    names(p) <- c("loud", "soft", "noise")
    p
  })
  names(out) <- ids
  missing <- unlist(lapply(out, function(p) p[!file.exists(p)]))
  if (length(missing) > 0) {
    stop("Missing stimulus files: ",
         paste(basename(missing), collapse = ", "),
         ". Generate noise files with make_all_matched_noise().",
         call. = FALSE)
  }
  out
}

# Welch power spectrum; `power` is mean-square per line (one-sided), so the
# sum over all lines equals the mean square of the signal.
.welch_psd <- function(x, sr, nfft = 16384) {
  n <- length(x)
  if (n < 256) stop("Signal too short for a spectrum.", call. = FALSE)
  nfft <- min(nfft, 2^floor(log2(n)))
  win <- 0.5 - 0.5 * cos(2 * pi * (0:(nfft - 1)) / nfft)
  starts <- seq(1, n - nfft + 1, by = nfft / 2)
  acc <- numeric(nfft / 2 + 1)
  for (s0 in starts) {
    seg <- x[s0:(s0 + nfft - 1)] * win
    acc <- acc + Mod(stats::fft(seg))[1:(nfft / 2 + 1)]^2
  }
  p <- acc / length(starts) / (nfft * sum(win^2))
  p[2:(nfft / 2)] <- 2 * p[2:(nfft / 2)]
  df <- sr / nfft
  list(freq = (0:(nfft / 2)) * df, power = p, df = df, sr = sr)
}

.band_centres <- function(fraction, fmin, fmax) {
  k <- seq(ceiling(fraction * log2(fmin / 1000)),
           floor(fraction * log2(fmax / 1000)))
  1000 * 2^(k / fraction)
}

# Band power (dB re full scale) summed over the spectral lines of each band;
# bands with fewer than `min_bins` lines are NA. With `density = TRUE` the
# mean PSD per Hz is returned instead (used for the smoothed spectrum).
.band_levels <- function(psd, fc, fraction, min_bins = 3, density = FALSE) {
  lo <- fc * 2^(-1 / (2 * fraction))
  hi <- fc * 2^(1 / (2 * fraction))
  vapply(seq_along(fc), function(i) {
    idx <- psd$freq >= lo[i] & psd$freq < hi[i]
    if (sum(idx) < min_bins || hi[i] > psd$sr / 2) return(NA_real_)
    pw <- if (density) mean(psd$power[idx]) / psd$df else sum(psd$power[idx])
    10 * log10(max(pw, 1e-20))
  }, numeric(1))
}

.frame_envelope <- function(x, sr, frame_ms = 10) {
  n <- max(1L, round(sr * frame_ms / 1000))
  nf <- floor(length(x) / n)
  rms <- vapply(seq_len(nf), function(i) .rms(x[((i - 1) * n + 1):(i * n)]),
                numeric(1))
  list(time = (seq_len(nf) - 0.5) * n / sr,
       db = 20 * log10(pmax(rms, 1e-6)))
}

.edge_level_db <- function(x, sr, ms, last = FALSE) {
  m <- min(length(x), max(1L, round(sr * ms / 1000)))
  seg <- if (last) utils::tail(x, m) else utils::head(x, m)
  20 * log10(max(.rms(seg), 1e-10))
}

.analyse_stimulus <- function(paths, nfft = 16384) {
  out <- lapply(paths, function(p) {
    w <- wave_to_numeric(tuneR::readWave(p))
    psd <- .welch_psd(w$x, w$sr, nfft)
    fc_smooth <- .band_centres(12, 20, 20000)
    fc_third <- .band_centres(3, 50, 16000)
    list(sr = w$sr,
         rms_dbfs = 20 * log10(max(.rms(w$x), 1e-10)),
         peak_dbfs = 20 * log10(max(max(abs(w$x)), 1e-10)),
         edges = list(
           first10 = .edge_level_db(w$x, w$sr, 10),
           last10 = .edge_level_db(w$x, w$sr, 10, last = TRUE),
           first100 = .edge_level_db(w$x, w$sr, 100),
           last100 = .edge_level_db(w$x, w$sr, 100, last = TRUE),
           first_sample = abs(w$x[1]), last_sample = abs(w$x[length(w$x)])),
         ltas = data.frame(freq = fc_smooth,
                           db = .band_levels(psd, fc_smooth, 12, min_bins = 1,
                                             density = TRUE)),
         bands = data.frame(freq = fc_third,
                            db = .band_levels(psd, fc_third, 3)),
         env = .frame_envelope(w$x, w$sr))
  })
  out
}

.stimulus_summary <- function(id, a) {
  bands <- merge(a$soft$bands, a$noise$bands, by = "freq",
                 suffixes = c("_soft", "_noise"))
  bands$dev <- bands$db_noise - bands$db_soft
  ok <- is.finite(bands$dev)
  inr <- ok & bands$freq >= 64 & bands$freq <= 10000
  n <- min(length(a$soft$env$db), length(a$noise$env$db))
  es <- a$soft$env$db[seq_len(n)]
  en <- a$noise$env$db[seq_len(n)]
  keep <- es > max(es) - 60 & en > max(en) - 60
  env_cor <- if (sum(keep) > 2) stats::cor(es[keep], en[keep]) else NA_real_
  # Same, excluding the first and last 100 ms (onset / offset).
  tt <- a$soft$env$time[seq_len(n)]
  keep_x <- keep & tt > 0.1 & tt < max(tt) + 0.005 - 0.1
  env_cor_ex <- if (sum(keep_x) > 2) stats::cor(es[keep_x], en[keep_x]) else NA_real_
  ed <- function(k) a$noise$edges[[k]] - a$soft$edges[[k]]
  d <- bands$dev[ok]
  data.frame(
    sample = id,
    rms_loud_dbfs = a$loud$rms_dbfs, rms_soft_dbfs = a$soft$rms_dbfs,
    rms_noise_dbfs = a$noise$rms_dbfs,
    peak_loud_dbfs = a$loud$peak_dbfs, peak_soft_dbfs = a$soft$peak_dbfs,
    peak_noise_dbfs = a$noise$peak_dbfs,
    loud_minus_soft_db = a$loud$rms_dbfs - a$soft$rms_dbfs,
    noise_minus_soft_db = a$noise$rms_dbfs - a$soft$rms_dbfs,
    mean_abs_dev_db = mean(abs(d)),
    max_abs_dev_db = max(abs(d)),
    max_dev_hz = bands$freq[ok][which.max(abs(d))],
    inrange_mean_abs_dev_db = mean(abs(bands$dev[inr])),
    inrange_max_abs_dev_db = max(abs(bands$dev[inr])),
    shape_mean_abs_dev_db = mean(abs(bands$dev[inr] - mean(bands$dev[inr]))),
    env_cor = env_cor, env_cor_ex_edges = env_cor_ex,
    first10_noise_minus_soft_db = ed("first10"),
    last10_noise_minus_soft_db = ed("last10"),
    first100_noise_minus_soft_db = ed("first100"),
    last100_noise_minus_soft_db = ed("last100"),
    first_sample_soft = a$soft$edges$first_sample,
    first_sample_noise = a$noise$edges$first_sample,
    last_sample_soft = a$soft$edges$last_sample,
    last_sample_noise = a$noise$edges$last_sample,
    stringsAsFactors = FALSE
  )
}

# ---- drawing --------------------------------------------------------------

.stim_cols <- c(loud = "grey35", soft = "#1f78b4", noise = "#e31a1c")
.freq_ticks <- c(20, 50, 100, 200, 500, 1000, 2000, 5000, 10000, 20000)
.freq_labels <- c("20", "50", "100", "200", "500", "1k", "2k", "5k", "10k", "20k")

.open_device <- function(path, fmt, width, height) {
  if (fmt == "png") {
    grDevices::png(path, width = width, height = height, units = "in",
                   res = 150)
  } else {
    grDevices::pdf(path, width = width, height = height)
  }
}

.freq_axis <- function() {
  graphics::axis(1, at = .freq_ticks, labels = .freq_labels)
  graphics::box()
}

.shade_vocoder_range <- function() {
  u <- graphics::par("usr")
  graphics::rect(64, u[3], 10000, u[4], border = NA,
                 col = grDevices::adjustcolor("grey80", 0.35))
}

.panel_ltas <- function(a, main, legend = TRUE) {
  y <- unlist(lapply(a, function(f) f$ltas$db))
  y <- y[is.finite(y)]
  ylim <- c(max(min(y), max(y) - 90), max(y) + 3)
  graphics::plot(NA, xlim = c(20, 20000), ylim = ylim, log = "x", xaxt = "n",
                 xlab = "Frequency (Hz)",
                 ylab = "PSD (dB re full scale / Hz)", main = main)
  .shade_vocoder_range()
  graphics::grid(nx = NA, ny = NULL)
  for (nm in c("loud", "soft", "noise")) {
    graphics::lines(a[[nm]]$ltas$freq, a[[nm]]$ltas$db, col = .stim_cols[[nm]],
                    lwd = 2, lty = if (nm == "noise") 2 else 1)
  }
  .freq_axis()
  if (legend) {
    graphics::legend("topright", bty = "n", lwd = 2, cex = 0.8,
                     col = .stim_cols, lty = c(1, 1, 2),
                     legend = sprintf("%s (RMS %.1f dBFS)",
                                      c("loud", "soft", "noise"),
                                      vapply(a[c("loud", "soft", "noise")],
                                             function(f) f$rms_dbfs, numeric(1))))
  }
}

.draw_sample_figure <- function(a, id) {
  op <- graphics::par(mfrow = c(2, 2), mar = c(4.2, 4.4, 3, 1), oma = c(0, 0, 2.5, 0))
  on.exit(graphics::par(op))
  sm <- .stimulus_summary(id, a)

  .panel_ltas(a, "Long-term average spectrum (original file levels)")

  yb <- unlist(lapply(a, function(f) f$bands$db))
  yb <- yb[is.finite(yb)]
  graphics::plot(NA, xlim = c(50, 16000), ylim = range(yb) + c(-2, 2),
                 log = "x", xaxt = "n", xlab = "Band centre frequency (Hz)",
                 ylab = "Band level (dB re full scale)",
                 main = "1/3-octave band levels")
  .shade_vocoder_range()
  graphics::grid(nx = NA, ny = NULL)
  graphics::lines(a$loud$bands$freq, a$loud$bands$db, col = .stim_cols[["loud"]],
                  lwd = 1.5)
  graphics::lines(a$soft$bands$freq, a$soft$bands$db, type = "b", pch = 16,
                  col = .stim_cols[["soft"]], lwd = 2)
  graphics::lines(a$noise$bands$freq, a$noise$bands$db, type = "b", pch = 1,
                  lty = 2, col = .stim_cols[["noise"]], lwd = 2)
  .freq_axis()
  graphics::legend("topright", bty = "n", cex = 0.8, lwd = 2, pch = c(NA, 16, 1),
                   lty = c(1, 1, 2), col = .stim_cols,
                   legend = c("loud", "soft", "noise"))

  bd <- merge(a$soft$bands, a$noise$bands, by = "freq")
  bd$dev <- bd$db.y - bd$db.x
  lim <- max(6, ceiling(max(abs(bd$dev), na.rm = TRUE)))
  graphics::plot(NA, xlim = c(50, 16000), ylim = c(-lim, lim), log = "x",
                 xaxt = "n", xlab = "Band centre frequency (Hz)",
                 ylab = "Noise minus soft (dB)",
                 main = "Band-level difference noise - soft")
  .shade_vocoder_range()
  graphics::abline(h = 0, col = "grey40")
  graphics::abline(h = c(-3, 3), lty = 3, col = "grey60")
  graphics::lines(bd$freq, bd$dev, type = "b", pch = 16, col = .stim_cols[["noise"]],
                  lwd = 2)
  .freq_axis()
  graphics::legend("topright", bty = "n", cex = 0.8,
                   legend = c(sprintf("mean |dev| %.1f dB (64 Hz-10 kHz: %.1f)",
                                      sm$mean_abs_dev_db, sm$inrange_mean_abs_dev_db),
                              sprintf("max |dev| %.1f dB at %.0f Hz",
                                      sm$max_abs_dev_db, sm$max_dev_hz),
                              sprintf("shape dev (64 Hz-10 kHz) %.1f dB",
                                      sm$shape_mean_abs_dev_db)))

  ys <- c(a$soft$env$db, a$noise$env$db)
  graphics::plot(NA, xlim = range(a$soft$env$time, a$noise$env$time),
                 ylim = c(max(min(ys), max(ys) - 60), max(ys) + 2),
                 xlab = "Time (s)", ylab = "RMS, 10 ms frames (dB re full scale)",
                 main = "Temporal envelope")
  graphics::grid()
  graphics::lines(a$soft$env$time, a$soft$env$db, col = .stim_cols[["soft"]], lwd = 2)
  graphics::lines(a$noise$env$time, a$noise$env$db, col = .stim_cols[["noise"]],
                  lwd = 2, lty = 2)
  graphics::legend("topright", bty = "n", cex = 0.8, lwd = 2, lty = c(1, 2),
                   col = .stim_cols[c("soft", "noise")],
                   legend = c("soft", sprintf("noise (envelope r = %.2f)", sm$env_cor)))

  graphics::mtext(sprintf("Sample %s: loud vs soft vs matched noise (loud - soft = %.1f dB RMS)",
                          id, sm$loud_minus_soft_db), outer = TRUE, font = 2)
}

.draw_overview <- function(analysis) {
  n <- length(analysis)
  op <- graphics::par(mfrow = c(ceiling(n / 2), min(n, 2)),
                      mar = c(4.2, 4.4, 3, 1), oma = c(0, 0, 2.5, 0))
  on.exit(graphics::par(op))
  for (id in names(analysis)) {
    .panel_ltas(analysis[[id]], paste("Sample", id))
  }
  graphics::mtext("Long-term average spectra of loud, soft and matched-noise stimuli (original levels)",
                  outer = TRUE, font = 2)
}
