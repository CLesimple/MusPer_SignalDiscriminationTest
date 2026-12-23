# Stimulus cue analysis (ANALYSIS ONLY: reads the shipped stimuli, never writes
# into inst/ and does not change any package code).
#
# Questions: (1) can the 16-band noise vocoder leave clear music-vs-noise cues?
# (2) can the recording's own noise/hiss provide extra cues?
#
# Run from the package root (needs tuneR, pkgload):
#   Rscript docs/validation/stimulus_cue_analysis.R
# Optional environment variables: CUE_SEEDS (noise realisations, 16 bands,
# default 24), CUE_SEEDS_ALT (32/48 bands, default 12), CUE_CACHE (path of an
# .rds cache of the slow part).
# Outputs: docs/stimulus_cue_analysis/*.csv and *.png (report:
# docs/stimulus_cue_analysis.md). Noise is regenerated only in memory.

suppressMessages(pkgload::load_all(".", quiet = TRUE))

n_seeds <- as.integer(Sys.getenv("CUE_SEEDS", "24"))
n_seeds_alt <- as.integer(Sys.getenv("CUE_SEEDS_ALT", "12"))
cache <- Sys.getenv("CUE_CACHE", "")
out_dir <- file.path("docs", "stimulus_cue_analysis")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
set.seed(20240601)

ids <- c("sampleA", "sampleB", "sampleC")
sdir <- file.path("inst", "extdata", "samples")
read_part <- function(id, part) {
  wave_to_numeric(tuneR::readWave(file.path(sdir, id, sprintf("%s_%s.wav", id, part))))
}
S <- lapply(stats::setNames(ids, ids), function(id) {
  list(loud = read_part(id, "loud"), soft = read_part(id, "soft"),
       noise = read_part(id, "noise"))
})
sr <- S$sampleA$soft$sr
gains <- seq(-40, 10, by = 5)
profiles <- c("normal", "mild_HI", "older_HI")
prof_label <- c(normal = "normal hearing", mild_HI = "assumed mild-moderate loss",
                older_HI = "assumed moderate sloping loss")
n_bands_set <- c(16, 32, 48)
features <- c("fs_sd", "flat", "crest", "p10", "mod_slow", "mod_fast")

# ---- helpers ---------------------------------------------------------------

db <- function(p) 10 * log10(pmax(p, 1e-20))
fc3 <- 1000 * 2^((-12:10) / 3)          # 62.5 Hz ... 10.08 kHz
lo3 <- fc3 * 2^(-1 / 6)
hi3 <- fc3 * 2^(1 / 6)
bw3 <- hi3 - lo3
nb3 <- length(fc3)
erb <- function(f) 24.7 * (4.37 * f / 1000 + 1)

a_weight_db <- function(f) {
  f2 <- f^2
  ra <- 12194^2 * f2^2 / ((f2 + 20.6^2) * sqrt((f2 + 107.7^2) * (f2 + 737.9^2)) *
                            (f2 + 12194^2))
  20 * log10(ra) + 2
}

# Audibility proxy: threshold in quiet (Terhardt approximation, dB SPL for
# tones) plus an assumed hearing loss; a 1/3-octave band counts as audible when
# the power inside one ERB exceeds the threshold at its centre frequency.
ath <- function(f) {
  k <- f / 1000
  3.64 * k^-0.8 - 6.5 * exp(-0.6 * (k - 3.3)^2) + 1e-3 * k^4
}
loss_f <- c(125, 250, 500, 1000, 2000, 4000, 8000, 10000)
loss_db <- c(10, 15, 20, 25, 35, 50, 65, 70)
loss_at <- function(f) stats::approx(log10(loss_f), loss_db, log10(f), rule = 2)$y
thr_tab <- list(normal = ath(fc3), mild_HI = ath(fc3) + 0.5 * loss_at(fc3),
                older_HI = ath(fc3) + loss_at(fc3))
erb_corr <- 10 * log10(pmin(1, erb(fc3) / bw3))

# 0 dBFS -> dB SPL mapping: calibration signal (music long-term spectrum, default
# -20 dBFS RMS) reads 65 dB(A), i.e. dBFS + 85 in A-weighted terms; convert to
# unweighted band levels with the A-weighting difference of the music spectrum.
psd_ref <- Reduce(`+`, lapply(S, function(s) {
  .welch_psd(s$loud$x, sr, 8192)$power + .welch_psd(s$soft$x, sr, 8192)$power
}))
f_ref <- .welch_psd(S$sampleA$loud$x, sr, 8192)$freq
ok_ref <- f_ref > 20
dA <- 10 * log10(sum(psd_ref[ok_ref] * 10^(a_weight_db(f_ref[ok_ref]) / 10)) /
                   sum(psd_ref[ok_ref]))
spl_off <- 85 - dA

audible <- function(Lb, g, profile) {
  (Lb + erb_corr + spl_off + g) > thr_tab[[profile]]
}
detect_gain <- function(Lb, profile) {   # gain at which the first band is audible
  min(thr_tab[[profile]] - (Lb + erb_corr + spl_off))
}

# Band decomposition (brick-wall 1/3-octave filters in the FFT domain, analytic
# signal per band: real part = band signal, modulus = Hilbert envelope).
band_decomp <- function(x, keep_complex = FALSE) {
  n <- length(x)
  X <- stats::fft(x)
  k <- 0:(n - 1)
  f <- k * sr / n
  pos <- k >= 1 & k < n / 2
  B <- matrix(0, n, nb3)
  E <- matrix(0, n, nb3)
  Zc <- if (keep_complex) matrix(0 + 0i, n, nb3) else NULL
  for (b in seq_len(nb3)) {
    idx <- which(pos & f >= lo3[b] & f < hi3[b])
    Z <- complex(n)
    Z[idx] <- 2 * X[idx]
    z <- stats::fft(Z, inverse = TRUE) / n
    B[, b] <- Re(z)
    E[, b] <- Mod(z)
    if (keep_complex) Zc[, b] <- z
  }
  list(B = B, E = E, Z = Zc, Lb = db(colMeans(B^2)))
}

# Windowed observer features --------------------------------------------------
wl <- 16384L
hop <- 8192L
hann <- 0.5 - 0.5 * cos(2 * pi * (0:(wl - 1)) / wl)
fw <- (0:(wl / 2)) * sr / wl
dfw <- sr / wl
bb <- findInterval(fw, c(lo3, hi3[nb3]))
bb[bb > nb3] <- 0L
rng_fw <- fw >= 100 & fw <= 5000
hw_fw <- pmax(ceiling(40 / dfw), round(seq_along(fw) * (2^(1 / 3) - 1)))
rate_fw <- fw
rs_fw <- rate_fw >= 4 & rate_fw <= 32
rf_fw <- rate_fw >= 64 & rate_fw <= 256

smooth_sum <- function(v, hw) {
  cs <- c(0, cumsum(v))
  i <- seq_along(v)
  cs[pmin(length(v), i + hw) + 1] - cs[pmax(1, i - hw)]
}

signal_features <- function(x) {
  n <- length(x)
  dc <- band_decomp(x)
  Lb <- dc$Lb
  starts <- seq(1, n - wl + 1, by = hop)
  nw <- length(starts)
  MS <- matrix(NA_real_, nw, nb3)
  MF <- matrix(NA_real_, nw, nb3)
  for (w in seq_len(nw)) {
    idx <- starts[w]:(starts[w] + wl - 1)
    for (b in seq_len(nb3)) {
      e <- dc$E[idx, b]
      me <- mean(e)
      if (me <= 1e-9) next
      F2 <- Mod(stats::fft(e / me - 1)[1:(wl / 2 + 1)])^2 * 2 / wl^2
      MS[w, b] <- sqrt(sum(F2[rs_fw]))
      MF[w, b] <- sqrt(sum(F2[rf_fw]))
    }
  }
  fast_ok <- fc3 >= 500
  combos <- rbind(expand.grid(gain = gains, profile = profiles,
                              stringsAsFactors = FALSE),
                  data.frame(gain = NA_real_, profile = "all",
                             stringsAsFactors = FALSE))
  rows <- vector("list", nrow(combos))
  for (j in seq_len(nrow(combos))) {
    mk <- if (combos$profile[j] == "all") rep(TRUE, nb3) else
      audible(Lb, combos$gain[j], combos$profile[j])
    res <- data.frame(gain = combos$gain[j], profile = combos$profile[j],
                      win = seq_len(nw), n_aud = sum(mk),
                      fs_sd = NA_real_, flat = NA_real_, crest = NA_real_,
                      p10 = NA_real_, mod_slow = NA_real_, mod_fast = NA_real_)
    if (any(mk)) {
      xm <- rowSums(dc$B[, mk, drop = FALSE])
      mfull <- as.numeric(bb > 0 & mk[pmax(bb, 1L)])
      for (w in seq_len(nw)) {
        seg <- xm[starts[w]:(starts[w] + wl - 1)]
        r <- sqrt(mean(seg^2))
        if (r < 1e-9) next
        res$crest[w] <- 20 * log10(max(abs(seg)) / r)
        fr <- matrix(seg[1:(floor(wl / 441) * 441)], nrow = 441)
        fl <- 20 * log10(sqrt(colMeans(fr^2)) / r + 1e-12)
        res$p10[w] <- stats::quantile(fl, 0.1, names = FALSE)
        P <- Mod(stats::fft(seg * hann)[1:(wl / 2 + 1)])^2
        sel <- rng_fw & mfull > 0
        if (sum(sel) >= 20) {
          Ps <- smooth_sum(P * mfull, hw_fw) / pmax(smooth_sum(mfull, hw_fw), 1e-9)
          res$fs_sd[w] <- stats::sd(db(P[sel]) - db(Ps[sel]))
          res$flat[w] <- db(exp(mean(log(P[sel] + 1e-30)))) - db(mean(P[sel]))
        }
        res$mod_slow[w] <- mean(MS[w, mk], na.rm = TRUE)
        if (any(mk & fast_ok)) res$mod_fast[w] <- mean(MF[w, mk & fast_ok], na.rm = TRUE)
      }
    }
    rows[[j]] <- res
  }
  list(feat = do.call(rbind, rows), Lb = Lb)
}

# Descriptive (whole-stimulus) analysis ---------------------------------------
smooth_resid <- function(psd, lo = 100, hi = 5000) {
  f <- psd$freq
  hw <- pmax(ceiling(40 / psd$df), round(seq_along(f) * (2^(1 / 3) - 1)))
  P <- psd$power
  Ps <- smooth_sum(P, hw) / smooth_sum(rep(1, length(P)), hw)
  sel <- f >= lo & f <= hi
  r <- db(P) - db(Ps)
  pk <- which(sel & r > 6 & P >= c(0, P[-length(P)]) & P >= c(P[-1], 0))
  list(sd = stats::sd(r[sel]), p2v = diff(stats::quantile(r[sel], c(0.05, 0.95), names = FALSE)),
       peaks_per_khz = length(pk) / ((hi - lo) / 1000), r = r, sel = sel)
}

periodicity <- function(x) {
  N <- 2048L
  st <- seq(1, length(x) - N + 1, by = 1024L)
  tot <- sqrt(mean(x^2))
  r <- vapply(st, function(s) {
    seg <- x[s:(s + N - 1)]
    seg <- seg - mean(seg)
    if (sqrt(sum(seg^2) / N) < tot * 0.1) return(NA_real_)
    ac <- Re(stats::fft(Mod(stats::fft(c(seg, numeric(N))))^2, inverse = TRUE))
    ac <- ac / ac[1]
    max(ac[45:883])
  }, numeric(1))
  stats::median(r, na.rm = TRUE)
}

rate_edges <- 2^(c(0:8) - 0.5)
rate_edges <- c(rate_edges, 2^8.5)
rate_centres <- 2^(0:8)

describe <- function(x) {
  dc <- band_decomp(x)
  n <- length(x)
  psd <- .welch_psd(x, sr, 8192)
  fc12 <- .band_centres(12, 50, 12000)
  rms_all <- sqrt(mean(x^2))
  fl <- local({
    m <- floor(n / 441)
    fr <- matrix(x[1:(m * 441)], nrow = 441)
    20 * log10(sqrt(colMeans(fr^2)) / rms_all + 1e-12)
  })
  # modulation depth per band and log-spaced rate band
  Fm <- matrix(NA_real_, nb3, length(rate_centres))
  rate <- (0:(n - 1)) * sr / n
  for (b in seq_len(nb3)) {
    e <- dc$E[, b]
    me <- mean(e)
    if (me <= 1e-9) next
    F2 <- Mod(stats::fft(e / me - 1))^2 / n^2
    for (j in seq_along(rate_centres)) {
      ii <- which(rate >= rate_edges[j] & rate < rate_edges[j + 1])
      Fm[b, j] <- sqrt(2 * sum(F2[ii]))
    }
  }
  # quietest 10 % of 20-ms frames: lower bound for the recording's own floor
  m20 <- floor(n / 882)
  fr20 <- matrix(x[1:(m20 * 882)], nrow = 882)
  lvl20 <- colMeans(fr20^2)
  q <- order(lvl20)[seq_len(max(1, round(0.1 * m20)))]
  qidx <- as.vector(vapply(q, function(i) ((i - 1) * 882 + 1):(i * 882), integer(882)))
  Lq <- db(colMeans(dc$B[qidx, , drop = FALSE]^2))
  fine <- smooth_resid(psd)
  p3 <- 10^(dc$Lb / 10)
  inr <- fc3 >= 62 & fc3 <= 8100
  list(rms_dbfs = 20 * log10(rms_all), peak_dbfs = 20 * log10(max(abs(x))),
       crest_db = 20 * log10(max(abs(x)) / rms_all),
       Lb = dc$Lb, ltas12 = data.frame(f = fc12, db = .band_levels(psd, fc12, 12, 1, TRUE)),
       psd = psd,
       flat_third_db = db(exp(mean(log(p3[inr])))) - db(mean(p3[inr])),
       flat_fine_db = {
         sel <- psd$freq >= 100 & psd$freq <= 5000
         db(exp(mean(log(psd$power[sel] + 1e-30)))) - db(mean(psd$power[sel]))
       },
       fine_sd = fine$sd, fine_p2v = fine$p2v, fine_peaks_khz = fine$peaks_per_khz,
       periodicity = periodicity(x),
       fl = fl, fl_p5 = stats::quantile(fl, 0.05, names = FALSE),
       fl_min = min(fl), fl_p50 = stats::median(fl),
       frac_m10 = mean(fl < -10), frac_m20 = mean(fl < -20), frac_m30 = mean(fl < -30),
       env_cv = stats::sd(10^(fl / 20)) / mean(10^(fl / 20)),
       modspec = Fm,
       quiet_db = 10 * log10(mean(lvl20[q])), Lq = Lq,
       quiet_rel_db = 10 * log10(mean(lvl20[q])) - 20 * log10(rms_all))
}

seg_levels <- function(seg) {
  n <- length(seg)
  X <- stats::fft(seg * (0.5 - 0.5 * cos(2 * pi * (0:(n - 1)) / n)))
  P <- 2 * Mod(X[1:(n / 2 + 1)])^2 / (n^2 * 0.375)
  f <- (0:(n / 2)) * sr / n
  vapply(seq_len(nb3), function(b) db(sum(P[f >= lo3[b] & f < hi3[b]])), numeric(1))
}

gen_noise <- function(x, nb, seed) make_matched_noise(x, samp_rate = sr, n_bands = nb, seed = seed)

# ---- heavy computation (cached) ---------------------------------------------

if (nzchar(cache) && file.exists(cache)) {
  R <- readRDS(cache)
  cat("loaded cache", cache, "\n")
} else {
  R <- list(feat = list(), desc = list(), Lb = list())
  t0 <- Sys.time()
  for (id in ids) {
    soft <- S[[id]]$soft$x
    cat(id, ": music + shipped noise\n")
    sf <- signal_features(soft)
    nf <- signal_features(S[[id]]$noise$x)
    R$feat[[id]] <- list(music = sf$feat, noise_file = nf$feat)
    R$Lb[[id]] <- list(music = sf$Lb, noise_file = nf$Lb)
    R$desc[[id]] <- list(loud = describe(S[[id]]$loud$x), soft = describe(soft),
                         noise_file = describe(S[[id]]$noise$x))
    for (nb in n_bands_set) {
      ns <- if (nb == 16) n_seeds else n_seeds_alt
      cat(id, ": ", nb, " bands x ", ns, " seeds (", format(round(difftime(Sys.time(), t0, units = "mins"), 1)), " min)\n", sep = "")
      lst <- vector("list", ns)
      for (s in seq_len(ns)) {
        y <- gen_noise(soft, nb, s)
        r <- signal_features(y)
        lst[[s]] <- cbind(seed = s, r$feat)
        if (s == 1) {
          R$desc[[id]][[paste0("noise", nb, "_s1")]] <- describe(y)
          R$Lb[[id]][[paste0("noise", nb, "_s1")]] <- r$Lb
        }
      }
      R$feat[[id]][[paste0("noise", nb)]] <- do.call(rbind, lst)
    }
  }
  # carrier coherence between samples (template concern)
  R$coh <- list()
  zc <- function(x) band_decomp(x, keep_complex = TRUE)$Z
  coh_fun <- function(za, zb) vapply(seq_len(nb3), function(b) {
    abs(sum(za[, b] * Conj(zb[, b]))) / sqrt(sum(Mod(za[, b])^2) * sum(Mod(zb[, b])^2))
  }, numeric(1))
  zf <- lapply(ids, function(id) zc(S[[id]]$noise$x))
  zr1 <- lapply(ids, function(id) zc(gen_noise(S[[id]]$soft$x, 16, 1)))
  zr2 <- lapply(ids, function(id) zc(gen_noise(S[[id]]$soft$x, 16, 2)))
  prs <- list(c(1, 2), c(1, 3), c(2, 3))
  R$coh$file_between <- sapply(prs, function(p) coh_fun(zf[[p[1]]], zf[[p[2]]]))
  R$coh$seed1_between <- sapply(prs, function(p) coh_fun(zr1[[p[1]]], zr1[[p[2]]]))
  R$coh$seed1_vs_seed2 <- sapply(1:3, function(i) coh_fun(zr1[[i]], zr2[[i]]))
  R$coh$file_vs_regen <- sapply(1:3, function(i) coh_fun(zf[[i]], zr1[[i]]))
  colnames(R$coh$file_between) <- colnames(R$coh$seed1_between) <- c("A-B", "A-C", "B-C")
  colnames(R$coh$seed1_vs_seed2) <- colnames(R$coh$file_vs_regen) <- c("A", "B", "C")
  rm(zf, zr1, zr2)
  cat("compute time:", format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "min\n")
  if (nzchar(cache)) saveRDS(R, cache)
}

# ---- tables ---------------------------------------------------------------

dprime <- function(a, b) {
  a <- a[is.finite(a)]
  b <- b[is.finite(b)]
  if (length(a) < 3 || length(b) < 3) return(NA_real_)
  v <- (stats::var(a) + stats::var(b)) / 2
  if (v <= 0) return(NA_real_)
  abs(mean(a) - mean(b)) / sqrt(v)
}

dp_rows <- list()
for (id in ids) {
  mus <- R$feat[[id]]$music
  for (nb in n_bands_set) {
    nz <- R$feat[[id]][[paste0("noise", nb)]]
    for (p in c(profiles, "all")) {
      gg <- if (p == "all") NA_real_ else gains
      for (g in gg) {
        m1 <- if (is.na(g)) mus[mus$profile == p, ] else mus[mus$profile == p & mus$gain == g, ]
        n1 <- if (is.na(g)) nz[nz$profile == p, ] else nz[nz$profile == p & nz$gain == g, ]
        for (ft in features) {
          dp_rows[[length(dp_rows) + 1]] <- data.frame(
            sample = id, n_bands = nb, profile = p, gain = g, feature = ft,
            dprime = dprime(m1[[ft]], n1[[ft]]),
            n_aud_music = if (nrow(m1)) m1$n_aud[1] else NA_integer_)
        }
      }
    }
  }
}
DP <- do.call(rbind, dp_rows)
utils::write.csv(DP, file.path(out_dir, "observer_dprime.csv"), row.names = FALSE)

# best-feature d' (capped at 5 for display) ----------------------------------
best_dp <- function(d) {
  d <- d[is.finite(d$dprime), ]
  if (!nrow(d)) return(NA_real_)
  min(5, max(d$dprime))
}

# audibility table --------------------------------------------------------------
aud_rows <- list()
for (id in ids) for (sig in c("music", "noise_file")) for (p in profiles) {
  Lb <- R$Lb[[id]][[sig]]
  aud_rows[[length(aud_rows) + 1]] <- data.frame(
    sample = id, signal = sig, profile = p, detect_gain_db = detect_gain(Lb, p),
    stats::setNames(as.list(vapply(gains, function(g) sum(audible(Lb, g, p)), numeric(1))),
                    paste0("n_aud_", gains)))
}
AUD <- do.call(rbind, aud_rows)
utils::write.csv(AUD, file.path(out_dir, "audibility.csv"), row.names = FALSE)

# descriptive table ------------------------------------------------------------
desc_rows <- list()
for (id in ids) for (sig in names(R$desc[[id]])) {
  d <- R$desc[[id]][[sig]]
  desc_rows[[length(desc_rows) + 1]] <- data.frame(
    sample = id, signal = sig, rms_dbfs = d$rms_dbfs, peak_dbfs = d$peak_dbfs,
    crest_db = d$crest_db, flat_third_db = d$flat_third_db, flat_fine_db = d$flat_fine_db,
    fine_sd_db = d$fine_sd, fine_p2v_db = d$fine_p2v, fine_peaks_per_khz = d$fine_peaks_khz,
    periodicity = d$periodicity, frame_p5_db = d$fl_p5, frame_min_db = d$fl_min,
    frac_below_m10 = d$frac_m10, frac_below_m20 = d$frac_m20, frac_below_m30 = d$frac_m30,
    env_cv = d$env_cv, quiet10_db_re_rms = d$quiet_rel_db, quiet10_dbfs = d$quiet_db)
}
DESC <- do.call(rbind, desc_rows)
utils::write.csv(DESC, file.path(out_dir, "descriptive.csv"), row.names = FALSE)

# 1/3-octave and 1/12-octave spectral mismatch noise - music ---------------------
mm_rows <- list()
for (id in ids) {
  dm <- R$desc[[id]]$soft
  inr <- fc3 >= 62 & fc3 <= 8100
  for (sig in setdiff(names(R$desc[[id]]), c("soft", "loud"))) {
    dn <- R$desc[[id]][[sig]]
    d3 <- dn$Lb - dm$Lb
    d12 <- dn$ltas12$db - dm$ltas12$db
    in12 <- dm$ltas12$f >= 62 & dm$ltas12$f <= 9500
    # ratio of high-resolution spectra at 1/12 octave smoothing
    mm_rows[[length(mm_rows) + 1]] <- data.frame(
      sample = id, noise = sig,
      third_mean_abs_db = mean(abs(d3[inr])), third_max_abs_db = max(abs(d3[inr])),
      twelfth_mean_abs_db = mean(abs(d12[in12]), na.rm = TRUE),
      twelfth_max_abs_db = max(abs(d12[in12]), na.rm = TRUE))
  }
}
MM <- do.call(rbind, mm_rows)
utils::write.csv(MM, file.path(out_dir, "spectral_mismatch.csv"), row.names = FALSE)

# seed-1 z-scores (template concern) ----------------------------------------------
z_rows <- list()
for (id in ids) {
  nz <- R$feat[[id]]$noise16
  nz <- nz[nz$profile == "all", ]
  agg <- stats::aggregate(nz[features], list(seed = nz$seed), mean, na.rm = TRUE)
  mus <- R$feat[[id]]$music
  mus <- mus[mus$profile == "all", ]
  for (ft in features) {
    v <- agg[[ft]]
    z_rows[[length(z_rows) + 1]] <- data.frame(
      sample = id, feature = ft, music = mean(mus[[ft]], na.rm = TRUE),
      noise_mean = mean(v), noise_sd = stats::sd(v), seed1 = v[agg$seed == 1],
      z_seed1 = (v[agg$seed == 1] - mean(v)) / stats::sd(v),
      z_music = (mean(mus[[ft]], na.rm = TRUE) - mean(v)) / stats::sd(v))
  }
}
ZS <- do.call(rbind, z_rows)
utils::write.csv(ZS, file.path(out_dir, "seed1_zscores.csv"), row.names = FALSE)

# join / onset ---------------------------------------------------------------------
join_rows <- list()
g_join <- -20
for (id in ids) {
  lo <- S[[id]]$loud$x
  m <- S[[id]]$soft$x
  nzf <- S[[id]]$noise$x
  tail_l <- tail(lo, 13230)
  tl <- seg_levels(tail_l)
  rmsdb <- function(x) 20 * log10(sqrt(mean(x^2)))
  for (sig in c("music", "noise_file")) {
    y <- if (sig == "music") m else nzf
    head_y <- head(y, 13230)
    hl <- seg_levels(head_y)
    inr <- fc3 >= 125 & fc3 <= 8100
    shape <- function(v) v[inr] - mean(v[inr])
    join_rows[[length(join_rows) + 1]] <- data.frame(
      sample = id, signal = sig, gain_db = g_join,
      loud_tail_rms_dbfs = rmsdb(tail_l), soft_head_rms_dbfs = rmsdb(head_y) + g_join,
      step_db = rmsdb(head_y) + g_join - rmsdb(tail_l),
      head100_re_body_db = rmsdb(head(y, 4410)) - rmsdb(y),
      shape_dist_db = sqrt(mean((shape(tl) - shape(hl))^2)),
      shape_cor = stats::cor(shape(tl), shape(hl)))
  }
}
JN <- do.call(rbind, join_rows)
utils::write.csv(JN, file.path(out_dir, "join_onset.csv"), row.names = FALSE)

coh_med <- vapply(R$coh, function(m) stats::median(m[fc3 >= 250 & fc3 <= 4000, ]), numeric(1))
utils::write.csv(data.frame(comparison = names(coh_med), median_carrier_coherence = coh_med),
                 file.path(out_dir, "carrier_coherence.csv"), row.names = FALSE)

# ---- figures --------------------------------------------------------------------

col <- c(music = "#1f78b4", loud = "grey35", noise16 = "#e31a1c", noise32 = "#ff7f00",
         noise48 = "#33a02c")
png_dev <- function(name, w, h) {
  grDevices::png(file.path(out_dir, name), width = w, height = h, res = 110)
}
logx <- function(xlim) list(xlim = xlim, log = "x")
ftick <- c(100, 200, 500, 1000, 2000, 5000, 10000)

# Fig 1: spectra
png_dev("fig1_spectra.png", 1500, 1200)
op <- graphics::par(mfrow = c(3, 3), mar = c(4, 4, 2.5, 1), cex = 0.85)
for (id in ids) {
  d <- R$desc[[id]]
  yl <- range(unlist(lapply(c("soft", "noise16_s1", "noise48_s1"), function(s) d[[s]]$ltas12$db)),
              finite = TRUE)
  plot(d$soft$ltas12$f, d$soft$ltas12$db, type = "l", log = "x", col = col["music"], lwd = 2,
       xlim = c(50, 12000), ylim = c(max(yl) - 70, max(yl) + 2), xaxt = "n",
       xlab = "Frequency (Hz)", ylab = "Power density (dB re FS, 1/12 oct)",
       main = paste(id, "- long-term spectrum"))
  graphics::axis(1, ftick, ftick)
  graphics::lines(d$noise16_s1$ltas12$f, d$noise16_s1$ltas12$db, col = col["noise16"], lwd = 1.5)
  graphics::lines(d$noise48_s1$ltas12$f, d$noise48_s1$ltas12$db, col = col["noise48"], lwd = 1.5)
  graphics::abline(v = c(64, 10000), lty = 3, col = "grey60")
  if (id == ids[1]) graphics::legend("topright", c("music (soft)", "noise 16 bands", "noise 48 bands"),
                                     col = col[c("music", "noise16", "noise48")], lwd = 2, bty = "n")
  # fine structure zoom, fine PSD (Welch, 5.4 Hz)
  zl <- c(150, 1500)
  pm <- d$soft$psd
  pn <- d$noise16_s1$psd
  p48 <- d$noise48_s1$psd
  sel <- pm$freq >= zl[1] & pm$freq <= zl[2]
  yy <- db(pm$power[sel])
  plot(pm$freq[sel], yy, type = "l", col = col["music"], lwd = 1,
       ylim = c(max(yy) - 50, max(yy) + 2), xlab = "Frequency (Hz)",
       ylab = "Power (dB re FS, 5.4 Hz bins)", main = "fine structure, 150-1500 Hz")
  graphics::lines(pn$freq[sel], db(pn$power[sel]), col = col["noise16"], lwd = 1)
  graphics::lines(p48$freq[sel], db(p48$power[sel]), col = col["noise48"], lwd = 1)
  # residual vs smooth envelope
  rm <- smooth_resid(pm)
  rn <- smooth_resid(pn)
  r48 <- smooth_resid(p48)
  sl <- pm$freq >= 100 & pm$freq <= 5000
  hist_breaks <- seq(-60, 40, by = 2)
  hm <- graphics::hist(pmax(-59, pmin(39, rm$r[sl])), breaks = hist_breaks, plot = FALSE)
  hn <- graphics::hist(pmax(-59, pmin(39, rn$r[sl])), breaks = hist_breaks, plot = FALSE)
  h48 <- graphics::hist(pmax(-59, pmin(39, r48$r[sl])), breaks = hist_breaks, plot = FALSE)
  plot(hm$mids, hm$density, type = "s", col = col["music"], lwd = 2, xlim = c(-30, 25),
       xlab = "Deviation from smoothed spectrum (dB)", ylab = "Density",
       main = sprintf("SD: music %.1f, noise16 %.1f, noise48 %.1f dB", rm$sd, rn$sd, r48$sd))
  graphics::lines(hn$mids, hn$density, type = "s", col = col["noise16"], lwd = 2)
  graphics::lines(h48$mids, h48$density, type = "s", col = col["noise48"], lwd = 2)
}
graphics::par(op)
grDevices::dev.off()

# Fig 2: audibility maps
png_dev("fig2_audibility.png", 1500, 1450)
op <- graphics::par(mfrow = c(3, 3), mar = c(4, 4.5, 2.5, 1), cex = 0.85)
gg <- seq(-45, 15, by = 1)
for (p in profiles) for (id in ids) {
  Lm <- R$Lb[[id]]$music
  Ln <- R$Lb[[id]]$noise_file
  M <- sapply(gg, function(g) {
    am <- audible(Lm, g, p); an <- audible(Ln, g, p)
    ifelse(am & an, 1, ifelse(am & !an, 2, ifelse(!am & an, 3, 0)))
  })
  graphics::image(gg, seq_len(nb3), t(M)[, , drop = FALSE] * 1, zlim = c(0, 3),
                  col = c("white", "grey75", "#1f78b4", "#e31a1c"), yaxt = "n",
                  xlab = "Soft gain (dB re file level)", ylab = "1/3-octave band (Hz)",
                  main = sprintf("%s, %s", id, prof_label[p]))
  graphics::axis(2, seq(1, nb3, by = 2), round(fc3[seq(1, nb3, by = 2)]), las = 1)
  graphics::abline(v = c(-35, -10), lty = 2)
  if (p == "normal" && id == ids[1])
    graphics::legend("bottomright", c("neither", "both", "music only", "noise only"),
                     fill = c("white", "grey75", "#1f78b4", "#e31a1c"), bg = "white", cex = 0.9)
}
graphics::par(op)
grDevices::dev.off()

# Fig 3: temporal (frame level distribution, modulation spectra)
png_dev("fig3_temporal.png", 1500, 1600)
op <- graphics::par(mfrow = c(4, 3), mar = c(4, 4.5, 2.5, 1), cex = 0.85)
for (id in ids) {
  d <- R$desc[[id]]
  plot(NULL, xlim = c(-60, 15), ylim = c(0, 1), xlab = "10-ms frame level re stimulus RMS (dB)",
       ylab = "Cumulative fraction of frames", main = paste(id, "- frame levels"))
  for (nm in c("soft", "noise_file", "loud")) {
    cc <- c(soft = col[["music"]], noise_file = col[["noise16"]], loud = col[["loud"]])[nm]
    graphics::lines(sort(d[[nm]]$fl), seq_along(d[[nm]]$fl) / length(d[[nm]]$fl), col = cc, lwd = 2)
  }
  if (id == ids[1]) graphics::legend("bottomright", c("music (soft)", "noise (shipped)", "loud"),
                                     col = c(col[["music"]], col[["noise16"]], col[["loud"]]), lwd = 2, bty = "n")
}
grp <- list(`<=250 Hz` = fc3 <= 250, `250-1000 Hz` = fc3 > 250 & fc3 <= 1000,
            `1-4 kHz` = fc3 > 1000 & fc3 <= 4000, `4-10 kHz` = fc3 > 4000)
# modulation spectra: rows = band groups, columns = samples
for (g in names(grp)[c(2, 3, 4)]) {
  for (id in ids) {
    d <- R$desc[[id]]
    ym <- colMeans(d$soft$modspec[grp[[g]], , drop = FALSE], na.rm = TRUE)
    yn <- colMeans(d$noise_file$modspec[grp[[g]], , drop = FALSE], na.rm = TRUE)
    yl <- colMeans(d$loud$modspec[grp[[g]], , drop = FALSE], na.rm = TRUE)
    plot(rate_centres, ym, type = "b", log = "xy", pch = 16, col = col["music"], lwd = 2,
         ylim = range(c(ym, yn, yl), finite = TRUE) * c(0.7, 1.4),
         xlab = "Modulation rate (Hz)", ylab = "Envelope depth (rms / mean)",
         main = sprintf("%s, %s", id, g))
    graphics::lines(rate_centres, yn, type = "b", pch = 16, col = col["noise16"], lwd = 2)
  }
}
graphics::par(op)
grDevices::dev.off()

# Fig 4: join / onset and quietest-frame spectrum (recording floor)
png_dev("fig4_join_floor.png", 1500, 1000)
op <- graphics::par(mfrow = c(2, 3), mar = c(4, 4.5, 2.5, 1), cex = 0.85)
fr10 <- function(x) {
  m <- floor(length(x) / 441)
  10 * log10(colMeans(matrix(x[1:(m * 441)], nrow = 441)^2) + 1e-18)
}
for (id in ids) {
  lo <- tail(S[[id]]$loud$x, 22050)
  hm <- head(S[[id]]$soft$x, 22050)
  hn <- head(S[[id]]$noise$x, 22050)
  tl <- seq_along(fr10(lo)) * 10 - 500
  ts <- seq_along(fr10(hm)) * 10
  yl <- c(-100, max(fr10(lo)) + 3)
  plot(tl, fr10(lo), type = "l", col = col["loud"], lwd = 2, xlim = c(-500, 500), ylim = yl,
       xlab = "Time re join (ms)", ylab = "10-ms RMS (dBFS)",
       main = sprintf("%s - join at soft gain %d dB", id, g_join))
  graphics::lines(ts, fr10(hm) + g_join, col = col["music"], lwd = 2)
  graphics::lines(ts, fr10(hn) + g_join, col = col["noise16"], lwd = 2)
  graphics::abline(v = 0, lty = 3)
  if (id == ids[1]) graphics::legend("topright", c("loud (end)", "music (start)", "noise (start)"),
                                     col = c(col[["loud"]], col[["music"]], col[["noise16"]]), lwd = 2, bty = "n")
}
for (id in ids) {
  d <- R$desc[[id]]
  plot(fc3, d$soft$Lb, type = "b", log = "x", pch = 16, col = col["music"], xaxt = "n",
       ylim = c(-110, max(d$soft$Lb) + 3), xlab = "1/3-octave band (Hz)",
       ylab = "Band level (dBFS)", main = paste(id, "- quietest 10 % of frames"))
  graphics::axis(1, ftick, ftick)
  graphics::lines(fc3, d$soft$Lq, type = "b", pch = 1, col = col["music"], lty = 2)
  graphics::lines(fc3, d$noise_file$Lb, type = "b", pch = 16, col = col["noise16"])
  graphics::lines(fc3, d$noise_file$Lq, type = "b", pch = 1, col = col["noise16"], lty = 2)
  if (id == ids[1]) graphics::legend("bottomleft", c("music, whole", "music, quietest 10 %",
                                                    "noise, whole", "noise, quietest 10 %"),
                                     col = c(col[["music"]], col[["music"]], col[["noise16"]], col[["noise16"]]),
                                     lty = c(1, 2, 1, 2), pch = c(16, 1, 16, 1), bty = "n", cex = 0.9)
}
graphics::par(op)
grDevices::dev.off()

# Observer summaries ------------------------------------------------------------------
fgroups <- list(spectral = c("fs_sd", "flat"), temporal = c("crest", "p10", "mod_slow", "mod_fast"),
                any = features)
grp_dp <- function(d, fts) {
  d <- d[d$feature %in% fts, ]
  v <- d$dprime[is.finite(d$dprime)]
  if (!length(v)) NA_real_ else min(5, max(v))
}
os_rows <- list()
for (id in ids) for (nb in n_bands_set) for (p in profiles) for (gname in names(fgroups)) {
  for (g in gains) {
    d <- DP[DP$sample == id & DP$n_bands == nb & DP$profile == p & DP$gain == g, ]
    na <- if (nrow(d)) d$n_aud_music[1] else NA
    v <- grp_dp(d, fgroups[[gname]])
    os_rows[[length(os_rows) + 1]] <- data.frame(
      sample = id, n_bands = nb, profile = p, group = gname, gain = g,
      n_audible_bands = na, dprime = if (is.na(v) && isTRUE(na == 0)) 0 else v)
  }
}
OS <- do.call(rbind, os_rows)
utils::write.csv(OS, file.path(out_dir, "observer_summary.csv"), row.names = FALSE)

# Fig 5: observer d' vs gain (16 bands)
png_dev("fig5_observer.png", 1500, 1450)
op <- graphics::par(mfrow = c(3, 3), mar = c(4, 4.5, 2.5, 1), cex = 0.85)
fcol <- c(fs_sd = "#6a3d9a", flat = "#cab2d6", crest = "#b15928", p10 = "#fdbf6f",
          mod_slow = "#33a02c", mod_fast = "#b2df8a")
for (p in profiles) for (id in ids) {
  plot(NULL, xlim = c(-40, 10), ylim = c(0, 5), xlab = "Soft gain (dB re file level)",
       ylab = "d' music vs noise (window-based)",
       main = sprintf("%s, %s", id, prof_label[p]))
  graphics::rect(-35, -1, -10, 6, col = grDevices::adjustcolor("grey70", 0.25), border = NA)
  for (ft in features) {
    d <- DP[DP$sample == id & DP$n_bands == 16 & DP$profile == p & DP$feature == ft, ]
    d <- d[order(d$gain), ]
    y <- ifelse(is.na(d$dprime) & d$n_aud_music == 0, 0, pmin(5, d$dprime))
    graphics::lines(d$gain, y, col = fcol[ft], lwd = 1.5, type = "o", pch = 16, cex = 0.6)
  }
  b <- OS[OS$sample == id & OS$n_bands == 16 & OS$profile == p & OS$group == "any", ]
  graphics::lines(b$gain, b$dprime, col = "black", lwd = 3)
  graphics::abline(h = 1, lty = 3)
  graphics::abline(v = AUD$detect_gain_db[AUD$sample == id & AUD$signal == "music" & AUD$profile == p],
                   lty = 2, col = "red")
  if (p == "normal" && id == ids[1])
    graphics::legend("topleft", c(features, "best (max)"), col = c(fcol, "black"), lwd = c(rep(1.5, 6), 3),
                     bty = "n", cex = 0.8)
}
graphics::par(op)
grDevices::dev.off()

# Fig 6: effect of the number of vocoder channels
png_dev("fig6_channels.png", 1500, 1900)
op <- graphics::par(mfrow = c(4, 3), mar = c(4, 4.5, 2.5, 1), cex = 0.85)
ccol <- c(`16` = "#e31a1c", `32` = "#ff7f00", `48` = "#33a02c")
for (p in profiles) for (id in ids) {
  plot(NULL, xlim = c(-40, 10), ylim = c(0, 5), xlab = "Soft gain (dB re file level)",
       ylab = "best-feature d'", main = sprintf("%s, %s", id, prof_label[p]))
  graphics::rect(-35, -1, -10, 6, col = grDevices::adjustcolor("grey70", 0.25), border = NA)
  for (nb in n_bands_set) {
    b <- OS[OS$sample == id & OS$n_bands == nb & OS$profile == p & OS$group == "any", ]
    graphics::lines(b$gain, b$dprime, col = ccol[as.character(nb)], lwd = 2.5, type = "o", pch = 16, cex = 0.6)
  }
  graphics::abline(h = 1, lty = 3)
  if (p == "normal" && id == ids[1])
    graphics::legend("topleft", paste(n_bands_set, "bands"), col = ccol, lwd = 2.5, bty = "n")
}
for (id in ids) {
  m <- MM[MM$sample == id & MM$noise %in% c("noise16_s1", "noise32_s1", "noise48_s1"), ]
  bp <- graphics::barplot(m$twelfth_mean_abs_db, names.arg = c("16", "32", "48"), col = ccol,
                          ylim = c(0, max(MM$twelfth_mean_abs_db) * 1.2), xlab = "Vocoder bands",
                          ylab = "Mean |noise - music| (dB), 1/12-oct LTAS", main = paste(id, "- spectral mismatch"))
}
graphics::par(op)
grDevices::dev.off()

# ---- console summary --------------------------------------------------------------------
options(width = 200)
cat("\nspl_off (dBFS -> dB SPL, unweighted, music spectrum):", round(spl_off, 1), " A-weight delta:", round(dA, 1), "\n")
cat("\nAudibility (detection point = gain at which first band is audible):\n")
print(AUD[, c("sample", "signal", "profile", "detect_gain_db")], digits = 3)
cat("\nDescriptive:\n")
print(DESC, digits = 3)
cat("\nSpectral mismatch:\n")
print(MM, digits = 3)
cat("\nBest-feature d' by gain (16 bands):\n")
print(stats::reshape(OS[OS$n_bands == 16 & OS$group == "any", c("sample", "profile", "gain", "dprime")],
                     idvar = c("sample", "profile"), timevar = "gain", direction = "wide"), digits = 2)
cat("\nFirst tested gain with best-feature d' >= 1 / >= 2 (16 / 32 / 48 bands), and detection-point gain of the music:\n")
em <- list()
for (id in ids) for (p in profiles) for (nb in n_bands_set) for (grp_name in c("any", "spectral", "temporal")) {
  b <- OS[OS$sample == id & OS$n_bands == nb & OS$profile == p & OS$group == grp_name, ]
  b <- b[order(b$gain), ]
  em[[length(em) + 1]] <- data.frame(
    sample = id, profile = p, n_bands = nb, group = grp_name,
    detect_gain = AUD$detect_gain_db[AUD$sample == id & AUD$signal == "music" & AUD$profile == p],
    first_d1 = if (any(b$dprime >= 1, na.rm = TRUE)) min(b$gain[which(b$dprime >= 1)]) else NA,
    first_d2 = if (any(b$dprime >= 2, na.rm = TRUE)) min(b$gain[which(b$dprime >= 2)]) else NA)
}
EM <- do.call(rbind, em)
utils::write.csv(EM, file.path(out_dir, "cue_emergence.csv"), row.names = FALSE)
print(EM[EM$group == "any", ], digits = 3)
cat("\nSeed-1 z-scores (16 bands):\n")
print(ZS, digits = 3)
cat("\nJoin:\n")
print(JN, digits = 3)
cat("\nCarrier coherence (median over 250 Hz - 4 kHz bands):\n")
print(coh_med, digits = 3)
cat("\nDONE\n")
