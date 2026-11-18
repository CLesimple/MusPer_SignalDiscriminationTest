source("C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files/qp_common.R")
# Part C: grid width / stopping rule. args: kind(rec|det) lo hi n_runs slope lapse_true lapse_eng
a <- commandArgs(TRUE)
kind <- a[1]; lo <- as.numeric(a[2]); hi <- as.numeric(a[3]); n_runs <- as.integer(a[4])
slope <- as.numeric(a[5]); lapse_true <- as.numeric(a[6]); lapse_eng <- as.numeric(a[7])
tag <- if (length(a) >= 8) a[8] else "C"
guess <- if (kind == "rec") 0.5 else 0.05
true_set <- if (kind == "rec") c(-55, -45, -35, -25, -15, -8, -2, 3, 8, 12, 16) else
  c(-75, -60, -45, -30, -15, -5, 3, 8)
set.seed(7)
rows <- list()
for (thr in true_set) for (r in seq_len(n_runs)) {
  eng <- questplus_new(levels = seq(lo, hi, 1), thresholds = seq(lo, hi, 1),
                       slopes = c(0.2, 0.35, 0.5, 0.75, 1), lapse = lapse_eng, guess = guess)
  tnext <- 0; stop_n <- NA; stop_est <- NA; stop_sd <- NA; est <- numeric(40); sds <- numeric(40)
  cover_stop <- NA
  for (t in 1:40) {
    t0 <- proc.time()[3]; lev <- questplus_next_level(eng); tnext <- tnext + proc.time()[3] - t0
    ok <- runif(1) < .musper_pcorrect(lev, thr, slope, lapse_true, guess)
    eng <- questplus_update(eng, lev, ok)
    th <- questplus_threshold(eng); est[t] <- th$threshold; sds[t] <- questplus_sd(eng)
    if (is.na(stop_n) && t >= 20 && sds[t] <= 2) {
      stop_n <- t; stop_est <- est[t]; stop_sd <- sds[t]
      cover_stop <- th$ci_lo <= thr && thr <= th$ci_hi
    }
  }
  if (is.na(stop_n)) { stop_n <- 40; stop_est <- est[40]; stop_sd <- sds[40]
    th <- questplus_threshold(eng); cover_stop <- th$ci_lo <= thr && thr <= th$ci_hi }
  rows[[length(rows) + 1]] <- data.frame(
    kind = kind, lo = lo, hi = hi, thr = thr, run = r,
    e10 = est[10], e15 = est[15], e20 = est[20], e30 = est[30], e40 = est[40],
    sd20 = sds[20], sd40 = sds[40],
    stop_n = stop_n, stop_est = stop_est, stop_sd = stop_sd, cover = cover_stop,
    capped = stop_n == 40 && sds[40] > 2, ms_next = 1000 * tnext / 40)
}
D <- do.call(rbind, rows)
write.csv(D, file.path(F, sprintf("part%s_%s_%g_%g.csv", tag, kind, lo, hi)), row.names = FALSE)
cat("done", kind, lo, hi, nrow(D), "\n")
