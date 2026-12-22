# Summary of docs/validation/detection_guess_sim.R output.
#   Rscript docs/validation/detection_guess_ana.R <sim.csv>
# Columns: g = detection guess of the engine, fa = the virtual listener's real
# false-alarm rate, det_est/l80_est = detection estimates, rec_est = recognition
# threshold, rthr_mid / dthr / l80_true = truth.
args <- commandArgs(TRUE)
d <- read.csv(args[1])
d$det_err <- d$det_est - d$dthr
d$l80_err <- d$l80_est - d$l80_true
d$rec_err <- d$rec_est - d$rthr_mid
d$cover <- d$rec_lo <= d$rthr_mid & d$rthr_mid <= d$rec_hi
d$floor_err <- ifelse(d$floor_applied, d$floor_db - d$dthr, NA)
d$below <- d$floor_applied & d$floor_db < d$dthr - 3  # floor well below truth
agg <- function(x) c(
  n = nrow(x),
  det_bias = mean(x$det_err), det_rmse = sqrt(mean(x$det_err^2)),
  l80_bias = mean(x$l80_err), l80_rmse = sqrt(mean(x$l80_err^2)),
  floor_vs_dthr = mean(x$floor_err, na.rm = TRUE),
  floor_low3 = mean(x$below),
  prior_used = mean(x$prior_used),
  rec_bias = mean(x$rec_err), rec_sd = sd(x$rec_err),
  rec_rmse = sqrt(mean(x$rec_err^2)), cover = mean(x$cover),
  floor_hit = mean(x$floor_hit), released = mean(x$floor_released))
show <- function(by, label) {
  cat("\n==", label, "==\n")
  r <- do.call(rbind, lapply(split(d, d[by], drop = TRUE), agg))
  print(round(r, 2))
}
show(c("fa", "g"), "by listener false-alarm rate (fa) and engine guess (g)")
show(c("g"), "by engine guess (all listeners)")
d2 <- d[d$fa %in% c(0, 0.02), ]
cat("\nListeners with fa <= 0.02 only:\n")
print(round(do.call(rbind, lapply(split(d2, d2$g), agg)), 2))
