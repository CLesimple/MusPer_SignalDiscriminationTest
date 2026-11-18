source("C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files/qp_common.R")
args <- commandArgs(TRUE); thr <- as.numeric(args[1]); slope <- as.numeric(args[2])
n_runs <- as.integer(args[3]); n_trials <- 40
set.seed(100 + round(thr))
r <- lapply(seq_len(n_runs), function(i) { d <- run_r(thr, slope, 0.02, 0.5, 0.02, -60, 20, n_trials); d$run <- i; d })
R <- do.call(rbind, r)
fo <- file.path(F, sprintf("partB_py_%s_%s.csv", thr, slope))
system2(PY, c(file.path(F, "qp_ref.py"), "closed", shQuote(fo), n_runs, n_trials, thr, slope,
              0.02, 0.5, 0.02, -60, 20, 7 + round(abs(thr))))
P <- read.csv(fo)
saveRDS(list(R = R, P = P, thr = thr, slope = slope), file.path(F, sprintf("partB_%s_%s.rds", thr, slope)))
stat <- function(x, thr) c(bias = mean(x - thr), sd = sd(x), rmse = sqrt(mean((x - thr)^2)))
cat(sprintf("\n=== PART B  true thr %g dB, slope %g, %d runs ===\n", thr, slope, n_runs))
for (n in c(10, 15, 20, 30, 40)) {
  a <- stat(R$mean[R$trial == n], thr); b <- stat(P$ref_mean[P$trial == n], thr)
  cat(sprintf("n=%2d  R: bias %+5.2f SD %4.2f RMSE %4.2f | PY: bias %+5.2f SD %4.2f RMSE %4.2f\n",
              n, a[1], a[2], a[3], b[1], b[2], b[3]))
}
cat(sprintf("mean posterior SD at n=20: R %.2f PY %.2f ; at n=40: R %.2f PY %.2f\n",
            mean(R$sd[R$trial == 20]), mean(P$ref_sd[P$trial == 20]),
            mean(R$sd[R$trial == 40]), mean(P$ref_sd[P$trial == 40])))
