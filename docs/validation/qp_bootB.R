F <- "C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files"
set.seed(1)
for (thr in c(-30, -12, 0)) {
  x <- readRDS(file.path(F, sprintf("partB_%s_0.5.rds", thr)))
  for (n in c(20, 30, 40)) {
    r <- x$R$mean[x$R$trial == n] - thr; p <- x$P$ref_mean[x$P$trial == n] - thr
    rm <- function(v) sqrt(mean(v^2))
    ratio <- replicate(4000, rm(sample(p, replace = TRUE)) / rm(sample(r, replace = TRUE)))
    cat(sprintf("thr %4g n=%d RMSE py/R = %.2f  (95%% bootstrap CI %.2f-%.2f) | bias diff %.2f\n",
                thr, n, rm(p) / rm(r), quantile(ratio, .025), quantile(ratio, .975), mean(p) - mean(r)))
  }
}
