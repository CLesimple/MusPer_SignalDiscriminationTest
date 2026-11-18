F <- "C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files"
options(width = 200)
fs <- list.files(F, pattern = "^partC_(rec|det)_.*csv$", full.names = TRUE)
D <- do.call(rbind, lapply(fs, read.csv))
D$grid <- sprintf("%g..%g", D$lo, D$hi)
agg <- function(x) data.frame(
  runs = nrow(x),
  bias20 = mean(x$e20 - x$thr[1]), rmse20 = sqrt(mean((x$e20 - x$thr[1])^2)),
  bias40 = mean(x$e40 - x$thr[1]), rmse40 = sqrt(mean((x$e40 - x$thr[1])^2)),
  stop_med = median(x$stop_n), stop_mean = mean(x$stop_n), capped = 100 * mean(x$capped),
  stop_bias = mean(x$stop_est - x$thr[1]), stop_rmse = sqrt(mean((x$stop_est - x$thr[1])^2)),
  cover = 100 * mean(x$cover), ms_next = mean(x$ms_next))
out <- do.call(rbind, lapply(split(D, list(D$kind, D$grid, D$thr), drop = TRUE), agg))
keys <- do.call(rbind, strsplit(rownames(out), "\\."))
out <- cbind(kind = sub("^([a-z]+)\\..*", "\\1", rownames(out)), out)
tmp <- unique(D[, c("kind", "grid", "thr")])
res <- do.call(rbind, lapply(seq_len(nrow(tmp)), function(i) {
  x <- D[D$kind == tmp$kind[i] & D$grid == tmp$grid[i] & D$thr == tmp$thr[i], ]
  cbind(tmp[i, ], agg(x))
}))
res <- res[order(res$kind, res$thr, res$grid), ]
num <- sapply(res, is.numeric); res[num] <- lapply(res[num], round, 2)
print(res, row.names = FALSE)
write.csv(res, file.path(F, "partC_summary.csv"), row.names = FALSE)
cat("\n-- overall per grid (all true thresholds inside the grid's range) --\n")
for (k in c("rec", "det")) {
  x <- D[D$kind == k, ]
  for (g in unique(x$grid)) {
    lo <- x$lo[x$grid == g][1]; hi <- x$hi[x$grid == g][1]
    y <- x[x$grid == g & x$thr > lo + 5 & x$thr < hi - 5, ]
    cat(sprintf("%s grid %-9s (thr within +5 dB of edges excluded) runs=%d stop_mean=%.1f capped=%.0f%% stop_rmse=%.2f rmse40=%.2f cover=%.0f%% ms/next=%.1f\n",
                k, g, nrow(y), mean(y$stop_n), 100 * mean(y$capped),
                sqrt(mean((y$stop_est - y$thr)^2)), sqrt(mean((y$e40 - y$thr)^2)),
                100 * mean(y$cover), mean(y$ms_next)))
  }
}
