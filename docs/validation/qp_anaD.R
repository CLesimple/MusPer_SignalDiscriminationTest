F <- "C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files"
options(width = 220)
for (task in c("recognition", "detection")) {
  fn <- file.path(F, sprintf("partD_%s.csv", task)); if (!file.exists(fn)) next
  D <- read.csv(fn)
  keys <- if (task == "recognition") c("thr", "slope", "lapse", "adaptive") else c("slope", "lapse", "fa", "adaptive")
  g <- split(D, D[keys], drop = TRUE)
  r <- do.call(rbind, lapply(g, function(x) {
    thr <- x$thr[1]; e <- x$est - thr
    data.frame(x[1, c("thr", "slope", "lapse", if (task == "detection") "fa", "adaptive")],
               n_mean = mean(x$n), crit = 100 * mean(x$reason == "criterion"),
               bias = mean(e), sd = sd(e), rmse = sqrt(mean(e^2)),
               post_sd = mean(x$sd), cover = 100 * mean(x$cover),
               fa_obs = if (task == "detection") mean(x$fa_obs, na.rm = TRUE) else NA,
               guess = if (task == "detection") mean(x$guess_used, na.rm = TRUE) else NA)
  }))
  r <- r[order(r$thr, r$slope, r$lapse, if (task == "detection") r$fa else rep(0, nrow(r)), r$adaptive), ]
  num <- sapply(r, is.numeric); r[num] <- lapply(r[num], round, 2)
  cat("\n=====", task, "=====\n"); print(r, row.names = FALSE)
  write.csv(r, file.path(F, sprintf("partD_%s_summary.csv", task)), row.names = FALSE)
}
