source("C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files/qp_common.R")
# Part D: end-to-end sensitivity through the real session API (stop rule + detection refit)
a <- commandArgs(TRUE); task <- a[1]; n_runs <- as.integer(a[2])
set.seed(11)
loader <- function(id, type) NULL
one <- function(task, thr, slope, lapse, fa, adaptive) {
  obs <- if (task == "recognition") simulate_observer(thr, slope, lapse) else
    simulate_detection_observer(thr, slope, lapse, fa_rate = fa)
  s <- session_new("S", "c", "a", task = task, engine = "questplus", n_trials = 40,
                   catch_rate = 0.2, stimulus_loader = loader,
                   adaptive_stop = adaptive, stop_sd = 2, min_trials = 20)
  while (!is.null(trial <- session_next(s))) {
    session_answer(s, MusPerDiscrimination:::.observer_response(obs, task, trial, s$cfg$labels))
  }
  r <- session_results(s)$summary
  data.frame(n = r$n_trials, est = r$threshold_db, sd = r$threshold_sd,
             cover = r$ci_lo <= thr && thr <= r$ci_hi, reason = r$stop_reason,
             fa_obs = r$fa_rate, guess_used = r$guess_used, n_catch = r$n_catch)
}
grid <- if (task == "recognition") {
  g <- expand.grid(thr = c(-12, -30), slope = c(0.1, 0.15, 0.2, 0.5, 1, 1.5, 2),
                   lapse = c(0, 0.02, 0.05), fa = NA_real_)
  g
} else {
  expand.grid(thr = -40, slope = c(0.1, 0.2, 0.5, 1.5), lapse = c(0, 0.02, 0.05),
              fa = c(0, 0.05, 0.15))
}
rows <- list()
for (i in seq_len(nrow(grid))) for (ad in c(TRUE, FALSE)) for (r in seq_len(n_runs)) {
  g <- grid[i, ]
  d <- suppressWarnings(one(task, g$thr, g$slope, g$lapse, g$fa, ad))
  rows[[length(rows) + 1]] <- cbind(task = task, g, adaptive = ad, run = r, d)
}
D <- do.call(rbind, rows)
write.csv(D, file.path(F, sprintf("partD_%s.csv", task)), row.names = FALSE)
cat("done", task, nrow(D), "\n")
