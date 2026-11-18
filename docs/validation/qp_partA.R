source("C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files/qp_common.R")
set.seed(2024)
conds <- data.frame(
  name = c("rec_-12_s0.5", "rec_-30_s0.35", "rec_0_s1", "det_-40_s0.5"),
  thr = c(-12, -30, 0, -40), slope = c(0.5, 0.35, 1, 0.5),
  guess = c(0.5, 0.5, 0.5, 0.05), lo = c(-60, -60, -60, -80), stringsAsFactors = FALSE)
n_runs <- 100; n_trials <- 40
res <- list()
for (ci in seq_len(nrow(conds))) {
  cd <- conds[ci, ]
  runs <- vector("list", n_runs); ent <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    d <- run_r(cd$thr, cd$slope, 0.02, cd$guess, 0.02, cd$lo, 20, n_trials, keep_ent = TRUE)
    ent[[r]] <- attr(d, "ent"); attr(d, "ent") <- NULL
    d$run <- r; d$cond <- cd$name; runs[[r]] <- d
  }
  d <- do.call(rbind, runs)
  inp <- data.frame(run = d$run, trial = d$trial, level = d$level, correct = d$correct,
                    guess = cd$guess, lo = cd$lo, hi = 20, lapse = 0.02)
  fin <- file.path(F, "replay_in.csv"); fout <- file.path(F, "replay_out.csv")
  write.csv(inp, fin, row.names = FALSE)
  system2(PY, c(file.path(F, "qp_ref.py"), "replay", shQuote(fin), shQuote(fout)))
  ref <- read.csv(fout)
  m <- merge(d, ref, by = c("run", "trial"))
  m$cond <- cd$name
  # R's engine choice for trial k is d$level (the level actually presented)
  m$same <- m$level == m$ref_next
  m$d_ent <- NA_real_
  lv <- seq(cd$lo, 20, 1)
  for (i in which(!m$same)) {
    e <- ent[[m$run[i]]][[m$trial[i]]]
    m$d_ent[i] <- e[match(m$ref_next[i], lv)] - min(e)
  }
  res[[ci]] <- m
}
M <- do.call(rbind, res)
saveRDS(M, file.path(F, "partA.rds"))
cat("\n=== PART A: replay agreement (R engine vs python questplus, same responses) ===\n")
for (cn in unique(M$cond)) {
  x <- M[M$cond == cn, ]
  mis <- x[!x$same, ]
  cat(sprintf("%-15s trials=%d  identical level=%.2f%%  mismatches=%d (of which |dEnt|<1e-9: %d, max dEnt=%.2e)  max|dMean|=%.2e  max|dSD|=%.2e\n",
              cn, nrow(x), 100 * mean(x$same), nrow(mis),
              sum(mis$d_ent < 1e-9, na.rm = TRUE), if (nrow(mis)) max(mis$d_ent, na.rm = TRUE) else 0,
              max(abs(x$mean - x$ref_mean)), max(abs(x$sd - x$ref_sd))))
}
