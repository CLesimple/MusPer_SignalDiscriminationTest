.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
suppressMessages(pkgload::load_all("C:/Users/11clesimple/.copilot/repos/copilot-worktrees/MusPer_SignalDiscriminationTest/clesimple-automatic-fishstick", quiet = TRUE))
F <- "C:/Users/11clesimple/.copilot/session-state/60a9783b-8ea3-4d20-a481-146767b9cb15/files"
PY <- file.path(Sys.getenv("TEMP"), "qp_venv/Scripts/python.exe")

# expected entropy per candidate level (copy of engine's internal calculation)
qp_entropy <- function(engine) {
  post <- exp(engine$log_post - max(engine$log_post)); post <- post / sum(post)
  vapply(seq_along(engine$levels), function(j) {
    p_c <- engine$pc[, j]
    pcor <- sum(post * p_c)
    pc_ <- post * p_c; pi_ <- post * (1 - p_c)
    if (sum(pc_) > 0) pc_ <- pc_ / sum(pc_)
    if (sum(pi_) > 0) pi_ <- pi_ / sum(pi_)
    h <- function(p) { p <- p[p > 0]; -sum(p * log(p)) }
    pcor * h(pc_) + (1 - pcor) * h(pi_)
  }, numeric(1))
}

# one closed-loop run of the REAL R engine; returns per-trial data frame
run_r <- function(true_thr, slope, lapse_true, guess, lapse_eng, lo, hi,
                  n_trials, keep_ent = FALSE) {
  eng <- questplus_new(levels = seq(lo, hi, 1), thresholds = seq(lo, 20, 1),
                       lapse = lapse_eng, guess = guess)
  out <- vector("list", n_trials); ents <- vector("list", n_trials)
  for (t in seq_len(n_trials)) {
    lev <- questplus_next_level(eng)
    if (keep_ent) ents[[t]] <- qp_entropy(eng)
    p <- .musper_pcorrect(lev, true_thr, slope, lapse_true, guess)
    ok <- runif(1) < p
    eng <- questplus_update(eng, lev, ok)
    out[[t]] <- c(trial = t, level = lev, correct = as.integer(ok),
                  mean = questplus_threshold(eng)$threshold,
                  sd = questplus_sd(eng))
  }
  d <- as.data.frame(do.call(rbind, out))
  if (keep_ent) attr(d, "ent") <- ents
  d
}
