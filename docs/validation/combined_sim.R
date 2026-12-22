# Simulations behind docs/combined_mode.md (detect-then-recognise mode).
#   Rscript docs/validation/combined_sim.R <A|B> <N> <workers> <out.csv>
# Run from the package root (needs pkgload). Set DET_FA=1 to use the shipped
# short-detection guess smoothing c(0.5, 9.5) in experiment B (otherwise the
# single-task c(0.5, 0.5)).
#  A: detection with 10-40 items, different catch rates / guess smoothing.
#  B: detection (10 items) then recognition (30 items) with a flat prior vs.
#     informative / deliberately wrong priors built from the detection result.
args <- commandArgs(TRUE)
exper <- args[1]; N <- as.integer(args[2]); nw <- as.integer(args[3])
out <- if (length(args) >= 4) args[4] else NULL
pkg <- normalizePath(Sys.getenv("MUSPER_PKG", "."))

init <- function(pkg) {
  suppressMessages(pkgload::load_all(pkg, quiet = TRUE))
  NULL
}
ldr <- function(id, type) NULL

run_sess <- function(task, n, obs, catch_rate = 0, fa_prior = c(0.5, 0.5),
                     prior = NULL) {
  s <- session_new("S", "c", "a", task = task, engine = "questplus",
                   n_trials = n, catch_rate = catch_rate,
                   stimulus_loader = ldr, fa_prior = fa_prior,
                   priors = if (is.null(prior)) NULL else list(a = prior))
  while (!is.null(tr <- session_next(s))) {
    session_answer(s, .observer_response(obs, task, tr, s$cfg$labels))
  }
  session_results(s)$summary
}

variants_A <- list(
  current_10_20 = list(n = 10, cr = 0.2, fa = c(0.5, 0.5)),
  fixed005_10_20 = list(n = 10, cr = 0.2, fa = c(50, 950)),
  shrink_10_20 = list(n = 10, cr = 0.2, fa = c(0.5, 9.5)),
  current_10_30 = list(n = 10, cr = 0.3, fa = c(0.5, 0.5)),
  shrink_10_30 = list(n = 10, cr = 0.3, fa = c(0.5, 9.5)),
  current_15_20 = list(n = 15, cr = 0.2, fa = c(0.5, 0.5)),
  current_40_20 = list(n = 40, cr = 0.2, fa = c(0.5, 0.5))
)

job_A <- function(j) {
  set.seed(j$seed)
  v <- variants_A[[j$variant]]
  obs <- simulate_detection_observer(j$thr, j$slope, 0.02, j$fa_rate)
  s <- run_sess("detection", v$n, obs, v$cr, v$fa)
  data.frame(j[c("variant", "thr", "slope", "fa_rate", "seed")],
             est = s$threshold_db, sd = s$threshold_sd, lo = s$ci_lo,
             hi = s$ci_hi, n_catch = s$n_catch, guess = s$guess_used)
}

# c(offset, sd[, max_detection_sd]); NULL = flat prior
prior_variants <- list(
  flat = NULL,
  off4_sd8 = c(4, 8),
  off4_sd8_nogate = c(4, 8, 1e3),
  off4_sd5 = c(4, 5),
  off4_sd12 = c(4, 12),
  off4_sd16 = c(4, 16),
  wrong_m15 = c(-15, 8),
  wrong_p25 = c(25, 8)
)

job_B <- function(j) {
  set.seed(j$seed)
  dobs <- simulate_detection_observer(j$dthr, j$slope, 0.02, j$fa_rate)
  dfa <- if (nzchar(Sys.getenv("DET_FA"))) c(0.5, 9.5) else c(0.5, 0.5)
  ds <- run_sess("detection", 10, dobs, 0.2, dfa)
  rthr <- j$dthr + j$offset
  rows <- lapply(names(prior_variants), function(pn) {
    pv <- prior_variants[[pn]]
    p <- if (is.null(pv)) NULL else
      musper_recognition_prior(ds, offset = pv[1], sd = pv[2],
                               max_detection_sd = if (length(pv) > 2) pv[3] else 6)
    set.seed(j$seed + 1e6)  # same recognition responses stream for all priors
    robs <- simulate_observer(rthr, j$slope, 0.02, 0.5)
    rs <- run_sess("recognition", 30, robs, 0, prior = p)
    data.frame(j[c("dthr", "offset", "slope", "fa_rate", "seed")],
               prior = pn, prior_used = !is.null(p) && p$used,
               det_est = ds$threshold_db, det_sd = ds$threshold_sd,
               rthr = rthr, est = rs$threshold_db, sd = rs$threshold_sd,
               lo = rs$ci_lo, hi = rs$ci_hi)
  })
  do.call(rbind, rows)
}

cl <- parallel::makeCluster(nw)
on.exit(parallel::stopCluster(cl))
parallel::clusterCall(cl, init, pkg)
parallel::clusterExport(cl, c("ldr", "run_sess", "variants_A", "job_A",
                              "prior_variants", "job_B"))

if (exper == "A") {
  g <- expand.grid(variant = names(variants_A), thr = c(-30, -22),
                   slope = c(0.5, 0.75), fa_rate = c(0, 0.05, 0.15),
                   rep = seq_len(N), stringsAsFactors = FALSE)
  g$seed <- 1000 + as.integer(factor(paste(g$thr, g$slope, g$fa_rate))) * 100000 + g$rep
  res <- parallel::parLapplyLB(cl, split(g, seq_len(nrow(g))), job_A)
} else {
  g <- expand.grid(dthr = c(-30, -25), offset = c(-5, 0, 5, 10, 15),
                   slope = c(0.5, 0.75), fa_rate = c(0.05, 0.15),
                   rep = seq_len(N))
  g$seed <- 5000 + seq_len(nrow(g))
  res <- parallel::parLapplyLB(cl, split(g, seq_len(nrow(g))), job_B)
}
res <- do.call(rbind, res)
if (!is.null(out)) utils::write.csv(res, out, row.names = FALSE)
cat("done", nrow(res), "rows\n")
