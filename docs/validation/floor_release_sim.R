# Simulation behind docs/floor_release.md: recognition floor (50 % or 80 %
# heard) with a k/15 release rule, in the shipped combined protocol
# (15 detection items, no catch trials, fixed guess 0.05, 25 recognition items).
#   Rscript docs/validation/floor_release_sim.R <N reps per cell> <workers> <out.csv>
# Run from the package root (needs pkgload). Both stages run through the shipped
# code (session_new(), musper_recognition_prior(), musper_recognition_floor(),
# the release rule); only the virtual listener is simulated.
#
# Virtual observer (levels in dB, same axis for everything):
#   heard:       H(L)     = plogis(s_d * (L - dthr))          (dthr = 50 % heard)
#   detection:   P(yes)   = fa + (1 - fa - lapse) * H(L)
#   recognition: P_rec(L) = 0.5 + (0.5 - lapse) * plogis(s_r * (L - rthr_cond))
#                P(correct) = 0.5 + H(L) * (P_rec(L) - 0.5)
#   L80 = dthr + log(4) / s_d;  offset = rthr_cond - L80.
# Truth for the comparison: rthr_mid = level where P(correct) = 0.74, the
# "midpoint" the shipped recognition engine estimates.
# `delta` shifts the detection-derived threshold and L80 before they are used
# for the prior and the floor (delta > 0: detection estimate too high).
args <- commandArgs(TRUE)
N <- as.integer(args[1]); nw <- as.integer(args[2])
out <- if (length(args) >= 3) args[3] else NULL
pkg <- normalizePath(Sys.getenv("MUSPER_PKG", "."))

init <- function(pkg) {
  suppressMessages(pkgload::load_all(pkg, quiet = TRUE))
  NULL
}
ldr <- function(id, type) NULL
LAPSE <- 0.02
N_DET <- 15; N_REC <- 25

run_detection <- function(obs) {
  s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                   n_trials = N_DET, catch_rate = 0, stimulus_loader = ldr,
                   detection_guess = 0.05)
  while (!is.null(tr <- session_next(s))) {
    session_answer(s, .observer_response(obs, "detection", tr, s$cfg$labels))
  }
  session_results(s)$summary
}

run_recognition <- function(p_overall, prior, floor, release) {
  s <- session_new("S", "c", "a", task = "recognition", engine = "questplus",
                   n_trials = N_REC, stimulus_loader = ldr,
                   priors = if (!is.null(prior)) list(a = prior),
                   floors = if (!is.null(floor)) list(a = floor),
                   release = release)
  while (!is.null(tr <- session_next(s))) {
    ok <- stats::runif(1) < p_overall(tr$level_db)
    other <- setdiff(s$cfg$labels, tr$stimulus)
    session_answer(s, if (ok) tr$stimulus else other)
  }
  session_results(s)
}

true_mid <- function(p_overall) {
  stats::uniroot(function(L) p_overall(L) - 0.74, c(-120, 80))$root
}

job <- function(j) {
  set.seed(j$seed)
  dobs <- simulate_detection_observer(j$dthr, j$s_d, LAPSE, j$fa_rate)
  sm <- run_detection(dobs)
  l80_true <- j$dthr + log(4) / j$s_d
  rthr_cond <- l80_true + j$offset
  heard <- function(L) stats::plogis(j$s_d * (L - j$dthr))
  p_overall <- function(L) {
    0.5 + heard(L) * (0.5 + (0.5 - LAPSE) *
                        stats::plogis(j$s_r * (L - rthr_cond)) - 0.5)
  }
  rthr_mid <- true_mid(p_overall)

  sm_s <- sm
  sm_s$threshold_db <- sm$threshold_db + j$delta
  sm_s$l80_db <- sm$l80_db + j$delta
  prior <- musper_recognition_prior(sm_s)

  # method = list(heard = floor heard fraction (absent: no floor), k = release k
  # (absent: no release), step = release step in dB, t50 = lower to the
  # detection threshold as in the first PR #12 version)
  methods <- list(
    flat = list(prior = FALSE),
    prior = list(),
    f80_none = list(heard = 0.8),
    f80_13_t50 = list(heard = 0.8, k = 13, t50 = TRUE),
    f80_12_2 = list(heard = 0.8, k = 12, step = 2),
    f50_none = list(heard = 0.5),
    f50_12_2 = list(heard = 0.5, k = 12, step = 2),
    f50_12_5 = list(heard = 0.5, k = 12, step = 5),
    f50_13_2 = list(heard = 0.5, k = 13, step = 2),
    f50_12_10 = list(heard = 0.5, k = 12, step = 10)
  )
  rows <- lapply(names(methods), function(mn) {
    mt <- methods[[mn]]
    flr <- if (!is.null(mt$heard)) {
      f <- musper_recognition_floor(sm_s, heard = mt$heard,
                                    release_step_db = if (is.null(mt$step)) 0 else mt$step)
      if (isTRUE(mt$t50) && f$applied) {
        f$lowered_db <- min(floor(sm_s$threshold_db), f$db - 1)
      }
      f
    }
    rel <- if (!is.null(mt$k)) list(k = mt$k, n = 15)
    set.seed(j$seed + 1e6)
    r <- run_recognition(p_overall, if (!isFALSE(mt$prior)) prior, flr, rel)
    sr <- r$summary
    h <- heard(r$history$level_db)
    has <- "floor_applied" %in% names(sr)
    data.frame(
      method = mn, fallback = !isTRUE(prior$used),
      est = sr$threshold_db, lo = sr$ci_lo, hi = sr$ci_hi,
      floor_applied = has && sr$floor_applied,
      floor_db = if (has) sr$floor_db else NA_real_,
      p_at_floor = if (has && sr$floor_applied) p_overall(sr$floor_db) else NA_real_,
      floor_released = if (has) sr$floor_released else NA,
      floor_release_correct = if (has) sr$floor_release_correct else NA_integer_,
      floor_hit = if (has) sr$floor_hit else NA,
      frac_h50 = mean(h < 0.5), frac_h80 = mean(h < 0.8),
      mean_level = mean(r$history$level_db))
  })
  d <- do.call(rbind, rows)
  cbind(j[c("dthr", "s_d", "fa_rate", "offset", "s_r", "delta", "seed")],
        l80_true = l80_true, rthr_mid = rthr_mid,
        det_est = sm$threshold_db, det_sd = sm$threshold_sd,
        l80_est = sm$l80_db, d)
}

cl <- parallel::makeCluster(nw)
parallel::clusterCall(cl, init, pkg)
parallel::clusterExport(cl, c("ldr", "LAPSE", "N_DET", "N_REC", "run_detection",
                              "run_recognition", "true_mid", "job"))
g <- expand.grid(dthr = -30, s_d = c(0.35, 0.75), fa_rate = c(0, 0.05),
                 offset = c(-5, -2, 0, 3, 6, 10, 15), s_r = c(0.25, 0.5, 1),
                 delta = c(-5, -3, 0, 3, 5), rep = seq_len(N))
g$seed <- 30000 + seq_len(nrow(g))
res <- parallel::parLapplyLB(cl, split(g, seq_len(nrow(g))), job)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
if (!is.null(out)) utils::write.csv(res, out, row.names = FALSE)
cat("done", nrow(res), "rows\n")
