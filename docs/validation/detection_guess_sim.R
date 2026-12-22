# Simulation behind docs/release_mode.md: guess rate of the detection engine
# in the combined protocol (15 detection items per sample, no catch trials,
# then 25 recognition items with the detection-based prior and the 50 %-heard
# floor with 12/15 release, 2 dB step).
#   Rscript docs/validation/detection_guess_sim.R <N reps per cell> <workers> <out.csv>
# Run from the package root (needs pkgload; set MUSPER_PKG to the package root
# if the working directory is elsewhere). Everything runs through the shipped
# code; only the virtual listener is simulated.
#
# Detection engine guess g: 0.05 (the earlier default) vs 0 (the release
# default) vs 0.02 for reference. Virtual listener false-alarm rate (the
# listener's real "yes" rate when nothing is heard) FA: 0, 0.02, 0.05, 0.10 -
# 0 is what the conservative instruction aims at, 0.05-0.10 is what happens if
# listeners still guess "yes".
# Observer model as in floor_release_sim.R:
#   heard H(L) = plogis(s_d (L - dthr)); P(yes) = FA + (1 - FA - lapse) H(L)
#   P_rec(L) = 0.5 + (0.5 - lapse) plogis(s_r (L - rthr_cond)); P(correct) = 0.5 + H (P_rec - 0.5)
#   rthr_cond = L80 + offset; truth for recognition = level of P(correct) = 0.74.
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

run_detection <- function(obs, g) {
  s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                   n_trials = N_DET, catch_rate = 0, stimulus_loader = ldr,
                   detection_guess = g)
  while (!is.null(tr <- session_next(s))) {
    session_answer(s, .observer_response(obs, "detection", tr, s$cfg$labels))
  }
  list(summary = session_results(s)$summary, history = session_results(s)$history)
}

run_recognition <- function(p_overall, prior, floor) {
  s <- session_new("S", "c", "a", task = "recognition", engine = "questplus",
                   n_trials = N_REC, stimulus_loader = ldr,
                   priors = list(a = prior), floors = list(a = floor),
                   release = list(k = 12, n = 15))
  while (!is.null(tr <- session_next(s))) {
    ok <- stats::runif(1) < p_overall(tr$level_db)
    other <- setdiff(s$cfg$labels, tr$stimulus)
    session_answer(s, if (ok) tr$stimulus else other)
  }
  session_results(s)
}

job <- function(j) {
  set.seed(j$seed)
  dobs <- simulate_detection_observer(j$dthr, j$s_d, LAPSE, j$fa)
  l80_true <- j$dthr + log(4) / j$s_d
  rthr_cond <- l80_true + j$offset
  heard <- function(L) stats::plogis(j$s_d * (L - j$dthr))
  p_overall <- function(L) {
    0.5 + heard(L) * ((0.5 - LAPSE) * stats::plogis(j$s_r * (L - rthr_cond)))
  }
  rthr_mid <- stats::uniroot(function(L) p_overall(L) - 0.74, c(-120, 80))$root
  rows <- lapply(c(0.05, 0.02, 0), function(g) {
    set.seed(j$seed + 17)
    d <- run_detection(dobs, g)
    sm <- d$summary
    # A "yes" far below the true threshold counts as a false alarm.
    prior <- musper_recognition_prior(sm)
    flr <- musper_recognition_floor(sm)
    set.seed(j$seed + 1e6)
    r <- run_recognition(p_overall, prior, flr)
    sr <- r$summary
    data.frame(
      g = g, det_est = sm$threshold_db, det_lo = sm$ci_lo, det_hi = sm$ci_hi,
      det_sd = sm$threshold_sd, l80_est = sm$l80_db,
      n_yes_below = sum(d$history$response == "yes" &
                          d$history$level_db < j$dthr - 10),
      prior_used = isTRUE(prior$used), prior_reason = prior$reason,
      floor_applied = isTRUE(flr$applied), floor_db = flr$db,
      rec_est = sr$threshold_db, rec_lo = sr$ci_lo, rec_hi = sr$ci_hi,
      floor_hit = sr$floor_hit, floor_released = sr$floor_released)
  })
  cbind(j[c("dthr", "s_d", "fa", "offset", "s_r", "seed")],
        l80_true = l80_true, rthr_mid = rthr_mid, do.call(rbind, rows))
}

cl <- parallel::makeCluster(nw)
parallel::clusterCall(cl, init, pkg)
parallel::clusterExport(cl, c("ldr", "LAPSE", "N_DET", "N_REC", "run_detection",
                              "run_recognition", "job"))
g <- expand.grid(dthr = -30, s_d = c(0.35, 0.75), fa = c(0, 0.02, 0.05, 0.10),
                 offset = c(-2, 3, 8), s_r = c(0.25, 1), rep = seq_len(N))
g$seed <- 50000 + seq_len(nrow(g))
res <- parallel::parLapplyLB(cl, split(g, seq_len(nrow(g))), job)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
if (!is.null(out)) utils::write.csv(res, out, row.names = FALSE)
cat("done", nrow(res), "rows\n")
