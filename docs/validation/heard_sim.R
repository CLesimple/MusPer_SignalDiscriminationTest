# Simulations behind docs/heard_floor_study.md (audibility floor / joint model
# for the recognition part of the combined detect-then-recognise mode).
#   Rscript docs/validation/heard_sim.R <main|robust|det20> <N> <workers> <out.csv>
# Run from the package root (needs pkgload). Does NOT modify package code: the
# shipped detection stage is run through session_new(); the recognition stage is
# a small custom QUEST+ loop built on the package's engine functions so that the
# presented levels can be restricted (floor) or a different likelihood used
# (joint model).
#
# Virtual observer (all levels in dB on the same axis):
#   heard:       H(L)     = plogis(s_d * (L - dthr))            (dthr = 50 % heard)
#   detection:   P(yes)   = fa + (1 - fa - lapse) * H(L);  catch: P(yes) = fa
#   recognition: P_rec(L) = 0.5 + (0.5 - lapse) * plogis(s_r * (L - rthr_cond))
#                P(correct overall) = 0.5 + H(L) * (P_rec(L) - 0.5)
#   L80 = dthr + log(4) / s_d  (80 % heard);  offset = rthr_cond - L80.
# Truths: rthr_cond (recognition given heard) and rthr_mid (level where the
# overall P(correct) = 0.74, i.e. the "midpoint" the shipped engine estimates).
args <- commandArgs(TRUE)
exper <- args[1]; N <- as.integer(args[2]); nw <- as.integer(args[3])
out <- if (length(args) >= 4) args[4] else NULL
pkg <- normalizePath(Sys.getenv("MUSPER_PKG", "."))

init <- function(pkg) {
  suppressMessages(pkgload::load_all(pkg, quiet = TRUE))
  NULL
}
ldr <- function(id, type) NULL
LAPSE <- 0.02
SLOPES <- c(0.2, 0.35, 0.5, 0.75, 1)
REC_LEVELS <- seq(-60, 20, by = 1)
PRIOR_OFFSET <- 4; PRIOR_SD <- 8    # shipped combined-mode defaults

run_detection <- function(n, obs, catch_rate = 0.2, fa_prior = c(0.5, 9.5)) {
  s <- session_new("S", "c", "a", task = "detection", engine = "questplus",
                   n_trials = n, catch_rate = catch_rate,
                   stimulus_loader = ldr, fa_prior = fa_prior)
  while (!is.null(tr <- session_next(s))) {
    session_answer(s, .observer_response(obs, "detection", tr, s$cfg$labels))
  }
  sm <- session_results(s)$summary
  # Posterior after the false-alarm refit (as in .track_finish).
  eng <- questplus_refit(s$tracks[[1]]$engine, sm$guess_used)
  list(summary = sm, engine = eng)
}

post_of <- function(eng) {
  p <- exp(eng$log_post - max(eng$log_post)); p / sum(p)
}

# L80 (80 % heard level of the signal-driven logistic) from the detection posterior.
l80_of <- function(eng) {
  p <- post_of(eng)
  sum(p * (eng$grid$threshold + log(4) / eng$grid$slope))
}

# Stratified resample of K (threshold, slope) draws from the detection posterior.
draw_detection <- function(eng, K = 25) {
  p <- post_of(eng)
  u <- (seq_len(K) - 1 + stats::runif(K)) / K
  idx <- findInterval(u, cumsum(p), left.open = TRUE) + 1
  idx <- pmin(idx, length(p))
  data.frame(thr = eng$grid$threshold[idx], slope = eng$grid$slope[idx])
}

# ---- recognition stage: shipped engine, optional level floor ----------------
run_rec <- function(p_overall, n, floor = NULL, prior = NULL) {
  lv <- if (is.null(floor)) REC_LEVELS else seq(floor, 20, by = 1)
  e <- questplus_new(levels = lv, thresholds = seq(-60, 20, by = 1),
                     guess = 0.5, threshold_prior = prior)
  shown <- numeric(n)
  for (i in seq_len(n)) {
    L <- questplus_next_level(e)
    shown[i] <- L
    e <- questplus_update(e, L, stats::runif(1) < p_overall(L))
  }
  th <- questplus_threshold(e)
  list(est_mid = th$threshold, lo_mid = th$ci_lo, hi_mid = th$ci_hi,
       shown = shown)
}

# ---- recognition stage: joint (heard x recognised) model --------------------
# Posterior over (rthr_cond, s_r) x K draws of the detection function; the draws
# stay in the grid so detection uncertainty is propagated (and may be updated by
# the recognition data). Expected entropy is evaluated on the (rthr_cond, s_r)
# marginal only.
joint_setup <- function(draws, prior = NULL) {
  rs <- expand.grid(thr = seq(-60, 20, by = 1), sl = SLOPES,
                    KEEP.OUT.ATTRS = FALSE)
  K <- nrow(draws)
  Prec <- outer(seq_len(nrow(rs)), seq_along(REC_LEVELS), function(i, j) {
    .musper_pcorrect(REC_LEVELS[j], rs$thr[i], rs$sl[i], LAPSE, 0.5)
  })
  H <- outer(seq_len(K), seq_along(REC_LEVELS), function(k, j) {
    stats::plogis(draws$slope[k] * (REC_LEVELS[j] - draws$thr[k]))
  })
  PC <- lapply(seq_along(REC_LEVELS), function(j) {
    0.5 + outer(Prec[, j] - 0.5, H[, j])   # [rs x K]
  })
  lp <- if (is.null(prior)) rep(0, nrow(rs)) else
    -0.5 * ((rs$thr - prior$centre) / prior$sd)^2
  w <- exp(lp - max(lp)) %o% rep(1 / K, K)
  list(rs = rs, K = K, PC = PC, w = w / sum(w), draws = draws)
}

joint_next <- function(m) {
  ent <- vapply(seq_along(REC_LEVELS), function(j) {
    pc <- m$PC[[j]]
    wc <- m$w * pc; wi <- m$w - wc
    mc <- rowSums(wc); mi <- rowSums(wi)
    sc <- sum(mc); si <- sum(mi)
    h <- function(p) { p <- p[p > 0]; -sum(p * log(p)) }
    (if (sc > 0) sc * h(mc / sc) else 0) + (if (si > 0) si * h(mi / si) else 0)
  }, numeric(1))
  which.min(ent)
}

joint_update <- function(m, j, correct) {
  pc <- m$PC[[j]]
  w <- m$w * (if (correct) pc else 1 - pc)
  m$w <- w / sum(w)
  m
}

run_joint <- function(p_overall, n, draws, prior = NULL, n_post = 400) {
  m <- joint_setup(draws, prior)
  shown <- numeric(n)
  for (i in seq_len(n)) {
    j <- joint_next(m)
    L <- REC_LEVELS[j]; shown[i] <- L
    m <- joint_update(m, j, stats::runif(1) < p_overall(L))
  }
  # reported threshold: posterior mean of the recognition-given-heard threshold
  mr <- rowSums(m$w)
  thr <- m$rs$thr
  agg <- tapply(mr, thr, sum); tv <- as.numeric(names(agg)); wv <- as.numeric(agg)
  est_cond <- sum(tv * wv)
  cdf <- cumsum(wv)
  lo_cond <- tv[which(cdf >= 0.025)[1]]; hi_cond <- tv[which(cdf >= 0.975)[1]]
  # mapping to the shipped definition: level where the OVERALL curve = 0.74
  idx <- sample.int(length(m$w), n_post, replace = TRUE, prob = as.vector(m$w))
  ri <- (idx - 1) %% nrow(m$rs) + 1
  ki <- (idx - 1) %/% nrow(m$rs) + 1
  Lg <- seq(-100, 60, by = 0.25)
  mids <- vapply(seq_len(n_post), function(d) {
    H <- stats::plogis(m$draws$slope[ki[d]] * (Lg - m$draws$thr[ki[d]]))
    Pr <- 0.5 + (0.5 - LAPSE) * stats::plogis(m$rs$sl[ri[d]] * (Lg - m$rs$thr[ri[d]]))
    p <- 0.5 + H * (Pr - 0.5)
    Lg[which(p >= 0.74)[1]]
  }, numeric(1))
  mids[is.na(mids)] <- 60
  list(est_mid = mean(mids), lo_mid = unname(stats::quantile(mids, 0.025)),
       hi_mid = unname(stats::quantile(mids, 0.975)),
       est_cond = est_cond, lo_cond = lo_cond, hi_cond = hi_cond, shown = shown)
}

true_mid <- function(p_overall) {
  stats::uniroot(function(L) p_overall(L) - 0.74, c(-120, 80))$root
}

job <- function(j) {
  set.seed(j$seed)
  dobs <- simulate_detection_observer(j$dthr, j$s_d, LAPSE, j$fa_rate)
  det <- run_detection(j$n_det, dobs)
  sm <- det$summary
  delta <- j$delta
  l80_true <- j$dthr + log(4) / j$s_d
  rthr_cond <- l80_true + j$offset
  heard <- function(L) stats::plogis(j$s_d * (L - j$dthr))
  p_overall <- function(L) {
    0.5 + heard(L) * ((0.5 + (0.5 - LAPSE) * stats::plogis(j$s_r * (L - rthr_cond))) - 0.5)
  }
  rthr_mid <- true_mid(p_overall)

  # detection-derived quantities, optionally shifted to emulate a wrong detection estimate
  sm_s <- sm; sm_s$threshold_db <- sm$threshold_db + delta
  pr <- musper_recognition_prior(sm_s, offset = PRIOR_OFFSET, sd = PRIOR_SD)
  ok <- isTRUE(pr$used)
  prior <- if (ok) list(centre = pr$centre, sd = pr$sd) else NULL
  l80_est <- l80_of(det$engine) + delta
  draws <- draw_detection(det$engine, 25)
  draws$thr <- draws$thr + delta

  methods <- list(
    flat = list(type = "single", floor = NULL, prior = NULL),
    prior = list(type = "single", floor = NULL, prior = prior),
    floor0_prior = list(type = "single", floor = if (ok) l80_est else NULL, prior = prior),
    floor3_prior = list(type = "single", floor = if (ok) l80_est - 3 else NULL, prior = prior),
    floor0_flat = list(type = "single", floor = if (ok) l80_est else NULL, prior = NULL),
    joint_flat = list(type = "joint", prior = NULL),
    joint_prior = list(type = "joint", prior = prior)
  )
  rows <- lapply(names(methods), function(mn) {
    mt <- methods[[mn]]
    set.seed(j$seed + 1e6)   # same random stream for every method
    if (mt$type == "joint" && ok) {
      r <- run_joint(p_overall, 30, draws, mt$prior)
      fl <- NA_real_
    } else {
      fl <- if (!is.null(mt$floor)) min(10, max(-60, round(mt$floor))) else NA_real_
      r <- run_rec(p_overall, 30, floor = if (is.na(fl)) NULL else fl, prior = mt$prior)
      r$est_cond <- NA_real_; r$lo_cond <- NA_real_; r$hi_cond <- NA_real_
    }
    h <- heard(r$shown)
    data.frame(
      method = mn, fallback = !ok,
      est_mid = r$est_mid, lo_mid = r$lo_mid, hi_mid = r$hi_mid,
      est_cond = r$est_cond, lo_cond = r$lo_cond, hi_cond = r$hi_cond,
      floor = fl,
      floor_hit = if (is.na(fl)) NA else r$est_mid <= fl,
      frac_at_floor = if (is.na(fl)) NA else mean(r$shown <= fl),
      frac_h50 = mean(h < 0.5), frac_h80 = mean(h < 0.8),
      mean_level = mean(r$shown)
    )
  })
  d <- do.call(rbind, rows)
  cbind(j[c("n_det", "dthr", "s_d", "fa_rate", "offset", "s_r", "delta", "seed")],
        l80_true = l80_true, rthr_cond = rthr_cond, rthr_mid = rthr_mid,
        det_est = sm$threshold_db, det_sd = sm$threshold_sd,
        l80_est = l80_est - delta, guess_used = sm$guess_used, d)
}

cl <- parallel::makeCluster(nw, outfile = if (nzchar(Sys.getenv("MUSPER_DEBUG"))) "" else "/dev/null")
parallel::clusterCall(cl, init, pkg)
parallel::clusterExport(cl, c("ldr", "LAPSE", "SLOPES", "REC_LEVELS", "PRIOR_OFFSET",
                              "PRIOR_SD", "run_detection", "post_of", "l80_of",
                              "draw_detection", "run_rec", "joint_setup",
                              "joint_next", "joint_update", "run_joint",
                              "true_mid", "job"))

g <- switch(exper,
  main = expand.grid(n_det = 10, dthr = -30, s_d = c(0.35, 0.75),
                     fa_rate = c(0, 0.05), offset = c(-5, -2, 0, 3, 6, 10, 15),
                     s_r = c(0.25, 0.5, 1), delta = 0, rep = seq_len(N)),
  det20 = expand.grid(n_det = 20, dthr = -30, s_d = c(0.35, 0.75),
                      fa_rate = c(0, 0.05), offset = c(-5, -2, 0, 3, 6, 10, 15),
                      s_r = c(0.25, 0.5, 1), delta = 0, rep = seq_len(N)),
  robust = expand.grid(n_det = 10, dthr = -30, s_d = c(0.35, 0.75),
                       fa_rate = c(0, 0.05), offset = c(0, 5, 10), s_r = 0.5,
                       delta = c(-10, -5, 5, 10), rep = seq_len(N)),
  stop("unknown experiment")
)
g$seed <- 20000 + seq_len(nrow(g))
res <- parallel::parLapplyLB(cl, split(g, seq_len(nrow(g))), job)
res <- do.call(rbind, res)
parallel::stopCluster(cl)
if (!is.null(out)) utils::write.csv(res, out, row.names = FALSE)
cat("done", nrow(res), "rows\n")
