# Summaries for docs/heard_floor_study.md.
#   Rscript docs/validation/heard_ana.R <main.csv> [robust.csv] [det20.csv]
# Prints Markdown tables. Errors are est - truth (dB); "mid" is the level where
# the overall P(correct) = 0.74 (the shipped definition), "cond" the
# recognition-given-heard threshold. Coverage = share of runs whose 95 %
# credible interval contains the truth.
args <- commandArgs(TRUE)
md <- function(df, digits = 2) {
  df[] <- lapply(df, function(x) if (is.numeric(x)) formatC(x, format = "f", digits = digits) else as.character(x))
  cat("| ", paste(names(df), collapse = " | "), " |\n", sep = "")
  cat("|", paste(rep("---", ncol(df)), collapse = "|"), "|\n", sep = "")
  for (i in seq_len(nrow(df))) cat("| ", paste(df[i, ], collapse = " | "), " |\n", sep = "")
  cat("\n")
}
msd <- function(e) c(bias = mean(e, na.rm = TRUE), sd = stats::sd(e, na.rm = TRUE),
                     rmse = sqrt(mean(e^2, na.rm = TRUE)))
ORDER <- c("flat", "prior", "floor0_prior", "floor3_prior", "floor0_flat",
           "joint_flat", "joint_prior")

summarise <- function(d, by = character(0)) {
  keys <- if (length(by)) interaction(d[by], drop = TRUE, lex.order = TRUE) else factor(rep("all", nrow(d)))
  rows <- lapply(split(d, list(keys, factor(d$method, ORDER)), drop = TRUE), function(x) {
    e <- x$est_mid - x$rthr_mid
    ec <- x$est_cond - x$rthr_cond
    cens <- ifelse(is.na(x$floor), e, x$est_mid - pmax(x$rthr_mid, x$floor))
    data.frame(x[1, c(by, "method"), drop = FALSE], n = nrow(x),
               bias = msd(e)[1], sd = msd(e)[2], rmse = msd(e)[3],
               cover = mean(x$lo_mid <= x$rthr_mid & x$rthr_mid <= x$hi_mid),
               width = mean(x$hi_mid - x$lo_mid),
               rmse_cens = if (all(is.na(x$floor))) NA_real_ else msd(cens)[3],
               rmse_cond = if (all(is.na(ec))) NA_real_ else msd(ec)[3],
               cover_cond = if (all(is.na(ec))) NA_real_ else
                 mean(x$lo_cond <= x$rthr_cond & x$rthr_cond <= x$hi_cond, na.rm = TRUE),
               h50 = mean(x$frac_h50), h80 = mean(x$frac_h80),
               floor_hit = if (all(is.na(x$floor_hit))) NA_real_ else mean(x$floor_hit, na.rm = TRUE),
               at_floor = if (all(is.na(x$frac_at_floor))) NA_real_ else mean(x$frac_at_floor, na.rm = TRUE),
               fallback = mean(x$fallback), row.names = NULL)
  })
  out <- do.call(rbind, rows)
  out$method <- factor(out$method, ORDER)
  out[do.call(order, c(out[by], list(out$method))), ]
}

main <- utils::read.csv(args[1])
main <- main[main$method %in% ORDER, ]
cat("## Main grid (10 detection items), all runs\n\n")
md(summarise(main))
cat("## Main grid, runs where detection was reliable (no fallback)\n\n")
md(summarise(main[!main$fallback, ]))
cat("## Detection stage quality (per run, once)\n\n")
one <- main[main$method == "flat", ]
md(data.frame(n = nrow(one), det_err_bias = mean(one$det_est - one$dthr),
              det_err_sd = sd(one$det_est - one$dthr),
              l80_err_bias = mean(one$l80_est - one$l80_true),
              l80_err_sd = sd(one$l80_est - one$l80_true),
              fallback = mean(one$fallback)))
cat("## By true offset (rthr_cond - L80), RMSE of the 'mid' threshold, non-fallback runs\n\n")
nf <- main[!main$fallback, ]
s <- summarise(nf, "offset")
md(reshape(s[c("offset", "method", "rmse")], idvar = "offset", timevar = "method", direction = "wide"))
cat("bias:\n\n")
md(reshape(s[c("offset", "method", "bias")], idvar = "offset", timevar = "method", direction = "wide"))
cat("coverage:\n\n")
md(reshape(s[c("offset", "method", "cover")], idvar = "offset", timevar = "method", direction = "wide"))
cat("share of trials with P(heard) < 0.8:\n\n")
md(reshape(s[c("offset", "method", "h80")], idvar = "offset", timevar = "method", direction = "wide"))
cat("floor-hit rate (floor methods):\n\n")
md(reshape(s[s$method %in% c("floor0_prior", "floor3_prior", "floor0_flat"), c("offset", "method", "floor_hit")],
           idvar = "offset", timevar = "method", direction = "wide"))
cat("## By recognition slope s_r, non-fallback runs\n\n")
s <- summarise(nf, "s_r")
md(reshape(s[c("s_r", "method", "rmse")], idvar = "s_r", timevar = "method", direction = "wide"))
cat("## By false-alarm rate and detection slope (RMSE), non-fallback runs\n\n")
s <- summarise(nf, c("fa_rate", "s_d"))
md(reshape(s[c("fa_rate", "s_d", "method", "rmse")], idvar = c("fa_rate", "s_d"), timevar = "method", direction = "wide"))
cat("## Fallback rate by false-alarm rate and detection slope\n\n")
fb <- main[main$method == "flat", ]
md(aggregate(fallback ~ fa_rate + s_d, fb, mean))
cat("## Joint model: recognition-given-heard threshold (cond), non-fallback runs\n\n")
j <- nf[nf$method %in% c("joint_flat", "joint_prior"), ]
md(summarise(j, "offset")[c("offset", "method", "rmse_cond", "cover_cond")])

if (length(args) >= 2 && file.exists(args[2])) {
  rb <- utils::read.csv(args[2])
  cat("## Robustness: detection estimate wrong by delta dB (non-fallback runs; offsets 0/5/10, s_r 0.5)\n\n")
  rbn <- rb[!rb$fallback, ]
  s <- summarise(rbn, "delta")
  for (m in c("bias", "rmse", "cover", "h80")) {
    cat(m, ":\n\n", sep = "")
    md(reshape(s[c("delta", "method", m)], idvar = "delta", timevar = "method", direction = "wide"))
  }
  cat("Fallback rate by delta:\n\n")
  md(aggregate(fallback ~ delta, rb[rb$method == "flat", ], mean))
  cat("Joint model cond-threshold RMSE by delta:\n\n")
  md(summarise(rbn[rbn$method %in% c("joint_flat", "joint_prior"), ], "delta")[c("delta", "method", "rmse_cond", "cover_cond")])
}
if (length(args) >= 3 && file.exists(args[3])) {
  d20 <- utils::read.csv(args[3])
  cat("## 20 detection items (4 catch trials), all runs\n\n")
  md(summarise(d20))
  cat("## 20 detection items, non-fallback runs\n\n")
  md(summarise(d20[!d20$fallback, ]))
  one <- d20[d20$method == "flat", ]
  md(data.frame(det_err_bias = mean(one$det_est - one$dthr), det_err_sd = sd(one$det_est - one$dthr),
                l80_err_sd = sd(one$l80_est - one$l80_true), fallback = mean(one$fallback)))
}
