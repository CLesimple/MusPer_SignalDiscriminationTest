# Summaries for docs/combined_mode.md.
#   Rscript docs/validation/combined_ana.R <A|B> <sim.csv>
options(width = 200)
args <- commandArgs(TRUE)
which <- args[1]
x <- read.csv(args[2])

summ <- function(x, truth, grp) {
  x$err <- x$est - truth(x)
  x$cover <- x$lo <= truth(x) & x$hi >= truth(x)
  agg <- function(f) aggregate(err ~ ., data = x[c("err", grp)], FUN = f)
  a <- aggregate(cbind(err, cover, sd) ~ ., data = x[c("err", "cover", "sd", grp)],
                 FUN = mean)
  out <- merge(merge(a, agg(sd), by = grp, suffixes = c("", "_sd")),
               agg(function(e) sqrt(mean(e^2))), by = grp)
  names(out)[names(out) == "err"] <- "bias"
  names(out)[names(out) == "err_sd"] <- "SD"
  names(out)[names(out) == "err.1"] <- "RMSE"
  names(out)[names(out) == "sd"] <- "mean_post_sd"
  out
}

if (which == "A") {
  t1 <- summ(x, function(x) x$thr, c("variant", "fa_rate"))
  print(t1[order(t1$fa_rate, t1$variant), ], digits = 3, row.names = FALSE)
  cat("\nFraction with posterior SD <= 6 dB:\n")
  print(aggregate(sd ~ variant + fa_rate, x, function(s) mean(s <= 6)), digits = 2)
} else {
  f <- x[x$prior == "flat", ]
  f$est <- f$det_est; f$sd <- f$det_sd
  f$lo <- f$det_est - 1.96 * f$det_sd; f$hi <- f$det_est + 1.96 * f$det_sd
  cat("Detection estimate:\n")
  print(summ(f, function(x) x$dthr, "fa_rate"), digits = 3, row.names = FALSE)
  cat("\nFraction of runs in which the prior was used:\n")
  print(aggregate(prior_used ~ prior + fa_rate, x[x$prior != "flat", ], mean), digits = 2)
  cat("\nRecognition by true offset and prior:\n")
  r <- summ(x, function(x) x$rthr, c("prior", "offset"))
  print(r[order(r$offset, r$prior), ], digits = 3, row.names = FALSE)
  cat("\nOverall (offsets -5..15 equally weighted):\n")
  print(summ(x, function(x) x$rthr, "prior"), digits = 3, row.names = FALSE)
}
