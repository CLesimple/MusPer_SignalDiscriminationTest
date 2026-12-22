# Analysis of floor_release_sim.R output.
# Usage: Rscript docs/validation/floor_release_ana.R <sim.csv> [out_prefix]
args <- commandArgs(TRUE)
d <- read.csv(args[1])
out <- if (length(args) > 1) args[2] else NULL

d$est_err <- d$est - d$rthr_mid
d$cover <- d$lo <= d$rthr_mid & d$hi >= d$rthr_mid
d$width <- d$hi - d$lo
d$class <- ifelse(d$offset <= 0, "audib-limited",
           ifelse(d$offset <= 3, "small-offset", "normal-offset"))
d$dclass <- ifelse(d$delta >= 3, "det+3/+5", ifelse(d$delta <= -3, "det-3/-5", "det0"))
lv <- c("flat", "prior", "f80_none", "f80_13_t50", "f80_12_2", "f50_none",
        "f50_12_2", "f50_13_2", "f50_12_5", "f50_12_10")
d$method <- factor(d$method, lv)

summ <- function(x) {
  fa <- x$floor_applied %in% c(1, TRUE)
  data.frame(
    n = nrow(x), bias = mean(x$est_err), sd = sd(x$est_err),
    rmse = sqrt(mean(x$est_err^2)),
    cover = mean(x$cover), width = mean(x$width),
    h50 = mean(x$frac_h50), h80 = mean(x$frac_h80),
    hit = if (any(fa)) mean(x$floor_hit[fa] %in% c(1, TRUE)) else NA,
    rel = if (any(fa)) mean(x$floor_released[fa] %in% c(1, TRUE)) else NA)
}
by <- function(x, f) do.call(rbind, lapply(split(x, f, drop = TRUE), summ))
r <- function(x) { x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, 2) else v); x }

cat("\n== Overall by method ==\n")
print(r(by(d, d$method)))
cat("\n== Realistic range |delta| <= 3, by method ==\n")
k <- abs(d$delta) <= 3
print(r(by(d[k, ], d$method[k])))
for (dc in c("det0", "det+3/+5", "det-3/-5")) {
  cat("\n== Offset class x method,", dc, "==\n")
  k <- d$dclass == dc
  print(r(by(d[k, ], interaction(d$class, d$method)[k])))
}

# Release behaviour of the methods with a release rule
rl <- d[d$method %in% c("f80_13_t50", "f80_12_2", "f50_12_2", "f50_13_2",
                        "f50_12_5", "f50_12_10") &
          d$floor_applied %in% c(1, TRUE), ]
rl$needs_floor <- rl$p_at_floor < 0.74
cat("\n== Release rate by method: needs_floor (P(correct) at floor < 74 %) =",
    "false release when TRUE; missed release when FALSE ==\n")
print(r(aggregate(floor_released ~ method + needs_floor, rl,
                  function(v) c(n = length(v), rate = mean(v)))))
cat("\n== Release rate by method, offset class, delta class ==\n")
print(r(aggregate(floor_released ~ method + class + dclass, rl, mean)))

if (!is.null(out)) {
  write.csv(r(by(d, interaction(d$method, d$class, d$dclass))),
            paste0(out, "_summary.csv"))
}
