# Analysis of floor_release_sim.R output.
# Usage: Rscript docs/validation/floor_release_ana.R <sim.csv> [out_prefix]
args <- commandArgs(TRUE)
d <- read.csv(args[1])
out <- if (length(args) > 1) args[2] else NULL

d$est_err <- d$est - d$rthr_mid
d$cover <- d$lo <= d$rthr_mid & d$hi >= d$rthr_mid
d$width <- d$hi - d$lo
d$class <- ifelse(d$offset <= 0, "audibility-limited (offset <= 0)",
           ifelse(d$offset <= 3, "small offset (3)", "normal offset (6-15)"))
d$method <- factor(d$method, c("flat", "prior", "hard", "release"))

summ <- function(x) data.frame(
  n = nrow(x),
  bias = mean(x$est_err), sd = sd(x$est_err),
  rmse = sqrt(mean(x$est_err^2)),
  coverage = mean(x$cover), width = mean(x$width),
  floor_hit = mean(x$floor_hit[x$floor_applied == 1 | x$floor_applied == TRUE]),
  released = mean(x$floor_released),
  fallback = mean(x$fallback),
  frac_h50 = mean(x$frac_h50), frac_h80 = mean(x$frac_h80))
by <- function(x, f) do.call(rbind, lapply(split(x, f, drop = TRUE), summ))
r <- function(x) { x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, 2) else v); x }

cat("\n== Overall by method ==\n")
print(r(by(d, d$method)))
cat("\n== By method x offset class (delta = 0) ==\n")
print(r(by(d[d$delta == 0, ], interaction(d$method, d$class)[d$delta == 0])))
cat("\n== By method x offset class (delta = +3 / +5: detection too high) ==\n")
k <- d$delta >= 3
print(r(by(d[k, ], interaction(d$method, d$class)[k])))
cat("\n== By method x offset class (delta = -3 / -5: detection too low) ==\n")
k <- d$delta <= -3
print(r(by(d[k, ], interaction(d$method, d$class)[k])))
cat("\n== Realistic range |delta| <= 3, by method ==\n")
k <- abs(d$delta) <= 3
print(r(by(d[k, ], d$method[k])))

# Release behaviour (release method only, floor applied)
rl <- d[d$method == "release" & d$floor_applied %in% c(1, TRUE), ]
rl$p_at_floor_ok <- rl$p_at_floor >= 0.74
rl$needs_floor <- !rl$p_at_floor_ok
cat("\n== Release rate by true P(correct) at the floor ==\n")
cat("needs_floor: recognition threshold lies above the floor (floor is\n",
    "appropriate); floor-limited: P(correct) at the floor already >= 74%.\n")
print(r(do.call(rbind, lapply(split(rl, rl$needs_floor), function(x)
  data.frame(n = nrow(x), release_rate = mean(x$floor_released))))))
cat("\n== Release rate by offset and slope (delta = 0) ==\n")
x <- rl[rl$delta == 0, ]
print(r(aggregate(floor_released ~ offset + s_r, x, mean)))
cat("\n== False-release rate when the floor is needed, by P(correct) at the floor ==\n")
x$pbin <- cut(x$p_at_floor, c(0, .5, .6, .7, .74, .8, .9, 1.01), right = FALSE)
print(r(aggregate(floor_released ~ pbin, x, function(v) c(n = length(v), rate = mean(v)))))

if (!is.null(out)) {
  write.csv(r(by(d, interaction(d$method, d$class, d$delta))),
            paste0(out, "_summary.csv"))
}
