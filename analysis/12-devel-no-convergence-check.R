# What uniroot() does in R 4.7.0 when the convergence check is switched off
# (tol < 0 or eps <= 0).
#
#   Rscript 12-devel-no-convergence-check.R <out.rds>   (with R-devel >= r91014)
#
# In R_zeroin2() the tolerance at the current point, tol_act, is set to -1
# when there is no convergence check. The value still enters the acceptance
# test for an interpolation step,
#
#   p < 0.75 * cb * q - fabs(tol_act * q) / 2,
#
# where it acts as a tolerance of 1: the step p / q is accepted only if it is
# shorter than 0.75 * |c - b| - 0.5. Once the bracket is narrower than 2 / 3
# every interpolation step is rejected and the search is a bisection, which
# stops only at an exact zero of the function or after `maxiter` iterations.

args <- commandArgs(trailingOnly = TRUE)
out <- args[[1L]]
stopifnot("eps" %in% names(formals(stats::uniroot)))

run <- function(f, lower, upper, ...) {
  x <- numeric(0)
  g <- function(z) {
    x[length(x) + 1L] <<- z
    f(z)
  }
  res <- suppressWarnings(stats::uniroot(g, c(lower, upper), ...))
  # Steps after the two end points; a bisection halves each one. Steps near
  # the resolution of the numbers are left out, where rounding decides.
  step <- abs(diff(x[-(1:2)]))
  ratio <- step[-1L] / step[-length(step)]
  ratio <- ratio[step[-1L] > 1e-9 * (upper - lower)]
  list(
    evals = length(x), distinct = length(unique(x)), iter = res$iter,
    root = res$root, f.root = res$f.root, estim.prec = res$estim.prec,
    halving = sum(abs(ratio - 0.5) < 1e-6), steps = length(ratio)
  )
}

problems <- list(
  "exp(x) - 2 on [0.5, 1]" = list(function(x) exp(x) - 2, 0.5, 1, log(2)),
  "cos(x) - x on [0, 1]" = list(function(x) cos(x) - x, 0, 1, NA),
  "x^3 - 2 on [0, 2]" = list(function(x) x^3 - 2, 0, 2, 2^(1 / 3)),
  "pnorm(x) - 0.975 on [-20, 20]" = list(function(x) stats::pnorm(x) - 0.975, -20, 20, stats::qnorm(0.975)),
  "x^3 - 2e9 on [0, 1e4]" = list(function(x) x^3 - 2e9, 0, 1e4, 2e9^(1 / 3))
)
settings <- list(
  "default" = list(),
  "tol = 1e-12" = list(tol = 1e-12),
  "tol = 0" = list(tol = 0),
  "tol = -1" = list(tol = -1),
  "eps = 0" = list(eps = 0),
  "tol = -1, maxiter = 30" = list(tol = -1, maxiter = 30),
  "tol = 1e-12, maxiter = 30" = list(tol = 1e-12, maxiter = 30)
)
res <- do.call(rbind, lapply(names(problems), function(pn) {
  z <- problems[[pn]]
  tight <- stats::uniroot(z[[1L]], c(z[[2L]], z[[3L]]), tol = 0)$root
  do.call(rbind, lapply(names(settings), function(sn) {
    r <- do.call(run, c(list(z[[1L]], z[[2L]], z[[3L]]), settings[[sn]]))
    data.frame(
      problem = pn, setting = sn, evals = r$evals, distinct = r$distinct,
      iter = r$iter, halving = r$halving, steps = r$steps,
      error = abs(r$root - tight), estim.prec = r$estim.prec,
      stringsAsFactors = FALSE
    )
  }))
}))
saveRDS(list(r = R.version.string, res = res), out)
cat(R.version.string, "\n")
print(res, row.names = FALSE, digits = 3)
