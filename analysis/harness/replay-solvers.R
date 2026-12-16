# Replay hook: solve each traced problem again with every solver in
# solvers.R, at the tolerance of the call and at a tight tolerance, and find
# a reference root to measure the error of each.
#
# Evaluation counts exclude the two end points, which every solver needs.

# run-traced.R defines `harness`
sys.source(file.path(get("harness", globalenv()), "solvers.R"), envir = environment())

# The objective at this site records every candidate it evaluates
no_replay <- "gsCPFutilitySpending.R:866"

tight_tol <- 1e-10

replay <- function(f, info) {
  k <- 0L
  fa <- if (info$missing_f_lower) info$fx[[k <- k + 1L]] else info$f_lower
  fb <- if (info$missing_f_upper) info$fx[[k <- k + 1L]] else info$f_upper
  a <- info$lower
  b <- info$upper
  run <- function(solver, tol, maxit = 1000L) {
    t0 <- proc.time()[["elapsed"]]
    res <- solver(f, a, b, fa, fb, tol, maxit)
    c(
      n = res$n, root = res$root, f.root = res$f.root, other = res$other,
      conv = res$conv, time = proc.time()[["elapsed"]] - t0
    )
  }
  # Reference: zeroin until the bracket is a few units in the last place wide
  ref <- run(zeroin_r, .Machine$double.xmin, 200L)
  site <- vapply(root_solvers, run, numeric(6), tol = info$tol)
  tight <- vapply(root_solvers, run, numeric(6), tol = min(info$tol, tight_tol))
  list(ref = ref, site = site, tight = tight, fa = fa, fb = fb)
}
