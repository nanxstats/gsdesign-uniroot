# Replay hook: solve each traced problem again with gsDesign:::gsUniroot()
# and keep what is needed to compare it with stats::uniroot() bit for bit.
#
# The package under test must define gsUniroot() while its call sites still
# use stats::uniroot().

# The objective at this site records every candidate it evaluates
no_replay <- "gsCPFutilitySpending.R:866"

replay <- function(f, info) {
  x <- numeric(0)
  g <- function(z) {
    v <- f(z)
    x[length(x) + 1L] <<- z
    v
  }
  # End point values: given by the caller, or the first evaluations made
  k <- 0L
  f_lower <- if (info$missing_f_lower) info$fx[[k <- k + 1L]] else info$f_lower
  f_upper <- if (info$missing_f_upper) info$fx[[k <- k + 1L]] else info$f_upper
  res <- gsDesign:::gsUniroot(
    g,
    lower = info$lower, upper = info$upper,
    f.lower = f_lower, f.upper = f_upper,
    tol = info$tol, maxiter = info$maxiter
  )
  res$x <- x
  res$n_end <- k
  res
}
