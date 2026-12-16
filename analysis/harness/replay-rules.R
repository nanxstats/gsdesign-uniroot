# Replay hook: solve each traced problem again with an instrumented zeroin
# (the search of stats::uniroot() through R 4.6) and count what the two rules
# of its acceptance test for an interpolation step decide.
#
#   rule A ("three quarters"):      p < 0.75 * cb * q - |tol_act * q| / 2
#   rule B ("half the last step"):  p < |prev_step * q / 2|
#
# Also checked at the top of every iteration: |prev_step| <= |c - b|, the
# invariant that makes rule A redundant given rule B, except for the
# direction of the step (lean/zeroin/Zeroin/Basic.lean).

# The objective at this site records every candidate it evaluates
no_replay <- "gsCPFutilitySpending.R:866"

zeroin_rules <- function(f, a, b, fa, fb, tol, maxit = 1000L) {
  eps <- .Machine$double.eps
  count <- c(
    iterations = 0, attempts = 0, accepted = 0,
    # Rejected by rule A alone, split by the direction of the step
    a_only_inward = 0, a_only_outward = 0,
    b_only = 0, both = 0,
    # Rejected by rule B, but accepted with the step before last as in
    # Brent's original test
    b_only_brent_accepts = 0,
    forced = 0, zero_p = 0,
    invariant_broken = 0, invariant_excess = 0, largest_fraction = 0
  )
  c <- a
  fc <- fa
  if (fa == 0) return(list(root = a, count = count))
  if (fb == 0) return(list(root = b, count = count))
  before_last <- b - a
  left <- maxit + 1L
  while (left > 0L) {
    left <- left - 1L
    prev_step <- b - a
    if (abs(fc) < abs(fb)) {
      a <- b; b <- c; c <- a
      fa <- fb; fb <- fc; fc <- fa
    }
    cb <- c - b
    if (abs(prev_step) > abs(cb)) {
      count[["invariant_broken"]] <- count[["invariant_broken"]] + 1
      count[["invariant_excess"]] <- max(count[["invariant_excess"]], abs(prev_step) / abs(cb) - 1)
    }
    tol_act <- 2 * eps * abs(b) + tol / 2
    new_step <- cb / 2
    if (abs(new_step) <= tol_act || fb == 0) {
      return(list(root = b, count = count))
    }
    if (abs(prev_step) >= tol_act && abs(fa) > abs(fb)) {
      if (a == c) {
        t1 <- fb / fa
        p <- cb * t1
        q <- 1 - t1
      } else {
        q <- fa / fc
        t1 <- fb / fc
        t2 <- fb / fa
        p <- t2 * (cb * q * (q - t1) - (b - a) * (t1 - 1))
        q <- (q - 1) * (t1 - 1) * (t2 - 1)
      }
      if (p > 0) q <- -q else p <- -p
      rule_a <- p < (0.75 * cb * q - abs(tol_act * q) / 2)
      rule_b <- p < abs(prev_step * q / 2)
      count[["attempts"]] <- count[["attempts"]] + 1
      if (p == 0) count[["zero_p"]] <- count[["zero_p"]] + 1
      if (rule_a && rule_b) {
        new_step <- p / q
        count[["accepted"]] <- count[["accepted"]] + 1
        count[["largest_fraction"]] <- max(count[["largest_fraction"]], abs(new_step) / abs(cb))
      } else if (rule_b) {
        key <- if (cb * q > 0) "a_only_inward" else "a_only_outward"
        count[[key]] <- count[[key]] + 1
      } else if (rule_a) {
        count[["b_only"]] <- count[["b_only"]] + 1
        if (p < abs(before_last * q / 2)) {
          count[["b_only_brent_accepts"]] <- count[["b_only_brent_accepts"]] + 1
        }
      } else {
        count[["both"]] <- count[["both"]] + 1
      }
    }
    if (abs(new_step) < tol_act) {
      new_step <- if (new_step > 0) tol_act else -tol_act
      count[["forced"]] <- count[["forced"]] + 1
    }
    before_last <- prev_step
    a <- b
    fa <- fb
    b <- b + new_step
    fb <- f(b)
    count[["iterations"]] <- count[["iterations"]] + 1
    if ((fb > 0 && fc > 0) || (fb < 0 && fc < 0)) {
      c <- a
      fc <- fa
    }
  }
  list(root = b, count = count)
}

replay <- function(f, info) {
  k <- 0L
  fa <- if (info$missing_f_lower) info$fx[[k <- k + 1L]] else info$f_lower
  fb <- if (info$missing_f_upper) info$fx[[k <- k + 1L]] else info$f_upper
  res <- zeroin_rules(f, info$lower, info$upper, fa, fb, info$tol, info$maxiter)
  list(root = res$root, count = res$count)
}
