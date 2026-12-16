# Bracketing root finders with one interface and one stopping rule.
#
# Each solver takes the function f, the end points a < b, the values fa and
# fb there (of opposite signs), an absolute tolerance and a limit on the
# number of evaluations. It returns the root, the value of f there, the other
# end of the final bracket and the number of evaluations of f, not counting
# the end points.
#
# Stopping rule. Every solver stops when f is zero, or when the width of the
# bracket is at most
#
#   delta(x) = 4 * eps * |x| + tol,
#
# where x is the end of the bracket with the smaller |f|, which is returned.
# This is the rule of R's zeroin, so all solvers give the same guarantee:
# a root lies within delta(x) of x.

root_delta <- function(x, tol, eps = .Machine$double.eps) {
  4 * eps * abs(x) + tol
}

root_result <- function(x, fx, y, fy, n, conv = TRUE) {
  list(root = x, f.root = fx, other = y, f.other = fy, n = n, conv = conv)
}

# Keep a new point at least 0.7 * delta away from the ends of the bracket
# (lo, hi), as in the bracketing step of TOMS 748. Without this, a method
# whose points converge to the root from one side never closes the bracket.
root_guard <- function(x, lo, hi, dl) {
  if ((hi - lo) <= 2 * dl) {
    lo + (hi - lo) / 2
  } else if (x <= lo + 0.7 * dl) {
    lo + 0.7 * dl
  } else if (x >= hi - 0.7 * dl) {
    hi - 0.7 * dl
  } else {
    x
  }
}

# Best end of a bracket first
root_best <- function(a, b, fa, fb, n, conv = TRUE) {
  if (abs(fa) < abs(fb)) {
    root_result(a, fa, b, fb, n, conv)
  } else {
    root_result(b, fb, a, fa, n, conv)
  }
}

# zeroin as in stats::uniroot() through R 4.6 --------------------------------
#
# A line by line port of R_zeroin2() in src/library/stats/src/zeroin.c.
zeroin_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                     eps = .Machine$double.eps) {
  c <- a
  fc <- fa
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  repeat {
    prev_step <- b - a
    if (abs(fc) < abs(fb)) {
      a <- b; b <- c; c <- a
      fa <- fb; fb <- fc; fc <- fa
    }
    tol_act <- 2 * eps * abs(b) + tol / 2
    new_step <- (c - b) / 2
    if (abs(new_step) <= tol_act || fb == 0) {
      return(root_result(b, fb, c, fc, n))
    }
    if (abs(prev_step) >= tol_act && abs(fa) > abs(fb)) {
      cb <- c - b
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
      if (p < (0.75 * cb * q - abs(tol_act * q) / 2) &&
        p < abs(prev_step * q / 2)) {
        new_step <- p / q
      }
    }
    if (abs(new_step) < tol_act) {
      new_step <- if (new_step > 0) tol_act else -tol_act
    }
    a <- b
    fa <- fb
    b <- b + new_step
    fb <- f(b)
    n <- n + 1L
    if ((fb > 0 && fc > 0) || (fb < 0 && fc < 0)) {
      c <- a
      fc <- fa
    }
    if (n > maxit) return(root_result(b, fb, c, fc, n, FALSE))
  }
}

# Brent (1973) ---------------------------------------------------------------
#
# The procedure zero of Brent's book, following the Fortran translation
# zeroin.f of Forsythe, Malcolm and Moler (netlib fmm). It differs from R's
# zeroin in one test: an interpolation step is accepted if it is less than
# half the step before last (e), where R compares with the last step.
brent_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                    eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  c <- a
  fc <- fa
  d <- b - a
  e <- d
  repeat {
    if (abs(fc) < abs(fb)) {
      a <- b; b <- c; c <- a
      fa <- fb; fb <- fc; fc <- fa
    }
    tol1 <- 2 * eps * abs(b) + 0.5 * tol
    xm <- 0.5 * (c - b)
    if (abs(xm) <= tol1 || fb == 0) return(root_result(b, fb, c, fc, n))
    if (n >= maxit) return(root_result(b, fb, c, fc, n, FALSE))
    if (abs(e) < tol1 || abs(fa) <= abs(fb)) {
      d <- xm
      e <- d
    } else {
      if (a == c) {
        s <- fb / fa
        p <- 2 * xm * s
        q <- 1 - s
      } else {
        q <- fa / fc
        r <- fb / fc
        s <- fb / fa
        p <- s * (2 * xm * q * (q - r) - (b - a) * (r - 1))
        q <- (q - 1) * (r - 1) * (s - 1)
      }
      if (p > 0) q <- -q
      p <- abs(p)
      if (2 * p >= 3 * xm * q - abs(tol1 * q) || p >= abs(0.5 * e * q)) {
        d <- xm
        e <- d
      } else {
        e <- d
        d <- p / q
      }
    }
    a <- b
    fa <- fb
    b <- if (abs(d) > tol1) b + d else b + (if (xm > 0) tol1 else -tol1)
    fb <- f(b)
    n <- n + 1L
    if ((fb > 0 && fc > 0) || (fb < 0 && fc < 0)) {
      c <- a
      fc <- fa
      d <- b - a
      e <- d
    }
  }
}

# TOMS 748 (Alefeld, Potra and Shi, 1995), Algorithm 4.2 ----------------------
#
# Inverse cubic interpolation and Newton steps on the interpolating quadratic,
# followed by a double length secant step and, if the bracket did not shrink
# by half, a bisection. The structure follows the Boost.Math implementation,
# which tests for termination after every evaluation. As in the paper, a new
# point is kept at least 0.7 * delta away from the ends of the bracket.
toms748_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                      eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  d <- NA_real_; fd <- NA_real_; e <- NA_real_; fe <- NA_real_

  width_tol <- function() {
    root_delta(if (abs(fa) < abs(fb)) a else b, tol, eps)
  }
  done <- function() fa == 0 || fb == 0 || (b - a) <= width_tol() || n >= maxit

  secant <- function() {
    c <- a - (fa / (fb - fa)) * (b - a)
    if (!is.finite(c) || c <= a || c >= b) c <- a + (b - a) / 2
    c
  }
  quadratic <- function(count) {
    B <- (fb - fa) / (b - a)
    A <- ((fd - fb) / (d - b) - B) / (d - a)
    if (!is.finite(A) || A == 0) return(secant())
    c <- if (sign(A) * sign(fa) > 0) a else b
    for (i in seq_len(count)) {
      den <- B + A * (2 * c - a - b)
      c <- c - (fa + (B + A * (c - b)) * (c - a)) / den
    }
    if (!is.finite(c) || c <= a || c >= b) c <- secant()
    c
  }
  cubic <- function() {
    q11 <- (d - e) * fd / (fe - fd)
    q21 <- (b - d) * fb / (fd - fb)
    q31 <- (a - b) * fa / (fb - fa)
    d21 <- (b - d) * fd / (fd - fb)
    d31 <- (a - b) * fb / (fb - fa)
    q22 <- (d21 - q11) * fb / (fe - fb)
    q32 <- (d31 - q21) * fa / (fd - fa)
    d32 <- (d31 - q21) * fd / (fd - fa)
    q33 <- (d32 - q22) * fa / (fe - fa)
    c <- q31 + q32 + q33 + a
    if (!is.finite(c) || c <= a || c >= b) c <- quadratic(3L)
    c
  }
  distinct <- function() {
    fa != fb && fa != fd && fa != fe && fb != fd && fb != fe && fd != fe
  }
  # Evaluate at c, kept away from the ends, and shrink the bracket; d is the
  # end that was dropped.
  bracket <- function(c) {
    c <- root_guard(c, a, b, width_tol())
    fc <- f(c)
    n <<- n + 1L
    if (fc == 0) {
      a <<- c; fa <<- 0
      b <<- c; fb <<- 0
    } else if ((fa < 0) != (fc < 0)) {
      d <<- b; fd <<- fb
      b <<- c; fb <<- fc
    } else {
      d <<- a; fd <<- fa
      a <<- c; fa <<- fc
    }
  }

  # First a secant step, then a quadratic step
  if (!done()) bracket(secant())
  if (!done()) {
    c <- quadratic(2L)
    e <- d; fe <- fd
    bracket(c)
  }
  while (!done()) {
    a0 <- a
    b0 <- b
    c <- if (distinct()) cubic() else quadratic(2L)
    e <- d; fe <- fd
    bracket(c)
    if (done()) break
    c <- if (distinct()) cubic() else quadratic(3L)
    bracket(c)
    if (done()) break
    # Double length secant step from the better end
    if (abs(fa) < abs(fb)) {
      u <- a; fu <- fa
    } else {
      u <- b; fu <- fb
    }
    c <- u - 2 * (fu / (fb - fa)) * (b - a)
    if (!is.finite(c) || abs(c - u) > (b - a) / 2) c <- a + (b - a) / 2
    e <- d; fe <- fd
    bracket(c)
    if (done()) break
    if ((b - a) < 0.5 * (b0 - a0)) next
    e <- d; fe <- fd
    bracket(a + (b - a) / 2)
  }
  conv <- fa == 0 || fb == 0 || (b - a) <= width_tol()
  root_best(a, b, fa, fb, n, conv)
}

# Chandrupatla (1997) --------------------------------------------------------
#
# Inverse quadratic interpolation when the three points make it reliable,
# bisection otherwise. Follows the formulation in scipy.optimize: x1 is the
# newest point, x2 the other end of the bracket, x3 the point dropped last.
chandrupatla_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                           eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  x1 <- a; f1 <- fa
  x2 <- b; f2 <- fb
  t <- 0.5
  repeat {
    x <- x1 + t * (x2 - x1)
    fx <- f(x)
    n <- n + 1L
    if ((fx < 0) == (f1 < 0) && fx != 0) {
      x3 <- x1; f3 <- f1
    } else {
      x3 <- x2; f3 <- f2
      x2 <- x1; f2 <- f1
    }
    x1 <- x; f1 <- fx
    if (abs(f1) < abs(f2)) {
      xmin <- x1; fmin <- f1
    } else {
      xmin <- x2; fmin <- f2
    }
    dx <- abs(x2 - x1)
    dl <- root_delta(xmin, tol, eps)
    if (fmin == 0 || dx <= dl) {
      return(if (abs(f1) < abs(f2)) {
        root_result(x1, f1, x2, f2, n)
      } else {
        root_result(x2, f2, x1, f1, n)
      })
    }
    if (n >= maxit) return(root_best(x1, x2, f1, f2, n, FALSE))
    xi1 <- (x1 - x2) / (x3 - x2)
    phi1 <- (f1 - f2) / (f3 - f2)
    t <- 0.5
    if (is.finite(phi1) && (1 - sqrt(1 - xi1)) < phi1 && phi1 < sqrt(xi1)) {
      alpha <- (x3 - x1) / (x2 - x1)
      t <- f1 / (f1 - f2) * f3 / (f3 - f2) -
        alpha * f1 / (f3 - f1) * f2 / (f2 - f3)
    }
    tl <- 0.5 * dl / dx
    t <- min(max(t, tl), 1 - tl)
  }
}

# ITP (Oliveira and Takahashi, 2020) -----------------------------------------
#
# Interpolate (regula falsi), truncate towards the midpoint, and project onto
# the interval around the midpoint that keeps the worst case within n0
# evaluations of bisection. With mid = FALSE the search stops at the common
# rule and returns the better end. With mid = TRUE it stops when half the
# width is at most delta and returns the midpoint, as the published
# algorithm does; the value of f there is then not known.
itp_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                  eps = .Machine$double.eps,
                  k1 = 0.2 / (b - a), k2 = 2, n0 = 1, mid = FALSE) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  s <- if (fb > 0) 1 else -1
  ya <- s * fa
  yb <- s * fb
  width_tol <- function() {
    dl <- root_delta(if (abs(ya) < abs(yb)) a else b, tol, eps)
    if (mid) 2 * dl else dl
  }
  # The half width at which the published algorithm stops is fixed at the
  # start, as is the number of iterations it allows
  e <- width_tol() / 2
  n_max <- ceiling(log2((b - a) / (2 * e))) + n0
  j <- 0
  while ((b - a) > width_tol() && n < maxit) {
    x_half <- a + (b - a) / 2
    if (x_half <= a || x_half >= b) break
    r <- max(e * 2^(n_max - j) - (b - a) / 2, 0)
    dlt <- k1 * (b - a)^k2
    x_f <- (yb * a - ya * b) / (yb - ya)
    sg <- sign(x_half - x_f)
    x_t <- if (dlt <= abs(x_half - x_f)) x_f + sg * dlt else x_half
    x_itp <- if (abs(x_t - x_half) <= r) x_t else x_half - sg * r
    # Rounding must not put the point outside the bracket
    if (!(x_itp > a && x_itp < b)) x_itp <- x_half
    y <- s * f(x_itp)
    n <- n + 1L
    if (y > 0) {
      b <- x_itp; yb <- y
    } else if (y < 0) {
      a <- x_itp; ya <- y
    } else {
      return(root_result(x_itp, 0, x_itp, 0, n))
    }
    j <- j + 1
  }
  conv <- (b - a) <= width_tol()
  if (mid) {
    x <- a + (b - a) / 2
    return(list(
      root = x, f.root = NA_real_, other = if (ya > -yb) a else b,
      f.other = NA_real_, n = n, conv = conv
    ))
  }
  root_best(a, b, s * ya, s * yb, n, conv)
}
itp_mid_r <- function(...) itp_r(..., mid = TRUE)

# Ridders (1979) -------------------------------------------------------------
#
# Each iteration evaluates the midpoint and then a point from an exponential
# fit, which lies in the half of the bracket that holds the root. The second
# point is kept away from the ends of the bracket, as scipy.optimize.ridder
# does, so that the bracket closes when the fit converges from one side.
ridders_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                      eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  width_tol <- function() {
    root_delta(if (abs(fa) < abs(fb)) a else b, tol, eps)
  }
  update <- function(x, fx) {
    if ((fx < 0) == (fa < 0)) {
      a <<- x; fa <<- fx
    } else {
      b <<- x; fb <<- fx
    }
  }
  repeat {
    if ((b - a) <= width_tol()) return(root_best(a, b, fa, fb, n))
    if (n >= maxit) return(root_best(a, b, fa, fb, n, FALSE))
    m <- a + (b - a) / 2
    fm <- f(m)
    n <- n + 1L
    if (fm == 0) return(root_result(m, 0, m, 0, n))
    x <- m + (m - a) * (if (fa > fb) 1 else -1) * fm / sqrt(fm^2 - fa * fb)
    update(m, fm)
    dl <- width_tol()
    if ((b - a) <= dl) return(root_best(a, b, fa, fb, n))
    if (!is.finite(x)) next
    x <- root_guard(x, a, b, dl)
    fx <- f(x)
    n <- n + 1L
    if (fx == 0) return(root_result(x, 0, x, 0, n))
    update(x, fx)
  }
}

# Illinois (Dowell and Jarratt, 1971) ------------------------------------------
#
# Regula falsi in which the value at the retained end is halved each time
# that end is kept. (x0, f0) is the retained end and (x1, f1) the newest
# point; g0 is the value used in place of f0 in the secant.
illinois_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                       eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  x0 <- a; f0 <- fa; g0 <- fa
  x1 <- b; f1 <- fb
  repeat {
    lo <- min(x0, x1)
    hi <- max(x0, x1)
    dl <- root_delta(if (abs(f0) < abs(f1)) x0 else x1, tol, eps)
    if ((hi - lo) <= dl) return(root_best(x0, x1, f0, f1, n))
    if (n >= maxit) return(root_best(x0, x1, f0, f1, n, FALSE))
    x2 <- x1 - f1 * (x1 - x0) / (f1 - g0)
    if (!is.finite(x2)) x2 <- lo + (hi - lo) / 2
    x2 <- root_guard(x2, lo, hi, dl)
    f2 <- f(x2)
    n <- n + 1L
    if (f2 == 0) return(root_result(x2, 0, x2, 0, n))
    if ((f2 < 0) != (f1 < 0)) {
      x0 <- x1; f0 <- f1; g0 <- f1
    } else {
      g0 <- g0 / 2
    }
    x1 <- x2
    f1 <- f2
  }
}

# Bisection ------------------------------------------------------------------
bisection_r <- function(f, a, b, fa, fb, tol, maxit = 1000L,
                        eps = .Machine$double.eps) {
  n <- 0L
  if (fa == 0) return(root_result(a, fa, a, fa, 0L))
  if (fb == 0) return(root_result(b, fb, b, fb, 0L))
  repeat {
    dl <- root_delta(if (abs(fa) < abs(fb)) a else b, tol, eps)
    if ((b - a) <= dl) return(root_best(a, b, fa, fb, n))
    if (n >= maxit) return(root_best(a, b, fa, fb, n, FALSE))
    m <- a + (b - a) / 2
    if (m <= a || m >= b) return(root_best(a, b, fa, fb, n))
    fm <- f(m)
    n <- n + 1L
    if (fm == 0) return(root_result(m, 0, m, 0, n))
    if ((fm < 0) == (fa < 0)) {
      a <- m; fa <- fm
    } else {
      b <- m; fb <- fm
    }
  }
}

root_solvers <- list(
  zeroin = zeroin_r,
  brent = brent_r,
  toms748 = toms748_r,
  chandrupatla = chandrupatla_r,
  itp = itp_r,
  itp_mid = itp_mid_r,
  ridders = ridders_r,
  illinois = illinois_r,
  bisection = bisection_r
)
