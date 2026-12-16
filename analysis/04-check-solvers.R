# Check the solvers in harness/solvers.R on the test problems:
#
# 1. Every solver returns a point within its guarantee of a sign change.
# 2. zeroin_r() visits the same points as stats::uniroot() and, if a library
#    with a gsDesign that has gsUniroot() is given, as gsDesign:::gsUniroot().
# 3. Evaluation counts are compared with SciPy (results/04-scipy.csv, from
#    04-check-solvers.py) and with the itp package, if installed.
#
# 4. The TOMS 748 solver is compared with Boost.Math, if the shared library
#    built from harness/boost/boost_toms748.cpp is given.
#
# Usage: Rscript 04-check-solvers.R [library with gsDesign] [library with itp]
#   [boost_toms748.so]   (from the analysis directory)

args <- commandArgs(trailingOnly = TRUE)
source("harness/solvers.R")

erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1
step <- function(x) ifelse(x < 0, 0, 1)
arctan <- atan

problems <- read.csv("data/test-problems.csv", comment.char = "#")
eps <- .Machine$double.eps
tols <- c(eps^0.25, 1e-8, 1e-12)

make <- function(expr) {
  e <- parse(text = expr)[[1L]]
  function(x) eval(e)
}

rows <- list()
for (i in seq_len(nrow(problems))) {
  f <- make(problems$expr[i])
  a <- problems$a[i]
  b <- problems$b[i]
  fa <- f(a)
  fb <- f(b)
  for (tol in tols) {
    for (name in names(root_solvers)) {
      xs <- numeric(0)
      g <- function(x) {
        xs[length(xs) + 1L] <<- x
        f(x)
      }
      res <- root_solvers[[name]](g, a, b, fa, fb, tol)
      dl <- root_delta(res$root, tol)
      # A sign change within the guarantee of the root
      ok <- if (name == "itp_mid") {
        sign(f(res$root - dl)) * sign(f(res$root + dl)) <= 0
      } else {
        identical(res$f.root, f(res$root)) && (res$f.root == 0 || (
          sign(res$f.root) * sign(res$f.other) < 0 &&
            abs(res$other - res$root) <= dl
        ))
      }
      rows[[length(rows) + 1L]] <- data.frame(
        id = problems$id[i], family = problems$family[i], solver = name,
        tol = tol, n = res$n, root = res$root, conv = res$conv, ok = ok,
        inside = all(xs > a & xs < b), counted = length(xs) == res$n
      )
    }
  }
}
out <- do.call(rbind, rows)
# Comparisons with other implementations, filled in below
checks <- list()

cat("solver runs:", nrow(out), "\n")
cat("converged:", sum(out$conv), " guarantee holds:", sum(out$ok),
  " points inside the interval:", sum(out$inside),
  " evaluations counted:", sum(out$counted), "\n")
if (any(!out$ok | !out$conv)) print(out[!out$ok | !out$conv, ])

# zeroin_r() against stats::uniroot() -----------------------------------------
same <- c(points = 0L, root = 0L, iter = 0L, total = 0L)
for (i in seq_len(nrow(problems))) {
  f <- make(problems$expr[i])
  for (tol in c(tols, 1e-15)) {
    x1 <- numeric(0)
    g1 <- function(x) {
      x1[length(x1) + 1L] <<- x
      f(x)
    }
    u <- uniroot(g1, c(problems$a[i], problems$b[i]), tol = tol)
    x2 <- numeric(0)
    g2 <- function(x) {
      x2[length(x2) + 1L] <<- x
      f(x)
    }
    z <- zeroin_r(g2, problems$a[i], problems$b[i], f(problems$a[i]), f(problems$b[i]), tol)
    same["total"] <- same["total"] + 1L
    # uniroot() first evaluates the end points; through R 4.6 it also
    # evaluates the root once more at the end
    same["points"] <- same["points"] + identical(x1[2L + seq_along(x2)], x2)
    same["root"] <- same["root"] + identical(u$root, z$root)
    same["iter"] <- same["iter"] + identical(u$iter, z$n)
  }
}
cat("\nzeroin_r() against stats::uniroot() in", R.version.string, "\n")
print(same)
checks$uniroot <- same

if (length(args) >= 1L && nzchar(args[[1L]])) {
  gsUniroot <- get("gsUniroot", envir = asNamespace(
    loadNamespace("gsDesign", lib.loc = args[[1L]])
  ))
  same <- c(points = 0L, root = 0L, froot = 0L, iter = 0L, other = 0L, total = 0L)
  for (i in seq_len(nrow(problems))) {
    f <- make(problems$expr[i])
    for (tol in c(tols, 1e-15)) {
      x1 <- numeric(0)
      g1 <- function(x) {
        x1[length(x1) + 1L] <<- x
        f(x)
      }
      fa <- f(problems$a[i])
      fb <- f(problems$b[i])
      u <- gsUniroot(g1, c(problems$a[i], problems$b[i]),
        f.lower = fa, f.upper = fb, tol = tol
      )
      x2 <- numeric(0)
      g2 <- function(x) {
        x2[length(x2) + 1L] <<- x
        f(x)
      }
      z <- zeroin_r(g2, problems$a[i], problems$b[i], fa, fb, tol)
      same["total"] <- same["total"] + 1L
      same["points"] <- same["points"] + identical(x1, x2)
      same["root"] <- same["root"] + identical(u$root, z$root)
      same["froot"] <- same["froot"] + identical(u$f.root, z$f.root)
      same["iter"] <- same["iter"] + identical(u$iter, z$n)
      same["other"] <- same["other"] +
        identical(c(u$lower, u$upper), sort(c(z$root, z$other)))
    }
  }
  cat("\nzeroin_r() against gsDesign:::gsUniroot()\n")
  print(same)
  checks$gsUniroot <- same
}

# Evaluation counts against SciPy ---------------------------------------------
if (file.exists("results/04-scipy.csv")) {
  scipy <- read.csv("results/04-scipy.csv", comment.char = "#")
  pairs <- c(brent = "brentq", toms748 = "toms748", ridders = "ridder",
    chandrupatla = "chandrupatla")
  cat("\nEvaluations after the end points, ours minus SciPy\n")
  for (name in names(pairs)) {
    ours <- out[out$solver == name, c("id", "tol", "n", "root")]
    theirs <- scipy[scipy$solver == pairs[[name]], c("id", "tol", "n", "root")]
    ours$key <- paste(ours$id, signif(ours$tol, 6))
    theirs$key <- paste(theirs$id, signif(theirs$tol, 6))
    m <- merge(ours, theirs, by = "key", suffixes = c("", ".scipy"))
    d <- m$n - m$n.scipy
    checks$scipy <- rbind(checks$scipy, data.frame(
      solver = name, runs = nrow(m), ours = sum(m$n), scipy = sum(m$n.scipy),
      same = sum(d == 0), within_1 = sum(abs(d) <= 1), min = min(d), max = max(d),
      root = max(abs(m$root - m$root.scipy) / root_delta(m$root, m$tol))
    ))
    cat(sprintf(
      "%-13s n = %3d  total ours %5d  SciPy %5d  same count %3d  within 1: %3d  range of difference [%d, %d]  max root difference / delta %.2f\n",
      name, nrow(m), sum(m$n), sum(m$n.scipy), sum(d == 0), sum(abs(d) <= 1),
      min(d), max(d),
      max(abs(m$root - m$root.scipy) / root_delta(m$root, m$tol))
    ))
  }
}

# ITP against the itp package -------------------------------------------------
if (length(args) >= 2L && requireNamespace("itp", lib.loc = args[[2L]], quietly = TRUE)) {
  d <- integer(0)
  rd <- numeric(0)
  for (i in seq_len(nrow(problems))) {
    f <- make(problems$expr[i])
    a <- problems$a[i]
    b <- problems$b[i]
    for (tol in c(eps^0.25, 1e-8)) {
      # itp() stops when the half width is at most epsilon and returns the
      # midpoint; without the relative term of delta this is itp_r(mid = TRUE)
      theirs <- tryCatch(
        itp::itp(f, c(a, b), epsilon = tol),
        error = function(e) NULL
      )
      if (is.null(theirs)) next
      ours <- itp_r(f, a, b, f(a), f(b), tol, eps = 0, mid = TRUE)
      d <- c(d, ours$n - theirs$iter)
      rd <- c(rd, abs(ours$root - theirs$root) / tol)
    }
  }
  checks$itp <- c(
    runs = length(d), same = sum(d == 0), min = min(d), max = max(d), root = max(rd)
  )
  cat(sprintf(
    "\nITP against itp::itp(): %d runs, same number of iterations in %d, range of difference [%d, %d], max root difference / epsilon %.2g\n",
    length(d), sum(d == 0), min(d), max(d), max(rd)
  ))
}

# TOMS 748 against Boost.Math -------------------------------------------------
if (length(args) >= 3L && file.exists(args[[3L]])) {
  dyn.load(args[[3L]])
  d <- integer(0)
  ours_n <- integer(0)
  theirs_n <- integer(0)
  tl <- numeric(0)
  for (i in seq_len(nrow(problems))) {
    f <- make(problems$expr[i])
    a <- problems$a[i]
    b <- problems$b[i]
    for (tol in tols) {
      theirs <- .Call("boost_toms748", f, environment(), a, b, f(a), f(b), tol)
      ours <- toms748_r(f, a, b, f(a), f(b), tol)
      ours_n <- c(ours_n, ours$n)
      theirs_n <- c(theirs_n, as.integer(theirs[3L]))
      tl <- c(tl, tol)
    }
  }
  d <- ours_n - theirs_n
  cat("\nTOMS 748 against Boost.Math toms748_solve(), ours minus Boost\n")
  checks$boost <- c(
    runs = length(d), ours = sum(ours_n), boost = sum(theirs_n), same = sum(d == 0),
    within_1 = sum(abs(d) <= 1), min = min(d), max = max(d)
  )
  for (tol in tols) {
    k <- tl == tol
    cat(sprintf(
      "tol %.3g: total ours %d  Boost %d  same count %d of %d  within 1: %d  range of difference [%d, %d]\n",
      tol, sum(ours_n[k]), sum(theirs_n[k]), sum(d[k] == 0), sum(k),
      sum(abs(d[k]) <= 1), min(d[k]), max(d[k])
    ))
  }
}

saveRDS(list(r = R.version.string, runs = out, checks = checks), "results/04-check-solvers.rds")

cat("\nEvaluations after the end points, all problems\n")
print(round(tapply(out$n, list(out$solver, signif(out$tol, 3)), sum)[names(root_solvers), ]))
