# Write tests/testit/fixtures/root-fixtures.R for gsDesign: the results of
# the functions that find a root with uniroot(), pinned at their current
# values. tests/testit/test-root-regression.R compares against them.
#
# Run with the gsDesign to take the values from installed (master at the
# time of writing):
#
#   Rscript 06-make-root-fixtures.R <gsDesign checkout>/tests/testit/fixtures/root-fixtures.R
#
# harness/run-cases.R checks with the tracer that the cases reach all 32
# calls of uniroot() in the package.
#
# tol is the relative tolerance of the comparison: 1e-10 where the root is
# found to 1e-6 or better, as in the fixtures for numerical integration, and
# 1e-6 where it is found to the default tolerance of uniroot(), 1.22e-4.

out <- commandArgs(trailingOnly = TRUE)[[1L]]
suppressPackageStartupMessages(library(gsDesign))

cases <- list(
  list(
    title = "gsDesign() sample size of one-sided designs",
    tol = "1e-10",
    code = '
x <- gsDesign(k = 3, test.type = 1)
pocock <- gsDesign(k = 3, test.type = 1, sfu = "Pocock")
value <- c(x$n.I, x$upper$bound, pocock$n.I, pocock$upper$bound)'
  ),
  list(
    title = "gsDesign() sample size of two-sided symmetric designs",
    tol = "1e-10",
    code = '
x <- gsDesign(k = 3, test.type = 2, sfu = sfHSD, sfupar = -2)
wt <- gsDesign(k = 4, test.type = 2, sfu = "WT", sfupar = 0.25)
of <- gsDesign(k = 5, test.type = 2, sfu = "OF", beta = 0.2)
value <- c(
  x$n.I, x$upper$bound, wt$n.I, wt$upper$bound, of$n.I, of$upper$bound
)'
  ),
  list(
    title = "gsDesign() sample size and futility bounds of asymmetric designs",
    tol = "1e-10",
    code = '
x3 <- gsDesign(k = 3, test.type = 3, beta = 0.2)
x4 <- gsDesign(k = 4, test.type = 4, timing = c(0.3, 0.6, 0.8))
value <- c(x3$n.I, x3$lower$bound, x4$n.I, x4$lower$bound)'
  ),
  list(
    title = "gsDesign() sample size with lower bound spending under the null",
    tol = "1e-10",
    code = '
x5 <- gsDesign(k = 3, test.type = 5, astar = 0.1)
x6 <- gsDesign(k = 3, test.type = 6, astar = 0.1)
value <- c(x5$n.I, x5$lower$bound, x6$n.I, x6$lower$bound)'
  ),
  list(
    title = "gsDesign() harm bounds and the futility bounds that follow them",
    tol = "1e-10",
    code = '
x7 <- gsDesign(k = 3, test.type = 7, astar = 0.1)
x8 <- gsDesign(k = 3, test.type = 8, astar = 0.1)
value <- c(
  x7$n.I, x7$lower$bound, x7$harm$bound,
  x8$n.I, x8$lower$bound, x8$harm$bound
)'
  ),
  list(
    title = "gsDesign() sample size with skipped bounds",
    tol = "1e-10",
    code = '
x <- gsDesign(k = 3, test.type = 4, testLower = c(TRUE, FALSE, FALSE))
y <- gsDesign(k = 3, test.type = 4, testUpper = c(FALSE, TRUE, TRUE))
value <- c(x$n.I, x$lower$bound[1], y$n.I, y$upper$bound[2:3])'
  ),
  list(
    title = "sfTDist() degrees of freedom from three points",
    tol = "1e-6",
    code = '
value <- sfTDist(1, 1:3 / 4, c(.25, .5, .75, .1, .2, .5))$spend'
  ),
  list(
    title = "sequentialPValue()",
    tol = "1e-6",
    code = '
x <- gsDesign(k = 3, test.type = 1, n.fix = 100)
value <- c(
  sequentialPValue(gsD = x, n.I = x$n.I[1:2], Z = c(1.5, 2.2)),
  sequentialPValue(
    gsD = x, n.I = c(40, 80, 110), Z = c(1, 1.8, 2.4), usTime = c(.4, .8, 1)
  )
)'
  ),
  list(
    title = "Power.ssrCP() change points of the sample size adaptation",
    tol = "1e-6",
    code = '
x <- gsDesign(k = 2, n.fix = 100, timing = 0.5, sfu = sfHSD, sfupar = -12)
y <- ssrCP(
  x = x, z1 = seq(0, 4, 0.5), overrun = 25, beta = 0.1,
  cpadj = c(0.3, 0.9), maxinc = 2, z2 = z2NC
)
p <- Power.ssrCP(x = y, theta = c(0, 0.5, 1) * x$delta)
value <- c(p$Power, p$en)'
  ),
  list(
    title = "ciBinomial() limits for the difference, relative risk and odds ratio",
    tol = "1e-6",
    code = '
value <- c(
  unlist(ciBinomial(x1 = 20, x2 = 10, n1 = 100, n2 = 100)),
  unlist(ciBinomial(x1 = 20, x2 = 10, n1 = 100, n2 = 100, scale = "RR")),
  unlist(ciBinomial(x1 = 20, x2 = 10, n1 = 100, n2 = 100, scale = "OR")),
  unlist(ciBinomial(x1 = 0, x2 = 4, n1 = 50, n2 = 60)),
  unlist(ciBinomial(x1 = 2, x2 = 9, n1 = 50, n2 = 60, scale = "RR"))
)'
  ),
  list(
    title = "gsPI() prediction interval",
    tol = "1e-6",
    code = '
value <- gsPI(gsDesign(k = 3, test.type = 4), i = 1, zi = 1, j = 2)'
  ),
  list(
    title = "ciBinomialExact() Blaker limits",
    tol = "1e-10",
    code = '
value <- unlist(lapply(c(1, 7, 19), function(x) {
  ciBinomialExact(x, 20, method = "blaker")[c("conf.low", "conf.high")]
}))'
  ),
  list(
    title = "nSurv() accrual and follow-up duration",
    tol = "1e-6",
    code = '
solve <- function(...) {
  nSurv(lambdaC = log(2) / 6, hr = 0.5, eta = 0.001, gamma = 6, R = 25, ...)
}
lf_T <- solve(minfup = 12, T = NULL)
lf_minfup <- solve(T = 36, minfup = NULL)
sch_T <- solve(minfup = 12, T = NULL, method = "Schoenfeld")
sch_minfup <- solve(T = 36, minfup = NULL, method = "Schoenfeld")
value <- c(
  lf_T$T, lf_T$n, lf_minfup$minfup, lf_minfup$n,
  sch_T$T, sch_T$n, sch_minfup$minfup, sch_minfup$n
)'
  ),
  list(
    title = "gsSurv() analysis times and follow-up duration",
    tol = "1e-6",
    code = '
x <- gsSurv(
  k = 3, test.type = 4, lambdaC = log(2) / 6, hr = 0.6, eta = 0.01,
  gamma = 8, R = 12, minfup = 12, T = 24
)
y <- gsSurv(
  k = 2, test.type = 1, lambdaC = log(2) / 6, hr = 0.6, eta = 0.01,
  gamma = 30, R = 12, minfup = NULL, T = NULL
)
value <- c(x$n.I, x$T, rowSums(x$eNC + x$eNE), y$n.I, y$T, y$minfup)'
  ),
  list(
    title = "tEventsIA() time of an interim analysis",
    tol = "1e-6",
    code = '
x <- gsSurv(
  k = 2, test.type = 1, lambdaC = log(2) / 6, hr = 0.6, eta = 0.01,
  gamma = 8, R = 12, minfup = 12, T = 24
)
y <- tEventsIA(x, timing = 0.4)
value <- c(y$T, y$eDC, y$eDE)'
  ),
  list(
    title = "gsSurvPower() analysis times for target events",
    tol = "1e-6",
    code = '
design <- gsSurv(
  k = 3, test.type = 4, alpha = 0.025, sided = 1, beta = 0.1,
  lambdaC = log(2) / 12, hr = 0.7, eta = 0.01, gamma = 10, R = 16,
  minfup = 12, T = 28
)
p <- gsSurvPower(x = design, hr = 0.8, targetEvents = design$n.I)
value <- c(p$power, p$T)'
  ),
  list(
    title = "gsCAFutilitySpending() total beta at fixed information",
    tol = "1e-10",
    code = '
x <- gsDesign(k = 2, test.type = 4, sflpar = 0)
prior <- list(z = c(0, x$delta), wgts = c(.2, .8))
fit <- gsCAFutilitySpending(
  x, gsCPOS(1, x, prior$z, prior$wgts),
  prior = prior, control = list(start = 1)
)
value <- unlist(
  fit$caFutilitySpending[c("sflpar", "achieved_ca", "achieved_beta")]
)'
  ),
  list(
    title = "gsCPFutilitySpending() spending parameter",
    tol = "1e-10",
    code = '
x <- gsDesign(
  k = 3, test.type = 4, timing = c(.5, .75), sfu = sfLDOF,
  sfl = sfHSD, sflpar = 1, testLower = c(TRUE, FALSE, FALSE)
)
fit <- gsCPFutilitySpending(x, target_cp = .3, i = 1)
value <- unlist(fit$cpFutilitySpending[c("achieved_cp", "sflpar")])'
  )
)

fmt <- function(x) {
  x <- sprintf("%.15g", x)
  lines <- character(0)
  line <- "      "
  for (i in seq_along(x)) {
    piece <- paste0(x[i], if (i < length(x)) ", " else "")
    if (nchar(line) + nchar(piece) > 79 && nchar(line) > 6) {
      lines <- c(lines, sub(" +$", "", line))
      line <- "      "
    }
    line <- paste0(line, piece)
  }
  c(lines, line)
}

blocks <- lapply(cases, function(case) {
  code <- strsplit(sub("^\n", "", case$code), "\n", fixed = TRUE)[[1L]]
  env <- new.env(parent = globalenv())
  eval(parse(text = code), envir = env)
  value <- unname(env$value)
  if (!is.numeric(value) || !all(is.finite(value))) {
    stop("case '", case$title, "' does not give finite numbers")
  }
  c(
    "  list(",
    sprintf("    name = %s,", deparse(case$title)),
    sprintf("    tolerance = %s,", case$tol),
    "    code = '",
    code,
    "',",
    "    value = c(",
    fmt(value),
    "    )",
    "  )"
  )
})
body <- character(0)
for (i in seq_along(blocks)) {
  b <- blocks[[i]]
  if (i < length(blocks)) b[length(b)] <- paste0(b[length(b)], ",")
  body <- c(body, b)
}

header <- c(
  sprintf(
    "# Generated by analysis/06-make-root-fixtures.R (nanxstats/gsdesign-uniroot)"
  ),
  sprintf(
    "# from gsDesign %s with %s.",
    as.character(utils::packageVersion("gsDesign")), R.version.string
  ),
  "# Each case runs `code` and compares `value` with the numbers below, which",
  "# are given to 15 significant digits. Do not edit by hand.",
  "root_fixtures <- list("
)
writeLines(c(header, body, ")"), out)
cat(length(cases), "cases written to", out, "\n")
