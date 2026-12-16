# How accurate are results at the tolerances the root searches use today?
#
#   Rscript 11-tolerance-accuracy.R <library with gsDesign> <out.rds>
#
# The library must hold gsDesign with patches 0001 to 0004: every search
# calls gsUniroot(), and ciBinomial() still searches at the default tolerance,
# .Machine$double.eps^0.25 (about 1.2e-4). gsUniroot() is replaced in the
# namespace by a wrapper that sets the tolerance of the searches that do not
# pass one and counts their iterations.

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
out <- args[[2L]]
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(gsDesign))
stopifnot(startsWith(
  normalizePath(getNamespaceInfo("gsDesign", "path")), normalizePath(lib)
))

ns <- asNamespace("gsDesign")
orig <- ns$gsUniroot
state <- new.env()
state$tol <- NULL
reset <- function(tol = NULL) {
  state$tol <- tol
  state$iter <- 0L
  state$calls <- 0L
}
wrapper <- function(f, ..., tol) {
  if (!missing(tol)) {
    return(orig(f, ..., tol = tol))
  }
  res <- if (is.null(state$tol)) orig(f, ...) else orig(f, ..., tol = state$tol)
  state$iter <- state$iter + res$iter
  state$calls <- state$calls + 1L
  res
}
unlockBinding("gsUniroot", ns)
assign("gsUniroot", wrapper, ns)
lockBinding("gsUniroot", ns)

default_tol <- .Machine$double.eps^0.25
rel_err <- function(x, ref) abs(x - ref) / abs(ref)

# 1. ciBinomial(): accuracy of the limits and cost, by tolerance --------------

tables <- expand.grid(
  x1 = c(1, 2, 8, 20, 50), x2 = c(0, 2, 10, 40), n = c(50, 500, 15000, 1e6),
  scale = c("Difference", "RR", "OR"), stringsAsFactors = FALSE
)
# The relative risk and the odds ratio have no finite lower limit for x2 = 0
tables <- tables[!(tables$x2 == 0 & tables$scale != "Difference"), ]
tables <- tables[tables$x1 <= tables$n & tables$x2 <= tables$n, ]
# ciBinomial() stops for an observed difference of 1 (all events in one group
# and none in the other): "delta0 not on interval (-1, 1)"
tables <- tables[!(tables$x1 == tables$n & tables$x2 == 0), ]
limits <- function(tol) {
  reset(tol)
  t0 <- proc.time()[["elapsed"]]
  v <- t(vapply(seq_len(nrow(tables)), function(i) {
    z <- tables[i, ]
    unlist(ciBinomial(x1 = z$x1, x2 = z$x2, n1 = z$n, n2 = z$n, scale = z$scale))
  }, numeric(2)))
  list(
    v = v, calls = state$calls, iter = state$iter / state$calls,
    seconds = proc.time()[["elapsed"]] - t0
  )
}
reference <- limits(1e-15)
tols <- c(default = default_tol, "1e-6" = 1e-6, "1e-8" = 1e-8, "1e-10" = 1e-10,
          "1e-12" = 1e-12, "1e-14" = 1e-14)
by_tol <- lapply(tols, limits)
ci_tol <- do.call(rbind, lapply(names(tols), function(nm) {
  r <- by_tol[[nm]]
  e <- rel_err(r$v, reference$v)
  finite <- is.finite(e)
  data.frame(
    tol = nm, searches = r$calls, mean_iter = r$iter, seconds = r$seconds,
    max = max(e[finite]), q99 = unname(stats::quantile(e[finite], 0.99)),
    median = stats::median(e[finite]), stringsAsFactors = FALSE
  )
}))
ci_cases <- cbind(
  tables,
  lower = by_tol$default$v[, 1], upper = by_tol$default$v[, 2],
  lower_ref = reference$v[, 1], upper_ref = reference$v[, 2]
)
ci_cases$err_lower <- rel_err(ci_cases$lower, ci_cases$lower_ref)
ci_cases$err_upper <- rel_err(ci_cases$upper, ci_cases$upper_ref)

# One-sided p-values at the reported limits of the difference: 0.025 at an
# exact limit
reset(NULL)
examples <- data.frame(
  x1 = c(8, 20, 2, 2, 20, 0), x2 = c(2, 10, 10, 0, 5, 0),
  n1 = c(15000, 15000, 15000, 15000, 30000, 10),
  n2 = c(15000, 15000, 15000, 15000, 30000, 20),
  adj = c(0, 0, 0, 0, 0, 1)
)
examples <- cbind(examples, t(vapply(seq_len(nrow(examples)), function(i) {
  z <- examples[i, ]
  p_at <- function(delta0, upper) {
    stats::pnorm(
      testBinomial(x1 = z$x1, x2 = z$x2, n1 = z$n1, n2 = z$n2, delta0 = delta0, adj = z$adj),
      lower.tail = upper
    )
  }
  reset(NULL)
  d <- unlist(ciBinomial(x1 = z$x1, x2 = z$x2, n1 = z$n1, n2 = z$n2, adj = z$adj))
  reset(1e-15)
  r <- unlist(ciBinomial(x1 = z$x1, x2 = z$x2, n1 = z$n1, n2 = z$n2, adj = z$adj))
  reset(NULL)
  c(
    lower = d[[1]], lower_ref = r[[1]], upper = d[[2]], upper_ref = r[[2]],
    p_lower = p_at(d[[1]], FALSE), p_upper = p_at(d[[2]], TRUE)
  )
}, numeric(6))))

# 2. The other searches at the default tolerance ------------------------------

both <- function(label, expr) {
  e <- substitute(expr)
  env <- parent.frame()
  reset(NULL)
  a <- eval(e, env)
  n <- state$calls
  reset(1e-13)
  b <- eval(e, env)
  reset(NULL)
  data.frame(
    result = label, searches = n, max_abs = max(abs(a - b)),
    max_rel = max(abs(a - b) / pmax(abs(b), 1e-300)), stringsAsFactors = FALSE
  )
}
x <- gsDesign(k = 4, test.type = 2, sfu = sfHSD, sfupar = -2)
d <- gsDesign(k = 3, test.type = 1, sfu = sfLDOF)
sx <- gsDesign(k = 2, n.fix = 100, timing = 0.5, sfu = sfHSD, sfupar = -20, alpha = 0.025, beta = 0.1)
ssr <- function() {
  ssrCP(z1 = seq(-3, 3, 0.5), x = sx, beta = 0.1, cpadj = c(0.3, 0.9), maxinc = 2, theta = NULL)
}
other_sites <- rbind(
  both("gsPI(): limits on the z scale, 3 interim analyses", unlist(lapply(1:3, function(i) {
    gsPI(x, i = i, zi = c(0.8, 1.4, 2.1)[i], j = 4, level = 0.95)
  }))),
  both("sequentialPValue(): z = 2.2, 2.5, 2.9", sequentialPValue(
    gsD = d, n.I = d$n.I, Z = c(2.2, 2.5, 2.9), interval = c(1e-6, 0.4)
  )),
  both("sequentialPValue(): z = 0.5, 1.0, 4.2", sequentialPValue(
    gsD = d, n.I = d$n.I, Z = c(0.5, 1.0, 4.2), interval = c(1e-9, 0.4)
  )),
  both("sfTDist(): spending at 3 times", sfTDist(
    0.025, c(0.25, 0.5, 0.75), c(0.25, 0.5, 0.75, 0.1, 0.4, 0.8)
  )$spend),
  both("Power.ssrCP(): expected sample size", Power.ssrCP(
    x = ssr(), theta = c(0, 0.5, 1) * sx$delta
  )$en),
  both("Power.ssrCP(): power", Power.ssrCP(
    x = ssr(), theta = c(0, 0.5, 1) * sx$delta
  )$Power)
)

# 3. gsSurv() passes its tolerance on to gsDesign() ---------------------------
#
# gsSurv(tol = ) is the tolerance of the searches for analysis times and also
# becomes gsDesign(tol = ), whose own default is 1e-6. Compare the default of
# gsSurv() and 1e-6 with a reference at 1e-8.

surv <- function(tol, type, k) {
  tryCatch(
    gsSurv(
      k = k, test.type = type, lambdaC = log(2) / 6, hr = 0.6, eta = 0.01,
      gamma = 8, R = 12, minfup = 12, T = 24, tol = tol
    ),
    error = function(e) conditionMessage(e)
  )
}
relmax <- function(u, v) max(abs(u - v) / abs(v))
gssurv <- do.call(rbind, lapply(1:6, function(type) {
  do.call(rbind, lapply(2:5, function(k) {
    a <- surv(default_tol, type, k)
    b <- surv(1e-6, type, k)
    r <- surv(1e-8, type, k)
    failed <- Filter(is.character, list(a, b, r))
    if (length(failed)) {
      return(data.frame(
        type = type, k = k, error = failed[[1L]], n_default = NA, upper_default = NA,
        lower_default = NA, power_default = NA, n_1e6 = NA, upper_1e6 = NA,
        lower_1e6 = NA, power_1e6 = NA, stringsAsFactors = FALSE
      ))
    }
    data.frame(
      type = type, k = k, error = NA_character_,
      n_default = relmax(a$n.I, r$n.I),
      upper_default = relmax(a$upper$bound, r$upper$bound),
      lower_default = if (type > 1) relmax(a$lower$bound, r$lower$bound) else NA,
      power_default = abs(sum(a$upper$prob[, 2]) - sum(r$upper$prob[, 2])),
      n_1e6 = relmax(b$n.I, r$n.I),
      upper_1e6 = relmax(b$upper$bound, r$upper$bound),
      lower_1e6 = if (type > 1) relmax(b$lower$bound, r$lower$bound) else NA,
      power_1e6 = abs(sum(b$upper$prob[, 2]) - sum(r$upper$prob[, 2])),
      stringsAsFactors = FALSE
    )
  }))
}))

# 4. The smallest tolerance gsDesign() accepts in practice --------------------

floor_tols <- c(1e-6, 1e-7, 1e-8, 1e-9, 1e-10, 1e-12)
gsdesign_floor <- do.call(rbind, lapply(1:6, function(type) {
  do.call(rbind, lapply(c(3, 4, 5), function(k) {
    outcome <- vapply(floor_tols, function(tol) {
      tryCatch({
        gsDesign(k = k, test.type = type, tol = tol)
        "ok"
      }, error = function(e) conditionMessage(e))
    }, character(1))
    data.frame(type = type, k = k, tol = floor_tols, outcome = outcome, stringsAsFactors = FALSE)
  }))
}))

saveRDS(list(
  r = R.version.string, gsDesign = as.character(utils::packageVersion("gsDesign")),
  ci_tol = ci_tol, ci_cases = ci_cases, examples = examples,
  other_sites = other_sites, gssurv = gssurv, gsdesign_floor = gsdesign_floor
), out)

options(width = 200)
print(ci_tol, row.names = FALSE, digits = 3)
cat("\nLargest relative error of a limit at the default tolerance, by scale and n:\n")
print(tapply(
  pmax(ci_cases$err_lower, ci_cases$err_upper), list(ci_cases$scale, ci_cases$n), max
), digits = 3)
print(examples, row.names = FALSE, digits = 8)
print(other_sites, row.names = FALSE, digits = 3)
print(gssurv, row.names = FALSE, digits = 2)
print(table(gsdesign_floor$tol, gsdesign_floor$outcome))
