# Time representative calls of the functions that find roots, for one
# installed version of gsDesign.
#
#   Rscript 10-timing.R <gsDesign lib> <root-fixtures.R> <label> <out.rds>
#
# Each workload is timed `reps` times in the same process after one warm-up
# run; the minimum and the median of the elapsed seconds per run are kept.
# Run one process at a time on an otherwise idle machine.

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
fixtures <- args[[2L]]
label <- args[[3L]]
out <- args[[4L]]
reps <- 7L

.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(gsDesign))
stopifnot(startsWith(
  normalizePath(getNamespaceInfo("gsDesign", "path")), normalizePath(lib)
))
source(fixtures, local = TRUE)

# Selective bounds with a harm bound, from keaven/gsDesign#390 and #391
harm_args <- list(
  k = 5, alpha = .02, beta = .32, astar = .1, timing = c(.42, .5, .64, .83),
  sfu = sfLDOF, sfupar = 1, sfl = sfHSD, sflpar = -10,
  sfharm = sfLDPocock, sfharmparam = -2,
  testUpper = c(FALSE, FALSE, TRUE, TRUE, TRUE),
  testLower = c(TRUE, TRUE, TRUE, TRUE, FALSE)
)
surv_args <- list(
  lambdaC = log(2) / 209, hr = .65, hr0 = 1, eta = -log(.98) / 12,
  gamma = c(5, 10, 15, 20), R = c(2, 2, 2, 25), ratio = 1
)

workloads <- list(
  "Fixture cases (18 groups of calls)" = function() {
    for (case in root_fixtures) {
      eval(parse(text = case$code), envir = new.env(parent = globalenv()))
    }
  },
  "gsDesign(), test.type 1 to 6, k = 3 to 5" = function() {
    for (k in 3:5) for (type in 1:6) gsDesign(k = k, test.type = type)
  },
  "gsDesign(test.type = 8), selective bounds" = function() {
    do.call(gsDesign, c(harm_args, list(test.type = 8, delta1 = log(.65))))
  },
  "gsSurv(), follow-up solved, test.type = 4" = function() {
    gsSurv(
      k = 3, test.type = 4, lambdaC = log(2) / 6, hr = 0.6, eta = 0.01,
      gamma = 30, R = 12, minfup = NULL, T = NULL
    )
  },
  "gsSurv(), follow-up solved, test.type = 8" = function() {
    do.call(gsSurv, c(
      harm_args, surv_args, list(test.type = 8, T = NULL, minfup = NULL)
    ))
  },
  "nSurv(), accrual duration solved, 4 methods" = function() {
    for (method in c("LachinFoulkes", "Schoenfeld", "Freedman", "BernsteinLagakos")) {
      nSurv(
        lambdaC = log(2) / 6, hr = .5, eta = .001, gamma = 6, R = 25,
        T = NULL, minfup = 12, method = method
      )
    }
  },
  "ciBinomialExact(method = \"blaker\"), n = 100" = function() {
    for (x in 0:100) ciBinomialExact(x, 100, method = "blaker")
  },
  "ciBinomial(), 3 scales, 20 tables" = function() {
    for (x1 in 5:24) {
      for (scale in c("Difference", "RR", "OR")) {
        ciBinomial(x1 = x1, x2 = 12, n1 = 60, n2 = 70, scale = scale)
      }
    }
  }
)

# Seconds per run: short workloads are repeated to take about 0.3 s
time_one <- function(f) {
  once <- system.time(f())[["elapsed"]]
  times <- max(1L, ceiling(0.3 / max(once, 1e-3)))
  t <- vapply(seq_len(reps), function(i) {
    gc(FALSE)
    system.time(for (j in seq_len(times)) f())[["elapsed"]] / times
  }, numeric(1))
  c(min = min(t), median = stats::median(t))
}

res <- do.call(rbind, lapply(names(workloads), function(nm) {
  t <- time_one(workloads[[nm]])
  data.frame(
    label = label, r = R.version.string, workload = nm,
    min = t[["min"]], median = t[["median"]], stringsAsFactors = FALSE
  )
}))
saveRDS(res, out)
print(res[, c("workload", "min", "median")], row.names = FALSE, digits = 4)
