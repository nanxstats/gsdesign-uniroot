# Cost of one search apart from the evaluations of the function: a cheap
# function, so that the time is that of the root finder itself.
#
#   Rscript 14-call-overhead.R <library with gsDesign that has gsUniroot()> <out.rds>

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
out <- args[[2L]]
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(gsDesign))
own <- gsDesign:::gsUniroot

f <- function(x) x^3 - x - 1
iter <- stats::uniroot(f, c(1, 2))$iter
stopifnot(own(f, c(1, 2))$iter == iter)

# Microseconds per search: the smallest of `reps` means over `n` searches
per_call <- function(expr, n = 50000L, reps = 9L) {
  e <- substitute(expr)
  env <- parent.frame()
  min(vapply(seq_len(reps), function(i) {
    system.time(for (j in seq_len(n)) eval(e, env))[["elapsed"]]
  }, numeric(1))) / n * 1e6
}
res <- data.frame(
  search = c(
    "stats::uniroot(f, c(1, 2))", "gsUniroot(f, c(1, 2))",
    "gsUniroot(f, c(1, 2), f.lower = -1, f.upper = 5)", "f(1.3), one evaluation"
  ),
  microseconds = c(
    per_call(stats::uniroot(f, c(1, 2))),
    per_call(own(f, c(1, 2))),
    per_call(own(f, c(1, 2), f.lower = -1, f.upper = 5)),
    per_call(f(1.3))
  ),
  stringsAsFactors = FALSE
)
saveRDS(list(r = R.version.string, iter = iter, res = res), out)
cat(R.version.string, " iterations:", iter, "\n")
print(res, row.names = FALSE, digits = 3)
