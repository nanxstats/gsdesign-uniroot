# How much do the pinned regression values move when the root finder takes
# another path?
#
# Platforms differ in the last bits of the objective (math library, fused
# multiply-add, compiler), and a root finder can amplify such noise: a
# different branch gives another root within the tolerance. Here every value
# of every objective passed to uniroot() is perturbed by relative noise of a
# given amplitude, the fixture cases are rerun, and the largest relative
# change of each pinned value is recorded. The fixture tolerances have to
# exceed the changes seen at realistic amplitudes (1e-15) by a wide margin.
#
#   Rscript 07-fixture-sensitivity.R <gsDesign lib> <root-fixtures.R> <out.rds>
#
# The library must hold gsDesign with stats::uniroot() (master).

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
fixtures <- args[[2L]]
out <- args[[3L]]

.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(gsDesign))
this_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])))
source(file.path(this_dir, "harness", "tracer.R"))
source(fixtures, local = TRUE)

amplitude <- 0
uniroot_tracer$install(perturb = function(v) {
  if (amplitude == 0 || !is.numeric(v) || length(v) != 1L || !is.finite(v)) {
    return(v)
  }
  v + (abs(v) + 1) * amplitude * (2 * stats::runif(1) - 1)
})

run_case <- function(case) {
  env <- new.env(parent = globalenv())
  eval(parse(text = case$code), envir = env)
  unname(env$value)
}

rel_change <- function(value, pinned) {
  max(abs(value - pinned) / pmax(abs(pinned), 1e-300))
}

amplitudes <- c(0, 1e-15, 1e-13, 1e-11)
seeds <- 1:25
res <- list()
for (amp in amplitudes) {
  for (seed in if (amp == 0) 1L else seeds) {
    amplitude <- amp
    set.seed(seed)
    for (case in root_fixtures) {
      value <- tryCatch(run_case(case), error = function(e) NULL)
      res[[length(res) + 1L]] <- data.frame(
        name = case$name, tolerance = case$tolerance, amplitude = amp,
        seed = seed, failed = is.null(value),
        max_rel = if (is.null(value)) NA_real_ else rel_change(value, case$value),
        mean_rel = if (is.null(value)) {
          NA_real_
        } else {
          # The measure used by all.equal()
          sum(abs(value - case$value)) / sum(abs(case$value))
        }
      )
    }
  }
}
res <- do.call(rbind, res)
saveRDS(res, out)

worst <- aggregate(cbind(max_rel, mean_rel) ~ name + tolerance + amplitude, res, max)
tab <- reshape(
  worst[, c("name", "tolerance", "amplitude", "mean_rel")],
  idvar = c("name", "tolerance"), timevar = "amplitude", direction = "wide"
)
print(format(tab, digits = 2), row.names = FALSE)
cat("failed runs:", sum(res$failed), "\n")
