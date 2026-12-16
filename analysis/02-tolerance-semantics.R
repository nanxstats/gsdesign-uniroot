# How uniroot() treats unusual tolerances, and what that does to gsDesign
# functions that pass a user-supplied tolerance through.
#
# Rscript 02-tolerance-semantics.R <library with gsDesign> <out.rds>

args <- commandArgs(TRUE)
.libPaths(c(args[1], .libPaths()))
suppressPackageStartupMessages(library(gsDesign))

# Count objective evaluations, classify the outcome
probe <- function(expr) {
  n <- 0L
  env <- parent.frame()
  warn <- character(0)
  t0 <- proc.time()[["elapsed"]]
  val <- withCallingHandlers(
    tryCatch(expr, error = function(e) structure(conditionMessage(e), class = "probe_error")),
    warning = function(w) {
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = val, warnings = unique(warn), seconds = proc.time()[["elapsed"]] - t0)
}

f_count <- 0L
f <- function(x) {
  f_count <<- f_count + 1L
  x^3 - 2
}
tols <- list(
  "default" = NULL, "1e-8" = 1e-8, "0" = 0, "-1" = -1, "-1e-300" = -1e-300,
  "c(1e-6, 1e-5)" = c(1e-6, 1e-5), "NA" = NA_real_, "NaN" = NaN, "Inf" = Inf, "-Inf" = -Inf,
  "\"1e-6\"" = "1e-6", "TRUE" = TRUE, "NULL (explicit)" = quote(NULL), "numeric(0)" = numeric(0)
)
direct <- do.call(rbind, lapply(names(tols), function(nm) {
  f_count <<- 0L
  tol <- tols[[nm]]
  r <- probe(if (nm == "default") uniroot(f, c(0, 2)) else uniroot(f, c(0, 2), tol = eval(tol)))
  err <- inherits(r$value, "probe_error")
  data.frame(
    tol = nm,
    outcome = if (err) "error" else "value",
    message = if (err) as.character(r$value) else paste(r$warnings, collapse = " | "),
    root_error = if (err) NA_real_ else abs(r$value$root - 2^(1 / 3)),
    iter = if (err) NA_integer_ else r$value$iter,
    evals = f_count,
    estim.prec = if (err) NA_real_ else r$value$estim.prec,
    stringsAsFactors = FALSE
  )
}))

# The same tolerances through the exported survival functions
design <- gsSurv(k = 2, test.type = 1)
calls <- list(
  "nSurv(T = NULL)" = function(tol) nSurv(T = NULL, tol = tol)$T,
  "nSurv(minfup = NULL)" = function(tol) nSurv(minfup = NULL, T = NULL, R = 12, gamma = 20, tol = tol)$minfup,
  "gsSurv(k = 2)" = function(tol) gsSurv(k = 2, test.type = 1, tol = tol)$T,
  "gsSurv(k = 1)" = function(tol) gsSurv(k = 1, tol = tol)$T,
  "gsSurvPower()" = function(tol) gsSurvPower(design, targetEvents = design$n.I, tol = tol)$T,
  "tEventsIA()" = function(tol) tEventsIA(design, timing = .5, tol = tol)$T,
  "gsDesign()" = function(tol) gsDesign(k = 3, tol = tol)$n.I,
  "gsSurvCalendar()" = function(tol) gsSurvCalendar(calendarTime = c(12, 24, 36), tol = tol)$T
)
through <- do.call(rbind, lapply(names(calls), function(fn) {
  do.call(rbind, lapply(names(tols)[-1], function(nm) {
    r <- probe(calls[[fn]](eval(tols[[nm]])))
    err <- inherits(r$value, "probe_error")
    data.frame(
      call = fn, tol = nm,
      outcome = if (err) "error" else "value",
      message = if (err) as.character(r$value) else paste(r$warnings, collapse = " | "),
      value = if (err) NA_character_ else paste(format(r$value, digits = 10), collapse = ", "),
      seconds = r$seconds,
      stringsAsFactors = FALSE
    )
  }))
}))

saveRDS(list(r = R.version.string, direct = direct, through = through), args[2])
options(width = 220)
cat(R.version.string, "\n")
print(direct, row.names = FALSE)
print(through[, c("call", "tol", "outcome", "seconds", "message", "value")], row.names = FALSE)
