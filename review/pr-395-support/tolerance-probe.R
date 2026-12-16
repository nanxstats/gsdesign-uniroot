# What do functions that take a root finding tolerance do with unusual
# values of `tol`?
#
# Run from the root of a gsDesign checkout, with the R version to test:
#
#   Rscript tolerance-probe.R [out.csv] [library]
#
# The package is loaded from the checkout with pkgload::load_all(), or from
# `library` if given: a library the checkout was installed into (for R-devel,
# where pkgload may not load a package with compiled code yet). Each call is
# made with each tolerance; the outcome (value or error), the message and the
# elapsed time are written to the CSV file.

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "tolerance-probe.csv"
if (length(args) >= 2L) {
  suppressPackageStartupMessages(library(gsDesign, lib.loc = args[[2L]]))
} else {
  suppressMessages(pkgload::load_all(".", quiet = TRUE))
}

tols <- list(
  "1e-8" = 1e-8, "0" = 0, "-1" = -1, "-1e-300" = -1e-300,
  "c(1e-6, 1e-5)" = c(1e-6, 1e-5), "NA_real_" = NA_real_, "NaN" = NaN,
  "Inf" = Inf, "-Inf" = -Inf, "\"1e-6\"" = "1e-6", "TRUE" = TRUE,
  "NULL" = NULL, "numeric(0)" = numeric(0)
)
design <- gsSurv(k = 2, test.type = 1)
calls <- list(
  "nSurv(T = NULL)" = function(tol) nSurv(T = NULL, tol = tol)$T,
  "nSurv(minfup = NULL)" = function(tol) {
    nSurv(minfup = NULL, T = NULL, R = 12, gamma = 20, tol = tol)$minfup
  },
  "gsSurv(k = 2)" = function(tol) gsSurv(k = 2, test.type = 1, tol = tol)$T,
  "gsSurv(k = 1)" = function(tol) gsSurv(k = 1, tol = tol)$T,
  "gsSurvPower()" = function(tol) {
    gsSurvPower(design, targetEvents = design$n.I, tol = tol)$T
  },
  "tEventsIA()" = function(tol) tEventsIA(design, timing = .5, tol = tol)$T,
  "gsDesign()" = function(tol) gsDesign(k = 3, tol = tol)$n.I,
  "gsSurvCalendar()" = function(tol) {
    gsSurvCalendar(calendarTime = c(12, 24, 36), tol = tol)$T
  }
)

res <- do.call(rbind, lapply(names(calls), function(fn) {
  do.call(rbind, lapply(seq_along(tols), function(i) {
    t0 <- proc.time()[["elapsed"]]
    val <- suppressWarnings(tryCatch(
      paste(format(calls[[fn]](tols[[i]]), digits = 10), collapse = ", "),
      error = function(e) structure(conditionMessage(e), class = "probe_error")
    ))
    err <- inherits(val, "probe_error")
    data.frame(
      call = fn, tol = names(tols)[i],
      outcome = if (err) "error" else "value",
      value = if (err) NA_character_ else val,
      message = if (err) gsub("\\s+", " ", as.character(val)) else NA_character_,
      seconds = round(proc.time()[["elapsed"]] - t0, 3),
      stringsAsFactors = FALSE
    )
  }))
}))

con <- file(out, "w")
writeLines(c(
  paste("#", R.version.string),
  paste("# gsDesign", as.character(utils::packageVersion("gsDesign")))
), con)
utils::write.csv(res, con, row.names = FALSE, na = "")
close(con)

wide <- reshape(
  transform(res, outcome = ifelse(outcome == "error", "E", "v"))[, c("call", "tol", "outcome")],
  idvar = "call", timevar = "tol", direction = "wide"
)
names(wide) <- sub("^outcome\\.", "", names(wide))
cat(R.version.string, "\n")
print(wide, row.names = FALSE)
