# Check that the regression cases in root-fixtures.R reach every call of a
# root finder in the R code of gsDesign.
#
#   Rscript run-cases.R <library with gsDesign> <gsDesign source> [out.rds]
#
# The library must hold the gsDesign built from the source, installed with
# --with-keep.source. The calls of uniroot() and gsUniroot() are found in
# the parsed source. The tracer records the line of the statement a call is
# made from, so a recorded site belongs to the first call at or after it.

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
src <- args[[2L]]
harness <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))

.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(gsDesign))
stopifnot(startsWith(
  normalizePath(getNamespaceInfo("gsDesign", "path")), normalizePath(lib)
))

calls <- do.call(rbind, lapply(
  list.files(file.path(src, "R"), pattern = "[.]R$", full.names = TRUE),
  function(file) {
    pd <- utils::getParseData(parse(file, keep.source = TRUE))
    hit <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% c("uniroot", "gsUniroot"), ]
    if (!nrow(hit)) {
      return(NULL)
    }
    data.frame(file = basename(file), line = hit$line1, stringsAsFactors = FALSE)
  }
))
calls$searches <- 0L
calls$cases <- ""

source(file.path(harness, "tracer.R"))
uniroot_tracer$install()
source(file.path(src, "tests", "testit", "fixtures", "root-fixtures.R"), local = TRUE)
seen <- 0L
for (case in root_fixtures) {
  eval(parse(text = case$code), envir = new.env(parent = globalenv()))
  records <- uniroot_tracer$records()
  new <- records[seq_len(length(records) - seen) + seen]
  seen <- length(records)
  for (rec in new) {
    part <- strsplit(rec$site, ":", fixed = TRUE)[[1L]]
    i <- which(calls$file == part[1L] & calls$line >= as.integer(part[2L]))[1L]
    stopifnot(!is.na(i))
    calls$searches[i] <- calls$searches[i] + 1L
    if (!grepl(case$name, calls$cases[i], fixed = TRUE)) {
      calls$cases[i] <- paste(c(if (nzchar(calls$cases[i])) calls$cases[i], case$name), collapse = "; ")
    }
  }
}
if (length(args) >= 3L) saveRDS(calls, args[[3L]])
options(width = 200)
print(calls[, c("file", "line", "searches")], row.names = FALSE)
cat(sprintf(
  "%d of %d calls reached by %d cases, %d searches\n",
  sum(calls$searches > 0L), nrow(calls), length(root_fixtures), seen
))
if (any(calls$searches == 0L)) stop("some calls are not reached")
