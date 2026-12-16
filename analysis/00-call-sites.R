# List the calls of uniroot() in the R code of gsDesign: file, line, the
# function that contains the call, and the tolerance it passes.
#
#   Rscript 00-call-sites.R <gsDesign source> <out.csv>

args <- commandArgs(trailingOnly = TRUE)
src <- args[[1L]]
out <- args[[2L]]

rows <- list()
for (file in list.files(file.path(src, "R"), pattern = "\\.R$", full.names = TRUE)) {
  exprs <- parse(file, keep.source = TRUE)
  pd <- utils::getParseData(exprs)
  calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "uniroot", ]
  if (!nrow(calls)) next
  top <- pd[pd$parent == 0 & pd$token == "expr", ]
  for (i in seq_len(nrow(calls))) {
    line <- calls$line1[i]
    # The top-level assignment that contains the call names the function
    j <- which(top$line1 <= line & top$line2 >= line)[1L]
    kids <- pd[pd$parent == top$id[j], ]
    name <- pd$text[pd$parent == kids$id[1L] & pd$token %in% c("SYMBOL", "STR_CONST")][1L]
    # The call is the grandparent of the function name, with or without `stats::`
    id <- pd$parent[pd$id == pd$parent[pd$id == calls$id[i]]]
    text <- paste(utils::getParseText(pd, id), collapse = " ")
    e <- parse(text = text, keep.source = FALSE)[[1L]]
    tol <- if ("tol" %in% names(e)) paste(deparse(e$tol), collapse = " ") else "default"
    rows[[length(rows) + 1L]] <- data.frame(
      file = basename(file), line = line, `function` = name, tol = tol,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
}
rows <- do.call(rbind, rows)
description <- read.dcf(file.path(src, "DESCRIPTION"))
con <- file(out, "w")
writeLines(c(
  sprintf(
    "# Calls of uniroot() in the R code of gsDesign %s, written by 00-call-sites.R.",
    description[1L, "Version"]
  ),
  "# line: line of the call; function: top-level function that contains it;",
  "# tol: the tolerance argument as written, or default (.Machine$double.eps^0.25)."
), con)
utils::write.csv(rows, con, row.names = FALSE)
close(con)
cat(nrow(rows), "calls in", length(unique(rows$file)), "files\n")
