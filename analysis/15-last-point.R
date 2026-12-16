# Where is the last point at which uniroot() evaluates the function, relative
# to the root it returns? Code that keeps what its function computed last
# gets the result for that point.
#
#   Rscript 15-last-point.R <trace-dir> <out.rds>
#
# The traces must come from an R whose uniroot() does not evaluate the
# function again at the root (R >= 4.7.0), or from the emulation of the old
# behavior with that evaluation left out. zeroin stops when half the bracket
# is at most tol_act = 2 * eps * |root| + tol / 2, and a step is never
# shorter than tol_act, so the search typically ends with a step of exactly
# that length away from the best point, to the other side of the root.

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
out <- args[[2L]]

files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE)
rows <- list()
r_version <- NA_character_
for (file in files) {
  item <- readRDS(file)
  r_version <- item$r
  for (rec in item$records) {
    if (is.null(rec$result) || !length(rec$x)) next
    root <- rec$result$root
    distance <- abs(rec$x[length(rec$x)] - root)
    tol_act <- 2 * .Machine$double.eps * abs(root) + rec$tol / 2
    rows[[length(rows) + 1L]] <- data.frame(
      site = rec$site, tol = rec$tol, distance = distance, tol_act = tol_act,
      last = if (distance == 0) {
        "the root"
      } else if (abs(distance - tol_act) <= 1e-9 * tol_act + 4 * .Machine$double.eps * abs(root)) {
        "tol_act away from the root"
      } else {
        "another point"
      },
      stringsAsFactors = FALSE
    )
  }
}
rows <- do.call(rbind, rows)
saveRDS(list(r = r_version, rows = rows), out)
cat(r_version, "\n", nrow(rows), "searches; the last point evaluated is:\n")
print(table(rows$last))
print(round(100 * prop.table(table(rows$last)), 1))
