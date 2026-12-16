# Aggregate the replays of every solver on the traced root finding problems
# (harness/replay-solvers.R) into one row per call, solver and tolerance.
#
# Usage: Rscript 05-solver-benchmark.R <trace-dir> <out.rds>

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
out <- args[[2L]]

files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE)
rows <- list()
skipped <- 0L
failed <- character(0)
for (file in files) {
  item <- readRDS(file)
  for (rec in item$records) {
    rp <- rec$replay
    if (is.null(rp)) {
      skipped <- skipped + 1L
      next
    }
    if (!is.list(rp) || is.null(rp$site)) {
      failed <- c(failed, paste(rec$site, paste(as.character(rp), collapse = " ")))
      next
    }
    for (regime in c("site", "tight")) {
      m <- rp[[regime]]
      rows[[length(rows) + 1L]] <- data.frame(
        kind = item$kind, item = item$item, id = rec$id, site = rec$site,
        depth = rec$depth, lower = rec$lower, upper = rec$upper,
        tol = rec$tol, regime = regime, solver = colnames(m),
        n = m["n", ], root = m["root", ], f.root = m["f.root", ],
        other = m["other", ], conv = m["conv", ] == 1, time = m["time", ],
        ref = rp$ref[["root"]], ref_n = rp$ref[["n"]],
        ref_conv = rp$ref[["conv"]] == 1,
        n_uniroot = length(rec$x), root_uniroot = rec$result$root,
        # Mean time of one evaluation of the function in the traced call
        cost = rec$time_f / length(rec$x),
        row.names = NULL
      )
    }
  }
}
rows <- do.call(rbind, rows)
saveRDS(rows, out)
cat("calls replayed:", nrow(rows) / length(unique(rows$solver)) / 2,
  " skipped:", skipped, " failed:", length(failed), "\n")
if (length(failed)) print(utils::head(table(failed), 20))
