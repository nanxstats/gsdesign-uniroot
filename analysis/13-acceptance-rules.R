# Aggregate the replays of the instrumented zeroin (harness/replay-rules.R):
# what the two rules of the acceptance test decide in the searches gsDesign
# makes, and whether |prev_step| <= |c - b| holds at every iteration.
#
#   Rscript 13-acceptance-rules.R <trace-dir> <out.rds>

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
out <- args[[2L]]

files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE)
rows <- list()
skipped <- 0L
for (file in files) {
  item <- readRDS(file)
  for (rec in item$records) {
    rp <- rec$replay
    if (!is.list(rp) || is.null(rp$count)) {
      skipped <- skipped + 1L
      next
    }
    rows[[length(rows) + 1L]] <- data.frame(
      kind = item$kind, item = item$item, id = rec$id, site = rec$site,
      tol = rec$tol, same_root = unname(rp$root) == rec$result$root,
      root_diff = abs(unname(rp$root) - rec$result$root),
      as.list(rp$count), row.names = NULL
    )
  }
}
rows <- do.call(rbind, rows)
saveRDS(rows, out)

counts <- colSums(rows[, setdiff(names(rows), c(
  "kind", "item", "id", "site", "tol", "same_root", "root_diff", "invariant_excess",
  "largest_fraction"
))])
# The compiled zeroin of R uses fused multiply-add where the processor has it,
# which R code does not, so a few roots differ in the last bits
cat("searches:", nrow(rows), " skipped:", skipped,
  " same root as the traced uniroot():", sum(rows$same_root), "\n")
print(counts)
cat("largest difference of a root:", max(rows$root_diff), "\n")
cat("largest excess of |prev_step| / |c - b| over 1:", max(rows$invariant_excess), "\n")
cat("largest accepted step as a fraction of the bracket:", max(rows$largest_fraction), "\n")
