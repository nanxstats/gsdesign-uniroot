# Compare gsDesign:::gsUniroot() replays with the stats::uniroot() calls they
# replay: evaluation points, root, f.root, iter and estim.prec, bit for bit.
#
# Usage: Rscript 03-port-equivalence.R <trace-dir> <out.rds>

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
out <- args[[2L]]

files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE)
rows <- list()
for (file in files) {
  item <- readRDS(file)
  for (rec in item$records) {
    rp <- rec$replay
    if (is.null(rp) || is.null(rec$result)) {
      rows[[length(rows) + 1L]] <- data.frame(
        kind = item$kind, item = item$item, site = rec$site,
        replayed = FALSE, errored = !is.null(rec$error),
        same_x = NA, same_root = NA, same_froot = NA, same_iter = NA,
        same_prec = NA, n_old = length(rec$x), n_new = NA_integer_,
        replay_error = if (inherits(rp, "error")) conditionMessage(rp) else NA_character_
      )
      next
    }
    if (inherits(rp, "error") || is.character(rp)) {
      rows[[length(rows) + 1L]] <- data.frame(
        kind = item$kind, item = item$item, site = rec$site,
        replayed = FALSE, errored = FALSE,
        same_x = NA, same_root = NA, same_froot = NA, same_iter = NA,
        same_prec = NA, n_old = length(rec$x), n_new = NA_integer_,
        replay_error = paste(as.character(rp), collapse = " ")
      )
      next
    }
    res <- rec$result
    # Points visited by the original after its end point evaluations. R <= 4.6
    # evaluates once more at the root at the end.
    x_old <- rec$x
    if (rp$n_end > 0L) x_old <- x_old[-seq_len(rp$n_end)]
    x_iter <- x_old[seq_len(min(length(x_old), length(rp$x)))]
    rows[[length(rows) + 1L]] <- data.frame(
      kind = item$kind, item = item$item, site = rec$site,
      replayed = TRUE, errored = FALSE,
      same_x = identical(x_iter, rp$x),
      same_root = identical(res$root, rp$root),
      same_froot = identical(as.numeric(res$f.root), as.numeric(rp$f.root)),
      same_iter = identical(as.integer(res$iter), as.integer(rp$iter)),
      same_prec = identical(res$estim.prec, rp$estim.prec),
      n_old = length(rec$x), n_new = length(rp$x),
      replay_error = NA_character_
    )
  }
}
rows <- do.call(rbind, rows)
saveRDS(rows, out)

cat("calls:", nrow(rows), " replayed:", sum(rows$replayed), "\n")
rp <- rows[rows$replayed, ]
cat("identical evaluation points:", sum(rp$same_x), "\n")
cat("identical root:", sum(rp$same_root), "\n")
cat("identical f.root:", sum(rp$same_froot), "\n")
cat("identical iter:", sum(rp$same_iter), "\n")
cat("identical estim.prec:", sum(rp$same_prec), "\n")
cat("evaluations, original:", sum(rp$n_old), " owned (end points given):", sum(rp$n_new), "\n")
cat("not replayed by site:\n")
print(table(rows$site[!rows$replayed], rows$errored[!rows$replayed], dnn = c("site", "original errored")))
if (any(!is.na(rows$replay_error))) print(table(rows$replay_error))
