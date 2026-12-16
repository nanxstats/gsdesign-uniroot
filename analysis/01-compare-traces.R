# Compare two traces of uniroot() calls, call by call.
#
# Rscript 01-compare-traces.R <trace dir A> <trace dir B> <out.rds>
#
# Root-finding calls nest: the objective of one call can itself call
# uniroot(). The calls are therefore aligned as trees. Two calls match when
# they come in the same order, under matching parents and during the same
# evaluation of the parent's objective; whether they come from the same file
# and calling function (`same_site`) and the same line (`same_line`) is
# recorded.
#
# The two sides need not evaluate the objective equally often. uniroot()
# evaluated f(root) once more before R 4.7.0, and a caller that passes
# `f.lower` or `f.upper` saves the evaluation at that end point. Evaluations
# are therefore matched by role: lower end point, upper end point, then the
# points of the search in order. A value given for an end point is compared
# with the value the other side computed there (`same_ends`). Calls made
# during an evaluation that only one side performed are counted separately.

args <- commandArgs(TRUE)
dir_a <- args[1]
dir_b <- args[2]
out <- args[3]

read_trace <- function(dir) {
  files <- list.files(dir, "[.]rds$", recursive = TRUE, full.names = TRUE)
  x <- lapply(files, readRDS)
  names(x) <- vapply(x, function(z) paste0(z$kind, "/", z$item), "")
  x
}
a <- read_trace(dir_a)
b <- read_trace(dir_b)
stopifnot(setequal(names(a), names(b)))
b <- b[names(a)]

cat("A:", a[[1]]$r, "mode", a[[1]]$mode, "\n")
cat("B:", b[[1]]$r, "mode", b[[1]]$mode, "\n")

# One row per matched pair of calls, plus counts of unmatched calls
compare_item <- function(ra, rb) {
  kids <- function(r) {
    parent <- vapply(r, function(z) if (is.na(z$parent)) 0L else z$parent, 1L)
    split(seq_along(r), parent)
  }
  ka <- kids(ra)
  kb <- kids(rb)
  rows <- list()
  only_a <- 0L
  only_b <- 0L
  structural <- character(0)
  count_subtree <- function(r, k, ids) {
    n <- length(ids)
    for (i in ids) {
      sub <- k[[as.character(r[[i]]$id)]]
      if (length(sub)) n <- n + count_subtree(r, k, sub)
    }
    n
  }
  # Positions in r$x of the evaluations at the end points (NA if the value
  # was given by the caller or the call failed before) and of the search
  roles <- function(r) {
    n <- length(r$x)
    pos <- 0L
    lower <- upper <- NA_integer_
    if (isTRUE(r$missing_f_lower) && n > pos) {
      pos <- pos + 1L
      lower <- pos
    }
    if (isTRUE(r$missing_f_upper) && n > pos) {
      pos <- pos + 1L
      upper <- pos
    }
    list(lower = lower, upper = upper, search = seq_len(n - pos) + pos)
  }
  end_value <- function(r, pos, given) {
    if (!is.na(pos)) r$fx[pos] else if (is.null(given)) NA_real_ else as.numeric(given)[1L]
  }
  walk <- function(ia, ib) {
    if (length(ia) != length(ib)) {
      structural <<- c(structural, sprintf("%d vs %d calls under matched parents", length(ia), length(ib)))
    }
    for (j in seq_len(min(length(ia), length(ib)))) {
      p <- ra[[ia[j]]]
      q <- rb[[ib[j]]]
      rp <- roles(p)
      rq <- roles(q)
      n <- min(length(rp$search), length(rq$search))
      sp <- rp$search[seq_len(n)]
      sq <- rq$search[seq_len(n)]
      res_p <- p$result
      res_q <- q$result
      lower_p <- end_value(p, rp$lower, p$f_lower)
      lower_q <- end_value(q, rq$lower, q$f_lower)
      upper_p <- end_value(p, rp$upper, p$f_upper)
      upper_q <- end_value(q, rq$upper, q$f_upper)
      rows[[length(rows) + 1L]] <<- data.frame(
        site = p$site,
        fn_a = if (is.null(p$fn)) "uniroot" else p$fn,
        fn_b = if (is.null(q$fn)) "uniroot" else q$fn,
        same_site = identical(sub(":[0-9]+$", "", p$site), sub(":[0-9]+$", "", q$site)) &&
          identical(p$caller, q$caller),
        same_line = identical(p$site, q$site),
        depth = p$depth,
        same_bracket = identical(p$lower, q$lower) && identical(p$upper, q$upper) && identical(p$tol, q$tol),
        same_x = identical(p$x[sp], q$x[sq]),
        same_fx = identical(p$fx[sp], q$fx[sq]),
        # End point values, computed or given, where both sides have one
        same_ends = (is.na(lower_p) || is.na(lower_q) || identical(lower_p, lower_q)) &&
          (is.na(upper_p) || is.na(upper_q) || identical(upper_p, upper_q)),
        ends_a = sum(!is.na(c(rp$lower, rp$upper))), ends_b = sum(!is.na(c(rq$lower, rq$upper))),
        n_eval_a = length(p$x), n_eval_b = length(q$x),
        same_error = identical(p$error, q$error),
        error = if (is.null(p$error)) NA_character_ else p$error,
        ok = !is.null(res_p) && !is.null(res_q),
        same_root = identical(res_p$root, res_q$root),
        same_froot = isTRUE(all.equal(as.numeric(res_p$f.root), as.numeric(res_q$f.root), tolerance = 0)),
        same_iter = identical(res_p$iter, res_q$iter),
        same_prec = identical(res_p$estim.prec, res_q$estim.prec),
        same_warn = identical(p$warnings, q$warnings),
        root_is_last_a = if (is.null(res_p) || !length(p$x)) NA else identical(p$x[length(p$x)], res_p$root),
        root_is_last_b = if (is.null(res_q) || !length(q$x)) NA else identical(q$x[length(q$x)], res_q$root),
        time_a = p$time, time_b = q$time, time_f_a = p$time_f, time_f_b = q$time_f,
        stringsAsFactors = FALSE
      )
      ca <- ka[[as.character(p$id)]]
      cb <- kb[[as.character(q$id)]]
      ea <- vapply(ra[ca], function(z) z$parent_eval, 1L)
      eb <- vapply(rb[cb], function(z) z$parent_eval, 1L)
      done_a <- rep(FALSE, length(ca))
      done_b <- rep(FALSE, length(cb))
      match_eval <- function(e_a, e_b) {
        walk(ca[ea == e_a], cb[eb == e_b])
        done_a[ea == e_a] <<- TRUE
        done_b[eb == e_b] <<- TRUE
      }
      for (end in c("lower", "upper")) {
        if (!is.na(rp[[end]]) && !is.na(rq[[end]])) match_eval(rp[[end]], rq[[end]])
      }
      for (e in seq_len(n)) match_eval(sp[e], sq[e])
      only_a <<- only_a + count_subtree(ra, ka, ca[!done_a])
      only_b <<- only_b + count_subtree(rb, kb, cb[!done_b])
    }
  }
  walk(ka[["0"]], kb[["0"]])
  list(rows = do.call(rbind, rows), only_a = only_a, only_b = only_b, structural = structural)
}

res <- lapply(names(a), function(nm) compare_item(a[[nm]]$records, b[[nm]]$records))
names(res) <- names(a)
rows <- do.call(rbind, lapply(names(res), function(nm) {
  if (is.null(res[[nm]]$rows)) NULL else cbind(item = nm, res[[nm]]$rows)
}))

# xtable prints the time at which a table was made
mask <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  sub("^% [A-Z][a-z]{2} [A-Z][a-z]{2} +[0-9]+ [0-9:]{8} [0-9]{4}$", "% <time>", x)
}

item <- data.frame(
  item = names(a),
  kind = sub("/.*", "", names(a)),
  calls_a = vapply(a, function(z) length(z$records), 1L),
  calls_b = vapply(b, function(z) length(z$records), 1L),
  only_a = vapply(res, function(z) z$only_a, 1L),
  only_b = vapply(res, function(z) z$only_b, 1L),
  structural = vapply(res, function(z) paste(z$structural, collapse = "; "), ""),
  status_a = vapply(a, function(z) paste(z$status, collapse = " | "), ""),
  status_b = vapply(b, function(z) paste(z$status, collapse = " | "), ""),
  same_output = mapply(function(p, q) identical(mask(p$output), mask(q$output)), a, b),
  has_output = vapply(a, function(z) !is.null(z$output), NA),
  elapsed_a = vapply(a, function(z) z$elapsed, 1),
  elapsed_b = vapply(b, function(z) z$elapsed, 1),
  stringsAsFactors = FALSE
)

cat("items:", nrow(item), "\n")
cat("calls: A", sum(item$calls_a), " B", sum(item$calls_b), "\n")
cat("matched pairs:", nrow(rows), "\n")
cat("calls only in A (inside an evaluation B did not make):", sum(item$only_a), "\n")
cat("calls only in B:", sum(item$only_b), "\n")
cat("items with structural mismatches:", sum(nzchar(item$structural)), "\n")
if (any(nzchar(item$structural))) print(item[nzchar(item$structural), c("item", "structural")], row.names = FALSE)
cat("items with different status:", sum(item$status_a != item$status_b), "\n")
cat("items with captured output:", sum(item$has_output), " identical:", sum(item$same_output & item$has_output), "\n")
if (any(!item$same_output & item$has_output)) print(item$item[!item$same_output & item$has_output])
cat("root finder: A", paste(names(table(rows$fn_a)), table(rows$fn_a), collapse = ", "),
  " B", paste(names(table(rows$fn_b)), table(rows$fn_b), collapse = ", "), "\n")
for (v in c("same_site", "same_line", "same_bracket", "same_x", "same_fx", "same_ends", "same_error", "same_warn")) {
  cat(sprintf("%-14s %d of %d\n", v, sum(rows[[v]]), nrow(rows)))
}
ok <- rows$ok
for (v in c("same_root", "same_froot", "same_iter", "same_prec")) {
  cat(sprintf("%-14s %d of %d\n", v, sum(rows[[v]][ok]), sum(ok)))
}
cat("evaluations A minus B per matched call:\n")
print(table(rows$n_eval_a - rows$n_eval_b))
cat("evaluations at end points, A (rows) by B (columns):\n")
print(table(rows$ends_a, rows$ends_b))
evaluations <- function(trace) {
  sum(vapply(trace, function(z) sum(vapply(z$records, function(r) length(r$x), 1L)), 1L))
}
totals <- c(
  calls_a = sum(item$calls_a), calls_b = sum(item$calls_b),
  evaluations_a = evaluations(a), evaluations_b = evaluations(b)
)
cat("total evaluations (all calls): A", totals[["evaluations_a"]], " B", totals[["evaluations_b"]], "\n")
cat("returned root is the last point evaluated:\n")
print(rbind(
  A = table(factor(rows$root_is_last_a, c(FALSE, TRUE)), useNA = "ifany"),
  B = table(factor(rows$root_is_last_b, c(FALSE, TRUE)), useNA = "ifany")
))
cat("errors among matched calls:\n")
print(table(rows$error, useNA = "no"))

saveRDS(
  list(
    a = list(r = a[[1]]$r, mode = a[[1]]$mode), b = list(r = b[[1]]$r, mode = b[[1]]$mode),
    item = item, rows = rows, totals = totals
  ),
  out
)
