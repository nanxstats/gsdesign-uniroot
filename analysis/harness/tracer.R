# Record every call of a root finder made while gsDesign code runs.
#
# The tracer replaces the `uniroot` binding in the stats namespace (reached
# by `stats::uniroot()`), in the imports of gsDesign (reached by the bare
# `uniroot()` calls), and in the attached package:stats. It keeps the formals
# of the running R's uniroot(), so it works unchanged on R versions with and
# without the `eps` argument. If the installed gsDesign has its own root
# finder, gsUniroot(), that is traced in the same way.
#
# For each call it records where the call came from (source file and line,
# which needs gsDesign installed with --with-keep.source), the bracket and
# tolerances, every point at which the objective was evaluated together with
# the value and the time spent there, and the result or error.
#
# Optionally, `replay` is called after a successful solve with the objective
# and the bracket, so that other root finders can be run on the same problem
# in place. The objective must then be free of side effects: sites listed in
# `no_replay` are skipped.

uniroot_tracer <- local({
  st <- new.env(parent = emptyenv())
  st$records <- vector("list", 8192L)
  st$n <- 0L
  st$stack <- integer(0)
  st$recs <- list()
  st$context <- NA_character_
  st$replay <- NULL
  st$no_replay <- character(0)
  st$in_replay <- FALSE
  # "native", or "emulate_old" to evaluate f(root) once more after the solve as
  # uniroot() did before R 4.7.0
  st$mode <- "native"
  # Optional function applied to every value of the objective, to study how
  # sensitive results are to noise in the last bits
  st$perturb <- NULL
  st$orig <- NULL

  now <- function() as.numeric(Sys.time())

  site_of <- function(call) {
    sr <- attr(call, "srcref")
    if (is.null(sr)) {
      return(NA_character_)
    }
    file <- attr(sr, "srcfile")$filename
    paste0(basename(if (is.null(file)) "" else file), ":", sr[1L])
  }

  # Names of the functions on the call stack, innermost last
  stack_of <- function(calls) {
    nm <- vapply(calls, function(cl) {
      fn <- cl[[1L]]
      if (is.symbol(fn)) {
        as.character(fn)
      } else if (is.call(fn) && length(fn) == 3L && is.symbol(fn[[1L]]) &&
        as.character(fn[[1L]]) %in% c("::", ":::")) {
        as.character(fn[[3L]])
      } else {
        ""
      }
    }, "")
    nm[nzchar(nm)]
  }

  make <- function(orig, fn = "uniroot") {
    has_eps <- "eps" %in% names(formals(orig))
    # gsUniroot() has no `extendInt` and `trace`
    has_extend <- "extendInt" %in% names(formals(orig))
    tracer <- orig
    body(tracer) <- substitute({
      .st <- ST
      # Calls made by a replayed root finder are not traced
      if (.st$in_replay) {
        return(ORIG_CALL)
      }
      .call <- sys.call()
      .caller <- sys.call(-1L)
      .rec <- new.env(parent = emptyenv())
      .rec$x <- numeric(0)
      .rec$fx <- list()
      .rec$tf <- 0
      .f_orig <- f
      # The name of the first formal is unusual on purpose: call sites pass
      # arguments named `x` through `...`
      f <- function(.gs_trace_arg, ...) {
        .t0 <- NOW()
        .v <- .f_orig(.gs_trace_arg, ...)
        if (!is.null(.st$perturb)) .v <- .st$perturb(.v)
        .rec$tf <- .rec$tf + (NOW() - .t0)
        .n <- length(.rec$x) + 1L
        .rec$x[.n] <- .gs_trace_arg
        .rec$fx[[.n]] <- .v
        .v
      }
      .id <- .st$n + 1L
      .st$n <- .id
      .depth0 <- length(.st$stack)
      .parent <- if (.depth0) .st$stack[.depth0] else NA_integer_
      # The evaluation of the parent's objective during which this call is made
      .parent_eval <- if (.depth0) length(.st$recs[[.depth0]]$x) + 1L else NA_integer_
      .st$stack <- c(.st$stack, .id)
      .st$recs[[.depth0 + 1L]] <- .rec
      on.exit({
        .st$stack <- .st$stack[seq_len(.depth0)]
        .st$recs <- .st$recs[seq_len(.depth0)]
      }, add = TRUE)
      .info <- list(
        id = .id, parent = .parent, parent_eval = .parent_eval, depth = length(.st$stack),
        context = .st$context, fn = FN,
        site = SITE(.call),
        caller = if (is.null(.caller)) NA_character_ else deparse(.caller[[1L]])[1L],
        stack = STACK(sys.calls()),
        dots = ...names(),
        given = setdiff(names(.call)[-1L], ""),
        missing_f_lower = missing(f.lower), missing_f_upper = missing(f.upper),
        lower = lower, upper = upper, tol = tol, maxiter = maxiter,
        check.conv = check.conv, extendInt = EXTEND,
        eps = EPS
      )
      .warn <- character(0)
      .t0 <- NOW()
      .res <- withCallingHandlers(
        tryCatch(ORIG_CALL, error = function(e) e),
        warning = function(w) .warn <<- c(.warn, conditionMessage(w))
      )
      .t1 <- NOW()
      .info$time <- .t1 - .t0
      .info$time_f <- .rec$tf
      .info$x <- .rec$x
      .info$fx <- .rec$fx
      .info$warnings <- .warn
      if (inherits(.res, "error")) {
        .info$error <- conditionMessage(.res)
        .st$records[[.id]] <- .info
        stop(.res)
      }
      if (identical(.st$mode, "emulate_old")) {
        .res$f.root <- f(.res$root, ...)
        .info$time <- NOW() - .t0
        .info$time_f <- .rec$tf
        .info$x <- .rec$x
        .info$fx <- .rec$fx
      }
      .info$result <- .res
      # End point values given by the caller (not evaluated here)
      if (!missing(f.lower)) .info$f_lower <- f.lower
      if (!missing(f.upper)) .info$f_upper <- f.upper
      if (!is.null(.st$replay) && !(.info$site %in% .st$no_replay)) {
        .st$in_replay <- TRUE
        .info$replay <- tryCatch(
          .st$replay(function(.gs_trace_arg) .f_orig(.gs_trace_arg, ...), .info),
          error = function(e) list(error = conditionMessage(e)),
          finally = .st$in_replay <- FALSE
        )
      }
      .st$records[[.id]] <- .info
      .res
    }, list(
      ST = st, NOW = now, SITE = site_of, STACK = stack_of, FN = fn,
      EPS = if (has_eps) quote(eps) else NA_real_,
      EXTEND = if (has_extend) quote(extendInt[1L]) else NA_character_,
      ORIG_CALL = if (!has_extend) {
        quote(
          (ORIG)(f = f, interval = interval, ...,
            lower = lower, upper = upper, f.lower = f.lower, f.upper = f.upper,
            check.conv = check.conv, tol = tol, maxiter = maxiter
          )
        )
      } else if (has_eps) {
        quote(
          (ORIG)(f = f, interval = interval, ...,
            lower = lower, upper = upper, f.lower = f.lower, f.upper = f.upper,
            extendInt = extendInt, check.conv = check.conv, eps = eps, tol = tol,
            maxiter = maxiter, trace = trace
          )
        )
      } else {
        quote(
          (ORIG)(f = f, interval = interval, ...,
            lower = lower, upper = upper, f.lower = f.lower, f.upper = f.upper,
            extendInt = extendInt, check.conv = check.conv, tol = tol,
            maxiter = maxiter, trace = trace
          )
        )
      }
    ))
    body(tracer) <- do.call("substitute", list(body(tracer), list(ORIG = orig)))
    environment(tracer) <- environment(orig)
    tracer
  }

  set_binding <- function(name, value, env) {
    locked <- bindingIsLocked(name, env)
    if (locked) unlockBinding(name, env)
    assign(name, value, envir = env)
    if (locked) lockBinding(name, env)
  }

  install <- function(replay = NULL, no_replay = character(0), mode = "native",
                      perturb = NULL) {
    st$mode <- mode
    st$perturb <- perturb
    if (!is.null(st$orig)) stop("tracer already installed")
    orig <- get("uniroot", envir = asNamespace("stats"))
    st$orig <- orig
    st$replay <- replay
    st$no_replay <- no_replay
    tracer <- make(orig)
    set_binding("uniroot", tracer, asNamespace("stats"))
    imports <- parent.env(asNamespace("gsDesign"))
    if (exists("uniroot", envir = imports, inherits = FALSE)) {
      set_binding("uniroot", tracer, imports)
    }
    if ("package:stats" %in% search()) {
      set_binding("uniroot", tracer, as.environment("package:stats"))
    }
    ns <- asNamespace("gsDesign")
    if (exists("gsUniroot", envir = ns, inherits = FALSE)) {
      own <- get("gsUniroot", envir = ns)
      st$orig_own <- own
      set_binding("gsUniroot", make(own, "gsUniroot"), ns)
    }
    invisible(tracer)
  }

  records <- function() st$records[seq_len(st$n)]
  set_context <- function(x) st$context <- x

  list(
    install = install, records = records, set_context = set_context,
    original = function() st$orig, state = st
  )
})
