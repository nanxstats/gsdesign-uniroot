# Run one test file, snapshot file, help page or vignette of gsDesign with the
# uniroot() tracer installed, and save what was recorded.
#
# Rscript run-traced.R --lib=<library with gsDesign> --src=<gsDesign source>
#   --kind=<tests|snapshot|examples|vignettes> --item=<file or Rd name>
#   --out=<file.rds> [--replay=<script defining replay()>]
#
# Tests run as testit::test_pkg() runs them: helpers are sourced into an
# environment whose parent is the gsDesign namespace, and each test file into
# a child of it.

args <- commandArgs(TRUE)
arg <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1L]) else default
}
lib <- arg("lib")
src <- normalizePath(arg("src"))
kind <- arg("kind")
item <- arg("item")
out <- arg("out")
replay_script <- arg("replay")
mode <- arg("mode", "native")
harness <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])))

.libPaths(c(lib, .libPaths()))
Sys.setenv(NOT_CRAN = "true")
suppressPackageStartupMessages(loadNamespace("gsDesign"))
stopifnot(startsWith(
  normalizePath(getNamespaceInfo("gsDesign", "path")), normalizePath(lib)
))

source(file.path(harness, "tracer.R"))
replay <- NULL
no_replay <- character(0)
if (!is.null(replay_script)) {
  renv <- new.env()
  sys.source(replay_script, envir = renv)
  replay <- renv$replay
  if (!is.null(renv$no_replay)) no_replay <- renv$no_replay
}
uniroot_tracer$install(replay = replay, no_replay = no_replay, mode = mode)
uniroot_tracer$set_context(paste0(kind, "/", item))

grDevices::pdf(NULL)
# Examples and vignettes that simulate without a seed print the same numbers
# in every run
set.seed(20261215)
status <- character(0)
output <- NULL
t0 <- proc.time()[["elapsed"]]

run_tests <- function(dir) {
  suppressPackageStartupMessages(library(testit))
  ns <- asNamespace("gsDesign")
  path <- file.path(src, "tests", dir)
  henv <- new.env(parent = ns)
  env <- new.env(parent = henv)
  helpers <- list.files(path, "^helper.*[.][rR]$", full.names = TRUE)
  errs <- NULL
  for (h in helpers) {
    errs <- c(errs, testit:::sys.source2(h, envir = henv, top.env = ns))
  }
  f <- file.path(path, item)
  owd <- setwd(path)
  on.exit(setwd(owd))
  errs <- c(errs, if (grepl("[.]md$", item)) {
    testit:::test_snap(f, env, update = FALSE)
  } else {
    testit:::quietly(testit:::sys.source2(f, envir = env, top.env = ns))
  })
  errs
}

run_examples <- function() {
  suppressPackageStartupMessages(library(gsDesign))
  rd <- tools::Rd_db("gsDesign", lib.loc = lib)[[item]]
  tmp <- tempfile(fileext = ".R")
  tools::Rd2ex(rd, tmp, commentDontrun = TRUE, commentDonttest = FALSE)
  if (!file.exists(tmp)) {
    return("no examples")
  }
  res <- tryCatch(
    {
      output <<- suppressWarnings(suppressMessages(utils::capture.output(
        source(tmp,
          local = new.env(parent = globalenv()), echo = TRUE,
          max.deparse.length = Inf, width.cutoff = 500L
        )
      )))
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  res
}

run_vignette <- function() {
  wd <- tempfile("vig")
  dir.create(wd)
  file.copy(list.files(file.path(src, "vignettes"), full.names = TRUE), wd, recursive = TRUE)
  owd <- setwd(wd)
  on.exit(setwd(owd))
  md <- tempfile(fileext = ".md")
  res <- tryCatch(
    {
      suppressWarnings(suppressMessages(utils::capture.output(
        knitr::knit(item, output = md, quiet = TRUE, envir = new.env(parent = globalenv()))
      )))
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  if (file.exists(md)) output <<- readLines(md, warn = FALSE)
  res
}

status <- switch(kind,
  tests = run_tests("testit"),
  snapshot = run_tests("snapshot"),
  examples = run_examples(),
  vignettes = run_vignette(),
  stop("unknown kind")
)
elapsed <- proc.time()[["elapsed"]] - t0

records <- uniroot_tracer$records()
# Keep objective values compact: a numeric vector plus a flag for values that
# were not plain double scalars
records <- lapply(records, function(r) {
  if (is.null(r)) {
    return(NULL)
  }
  fx <- r$fx
  r$fx_plain <- all(vapply(fx, function(v) {
    is.double(v) && length(v) == 1L && is.null(attributes(v))
  }, logical(1)))
  r$fx_class <- unique(unlist(lapply(fx, function(v) {
    paste(c(typeof(v), length(v), names(attributes(v))), collapse = "/")
  })))
  r$fx <- vapply(fx, function(v) as.numeric(v)[1L], numeric(1))
  r
})

saveRDS(
  list(
    kind = kind, item = item, r = R.version.string, svn = R.version$`svn rev`,
    mode = mode, status = status, elapsed = elapsed, output = output, records = records
  ),
  out
)
cat(sprintf(
  "%s/%s: %d uniroot calls, %.1fs%s\n", kind, item, length(records), elapsed,
  if (length(status)) paste0(" [", length(status), " message(s)]") else ""
))
