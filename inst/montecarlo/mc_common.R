# Shared helpers of the RegionSPC Monte Carlo scripts (sourced by
# mc_indices.R, mc_signals.R and mc_mplpms.R).
#
# Arguments are given as key=value pairs after the script name, e.g.
#   Rscript mc_signals.R reps=500 cores=2 out=results
# The package is loaded with library(RegionSPC), or, when the environment
# variable REGIONSPC_SRC points to a source tree, with devtools::load_all()
# (in the main process and in every worker).

mc_args <- function(defaults) {
  a <- commandArgs(trailingOnly = TRUE)
  for (x in a) {
    kv <- strsplit(sub("^--", "", x), "=", fixed = TRUE)[[1]]
    k <- kv[1]
    if (!k %in% names(defaults))
      stop("Unknown argument '", k, "'; known: ",
           paste(names(defaults), collapse = ", "), call. = FALSE)
    v <- paste(kv[-1], collapse = "=")
    defaults[[k]] <- if (is.numeric(defaults[[k]])) as.numeric(v) else v
  }
  defaults$cores <- max(1L, as.integer(defaults$cores))
  defaults$reps <- max(1L, as.integer(defaults$reps))
  defaults
}

mc_script_dir <- function() {
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else
    getwd()
}

mc_load <- function() {
  src <- Sys.getenv("REGIONSPC_SRC")
  if (nzchar(src)) {
    suppressMessages(devtools::load_all(src, quiet = TRUE,
                                        export_all = FALSE,
                                        helpers = FALSE))
  } else {
    suppressPackageStartupMessages(library(RegionSPC))
  }
  invisible(TRUE)
}

# lapply over replicates, on a PSOCK cluster when cores > 1; each worker
# loads the package once. Replicates carry their own seeds, so results do
# not depend on the number of cores.
mc_run <- function(reps, fun, cores = 2L, ...) {
  cores <- max(1L, min(as.integer(cores), length(reps)))
  if (cores == 1L) return(lapply(reps, fun, ...))
  cl <- parallel::makePSOCKcluster(cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterCall(cl, mc_load)
  # the replicate function and its settings live in the global environment
  # of the script; copy them to the workers
  parallel::clusterExport(cl, setdiff(ls(globalenv()), "cl"),
                          envir = globalenv())
  parallel::parLapplyLB(cl, reps, fun, ...)
}

mc_out_dirs <- function(out) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  raw <- file.path(out, "raw")
  dir.create(raw, recursive = TRUE, showWarnings = FALSE)
  list(out = out, raw = raw)
}

mc_write <- function(x, file) {
  num <- vapply(x, is.numeric, logical(1))
  x[num] <- lapply(x[num], function(v)
    if (all(!is.finite(v) | v == round(v))) v else signif(v, 6))
  utils::write.csv(x, file, row.names = FALSE, fileEncoding = "UTF-8")
  message("wrote ", file)
  invisible(file)
}

# Monte Carlo standard error of a proportion
mc_se_prop <- function(p, n) sqrt(pmax(p * (1 - p), 0) / pmax(n, 1))
