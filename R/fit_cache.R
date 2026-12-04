#' Cache a fitted model on disk
#'
#' Evaluates `expr` once and stores its value as an `.rds` file named after
#' `key`; later calls with the same key read the stored value instead of
#' refitting. Full WAEMU MPLPMS fits take about 20 minutes each, so the
#' cache saves the comparison grid and the regional extracts from
#' re-estimation.
#'
#' **Invalidation.** The key alone does not know what `expr` depends on: a
#' call with the same key and different data or settings would silently
#' return the old value. Give those inputs in `depends` (any R object, e.g.
#' `list(profile, formula, weights)`): a fingerprint of them (MD5 of their
#' serialisation) is appended to the file name, so a change in any of them
#' leads to a new computation and a new file, while identical inputs reuse
#' the stored value. Values cached under other fingerprints are kept; delete
#' them (see `fit_cache_path()`) when no longer needed. The value is written
#' to a temporary file first and then renamed, so an interrupted run never
#' leaves a truncated cache file.
#'
#' @param key Cache key (letters, digits, `.`, `_` and `-`; other
#'   characters are replaced by `_`).
#' @param expr Expression computing the value; evaluated lazily, only when
#'   the key is not cached (or `refresh = TRUE`).
#' @param dir Cache directory; default the per-user cache directory
#'   `tools::R_user_dir("RegionSPC", "cache")`. It is created if needed.
#' @param refresh Recompute and overwrite.
#' @param compress Compression for [saveRDS()] (`FALSE` is fastest for
#'   multi-gigabyte fits).
#' @param depends Optional object holding everything `expr` depends on; its
#'   fingerprint becomes part of the file name (see Details). `NULL` (the
#'   default) caches by `key` only.
#' @return `fit_cache()`: the value of `expr` (or the cached value).
#'   `fit_cache_path()`: the path of the cache file.
#' @export
#' @examples
#' d <- file.path(tempdir(), "regionspc-cache")
#' fit_cache("demo", {message("computing"); 42}, dir = d)
#' fit_cache("demo", {message("computing"); 42}, dir = d)  # read from disk
#' # inputs in 'depends': a change of input is a new computation
#' x <- 1:10
#' fit_cache("mean", {message("computing"); mean(x)}, dir = d, depends = x)
#' x <- 1:20
#' fit_cache("mean", {message("computing"); mean(x)}, dir = d, depends = x)
#' basename(fit_cache_path("mean", d, depends = x))
#' unlink(d, recursive = TRUE)
fit_cache <- function(key, expr, dir = tools::R_user_dir("RegionSPC", "cache"),
                      refresh = FALSE, compress = TRUE, depends = NULL) {
  path <- fit_cache_path(key, dir, depends = depends)
  if (!refresh && file.exists(path)) return(readRDS(path))
  value <- expr
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(paste0(basename(path), "_"), tmpdir = dirname(path),
                  fileext = ".tmp")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(value, tmp, compress = compress)
  if (!file.rename(tmp, path)) {
    if (!file.copy(tmp, path, overwrite = TRUE))
      stop("Could not write the cache file ", path, call. = FALSE)
  }
  value
}

#' @rdname fit_cache
#' @export
fit_cache_path <- function(key, dir = tools::R_user_dir("RegionSPC", "cache"),
                           depends = NULL) {
  stopifnot(is.character(key), length(key) == 1, nzchar(key))
  stem <- gsub("[^A-Za-z0-9._-]", "_", key)
  if (!is.null(depends)) stem <- paste0(stem, "_", .hash_object(depends, 12))
  file.path(dir, paste0(stem, ".rds"))
}

# MD5 fingerprint of an R object: its version-2 XDR serialisation without
# the header (which records the R version), so equal objects give equal
# fingerprints across sessions.
.hash_object <- function(x, n = 32L) {
  raw <- serialize(x, NULL, xdr = TRUE, version = 2L)
  raw <- raw[-seq_len(min(14L, length(raw)))]
  f <- tempfile(fileext = ".bin")
  on.exit(unlink(f), add = TRUE)
  writeBin(raw, f)
  substr(unname(tools::md5sum(f)), 1L, n)
}
