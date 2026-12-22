# Cache a fitted model on disk

Evaluates `expr` once and stores its value as an `.rds` file named after
`key`; later calls with the same key read the stored value instead of
refitting. Full WAEMU MPLPMS fits take about 20 minutes each, so the
cache saves the comparison grid and the regional extracts from
re-estimation.

## Usage

``` r
fit_cache(
  key,
  expr,
  dir = tools::R_user_dir("RegionSPC", "cache"),
  refresh = FALSE,
  compress = TRUE,
  depends = NULL
)

fit_cache_path(
  key,
  dir = tools::R_user_dir("RegionSPC", "cache"),
  depends = NULL
)
```

## Arguments

- key:

  Cache key (letters, digits, `.`, `_` and `-`; other characters are
  replaced by `_`).

- expr:

  Expression computing the value; evaluated lazily, only when the key is
  not cached (or `refresh = TRUE`).

- dir:

  Cache directory; default the per-user cache directory
  `tools::R_user_dir("RegionSPC", "cache")`. It is created if needed.

- refresh:

  Recompute and overwrite.

- compress:

  Compression for [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
  (`FALSE` is fastest for multi-gigabyte fits).

- depends:

  Optional object holding everything `expr` depends on; its fingerprint
  becomes part of the file name (see Details). `NULL` (the default)
  caches by `key` only.

## Value

`fit_cache()`: the value of `expr` (or the cached value).
`fit_cache_path()`: the path of the cache file.

## Details

**Invalidation.** The key alone does not know what `expr` depends on: a
call with the same key and different data or settings would silently
return the old value. Give those inputs in `depends` (any R object, e.g.
`list(profile, formula, weights)`): a fingerprint of them (MD5 of their
serialisation) is appended to the file name, so a change in any of them
leads to a new computation and a new file, while identical inputs reuse
the stored value. Values cached under other fingerprints are kept;
delete them (see `fit_cache_path()`) when no longer needed. The value is
written to a temporary file first and then renamed, so an interrupted
run never leaves a truncated cache file.

## Examples

``` r
d <- file.path(tempdir(), "regionspc-cache")
fit_cache("demo", {message("computing"); 42}, dir = d)
#> computing
#> [1] 42
fit_cache("demo", {message("computing"); 42}, dir = d)  # read from disk
#> [1] 42
# inputs in 'depends': a change of input is a new computation
x <- 1:10
fit_cache("mean", {message("computing"); mean(x)}, dir = d, depends = x)
#> computing
#> [1] 5.5
x <- 1:20
fit_cache("mean", {message("computing"); mean(x)}, dir = d, depends = x)
#> computing
#> [1] 10.5
basename(fit_cache_path("mean", d, depends = x))
#> [1] "mean_3f01133fb44e.rds"
unlink(d, recursive = TRUE)
```
