# Save and read a results bundle

`save_bundle()` writes an
[`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)
to an rds file (xz-compressed by default); `read_bundle()` reads it back
and checks its class.

## Usage

``` r
save_bundle(bundle, file, compress = "xz")

read_bundle(file)
```

## Arguments

- bundle:

  An `spc_bundle`.

- file:

  Path of the rds file.

- compress:

  Compression passed to
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html).

## Value

`save_bundle()`: the path, invisibly. `read_bundle()`: the `spc_bundle`.

## See also

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md),
[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                     ea_per_region = 6, hh_per_ea = 8,
                     population_seed = 1, seed = 2, truth = FALSE)
p <- as_profile(sim, region_id = "region_id", strata = "strata")
b <- run_monitoring(NULL, p, steps = "signals")
f <- save_bundle(b, tempfile(fileext = ".rds"))
identical(read_bundle(f)$meta$mode, "corrected")
#> [1] TRUE
```
