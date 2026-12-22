# Build a results bundle from its parts

Assembles an `spc_bundle`, the results object of
[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)
read by
[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md),
from parts computed separately. Every part is optional; aggregates only
should be passed (the bundle is meant to be shared and holds no
household record).

## Usage

``` r
spc_bundle(
  spec = NULL,
  indices = NULL,
  signals = NULL,
  register = NULL,
  tests = NULL,
  mplpms = NULL,
  link = NULL,
  policy = NULL,
  geometry = NULL,
  units = NULL,
  meta = list()
)
```

## Arguments

- spec:

  Optional
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md);
  only its name, countries, poverty lines, currency and notes are kept.

- indices:

  List with `region` and `country`
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  tables.

- signals:

  List with `region` and `country`
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  objects.

- register:

  List with `rule` (and optionally `calibrated`)
  [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
  objects.

- tests:

  List with `level` and `change`
  [`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md)
  results.

- mplpms:

  Optional Phase II extract (see
  [`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)).

- link:

  Optional
  [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
  table.

- policy:

  Optional list with `rules`
  ([`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)
  with no argument) and `units`
  ([`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)
  of the link table).

- geometry:

  Optional `sf` region layer.

- units:

  Optional data frame of regions (`region_id`, `country`, `region`,
  households by year).

- meta:

  List of metadata (`mode`, `steps`, `settings`, ...); versions and the
  creation date are added.

## Value

An object of class `spc_bundle`: a list with the elements above and
`meta`, which holds `mode` (`"corrected"` or `"legacy"`), the steps run
and skipped, the settings, a summary of the profiles (households by
country and year), the package and R versions and the creation date.
Methods: [`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).

## See also

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md),
[`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md)

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                     ea_per_region = 6, hh_per_ea = 8,
                     population_seed = 1, seed = 2, truth = FALSE)
p <- as_profile(sim, region_id = "region_id", strata = "strata")
tab <- spc_indices(p, indices = c("gini", "fgt0"))
b <- spc_bundle(indices = list(region = tab),
                signals = list(region = spc_signals(tab)))
b
#> <spc_bundle> bloc, corrected mode, profiles 2018 and 2021
#>   units: 6 regions in 2 countries
#>   steps: indices, signals
#>   indices: gini, fgt0
#>   created 2026-12-22 05:15:12 UTC (RegionSPC 0.1.0)
```
