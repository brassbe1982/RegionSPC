# Run the monitoring pipeline into a results bundle

Chains the layers of the package for one bloc and two profiles: Phase I
indices by region and by country
([`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)),
signals S1/S2/S3 and their calibrated versions
([`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)),
the register of flagged regions
([`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md),
Table 9), the cross-national tests
([`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md)),
an optional Phase II (MPLPMS) extract, the region-by- region link of the
two phases
([`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md),
Table 8) and the policy map
([`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md),
Table 10). The result is an `spc_bundle`: aggregates only (no household
record), small enough to be saved with
[`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md)
and passed to
[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md).

## Usage

``` r
run_monitoring(
  spec = bloc_waemu(),
  profiles,
  steps = c("indices", "signals", "register", "anova", "mplpms", "link", "policy"),
  legacy = FALSE,
  mplpms_fit = NULL,
  indices = NULL,
  register_indices = NULL,
  top_n = 5,
  geometry = NULL,
  policy = NULL,
  centre = "mean",
  alpha = 0.05,
  verbose = FALSE,
  ...
)
```

## Arguments

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
  (default
  [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md));
  its name, country names, currency and poverty lines are stored in the
  bundle, and its geometry is used for the maps. `NULL` describes the
  bloc from the profile only.

- profiles:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object holding the two profiles (survey years) to compare, e.g. from
  [`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
  or
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md);
  a data frame is passed to
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md).

- steps:

  Steps to run, any of `"indices"`, `"signals"`, `"register"`,
  `"anova"`, `"mplpms"`, `"link"`, `"policy"`.

- legacy:

  Reproduce the published computation.

- mplpms_fit:

  Optional stored Phase II result (see Details).

- indices:

  Phase I indices; default `atkinson`, `gini`, `watts`, `sen`, `fgt0`,
  `fgt1`, `fgt2` (corrected) or the six published columns (legacy).

- register_indices:

  Indices of the register and of the tests; default `indices` without
  `fgt2` (corrected) or all legacy indices.

- top_n:

  Units kept per chart in the register (Table 9 keeps 5).

- geometry:

  Optional `sf` region layer (`country`, `region`, `region_id`); default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  of `spec` when available.

- policy:

  Path of the YAML policy map; default the WAEMU map shipped with the
  package (see
  [`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)).

- centre, alpha:

  Centre line and significance level of
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md).

- verbose:

  Print progress messages.

- ...:

  Further arguments to
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  (e.g. `welfare`, `unit`, `se`); ignored in legacy mode.

## Value

An object of class `spc_bundle` (see
[`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)).

## Details

**Phase II.** A full MPLPMS fit of a bloc can take hours, so
`run_monitoring()` never fits one: pass a stored result in `mplpms_fit`,
either an
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
fit (its regional effects, dependence and table row are extracted with
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md),
[`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)
and
[`mplpms_table()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_table.md)),
an
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)
object, a list with an element `regional` (the extract written by the
WAEMU scripts, with optional `table`, `probs_mean`, `probs_pl`,
`smooths`, ...), or the path of an rds file holding one of these.
Without it, the steps `"mplpms"` and `"link"` are skipped (recorded in
`meta$skipped`) and the policy map holds the bloc-level rules only.

**Modes.** `legacy = FALSE` (default) uses the corrected computation:
survey weights, persons, the poverty line of each country and year,
design-based standard errors, simple growth rates and the calibrated
flags. `legacy = TRUE` reproduces the published Phase I tables (audit
findings A1 to A4; see
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md));
its register uses every legacy index, as Table 9 does.
[`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
diffs two bundles.

Steps depend on each other (`signals` needs `indices`, `register` needs
`signals`, `link` needs `register` and `mplpms`); the missing
prerequisites of a requested step are added.

## See also

[`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md),
[`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md),
[`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md),
[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 4,
                     ea_per_region = 6, hh_per_ea = 8,
                     population_seed = 1, seed = 2, truth = FALSE)
p <- as_profile(sim, region_id = "region_id", strata = "strata")
b <- run_monitoring(NULL, p, geometry = attr(sim, "truth")$geometry,
                    steps = c("indices", "signals", "register", "anova"))
b
#> <spc_bundle> bloc, corrected mode, profiles 2018 and 2021
#>   units: 8 regions in 2 countries
#>   households: 768
#>   steps: indices, signals, register, anova
#>   indices: atkinson, gini, watts, sen, fgt0, fgt1, fgt2
#>   register: 8 regions (top 5 per chart), 3 with priority 3
#>   calibrated register: 1 region
#>   created 2026-12-22 05:15:10 UTC (RegionSPC 0.1.0)
summary(b)
#> Monitoring bundle: bloc, corrected mode, 2018 vs 2021
#> 
#> Households by country and year:
#>        year
#> country 2018 2021
#>     C01  192  192
#>     C02  192  192
#> 
#> Regional signals:
#>     index       type centre_2018 S2_2018 S2cal_2018 centre_2021 S2_2021
#>  atkinson inequality     0.06451       4          0     0.06321       4
#>      gini inequality     0.28130       5          1     0.27490       4
#>     watts    poverty     0.04340       3          0     0.07034       3
#>       sen    poverty     0.04784       3          0     0.07079       3
#>      fgt0    poverty     0.17450       3          0     0.19260       4
#>      fgt1    poverty     0.03563       3          0     0.05506       3
#>      fgt2    poverty     0.01106       4          0     0.02081       3
#>  S2cal_2021 S3 S3cal zero_base S2_and_S3
#>           0  3     0         0         1
#>           0  3     0         0         1
#>           0  5     0         0         3
#>           0  5     0         0         3
#>           0  4     0         0         3
#>           0  5     0         0         3
#>           0  5     0         0         3
#> 
#> Register (first 10 regions):
#>  country   region priority
#>      C02 Region 8        3
#>      C02 Region 6        3
#>      C01 Region 4        3
#>      C02 Region 7        2
#>      C01 Region 3        1
#>      C01 Region 2        1
#>      C01 Region 1        1
#>      C02 Region 5        1
#> 
#> Cross-national ANOVA:
#>     index profile df1 df2      F      p significant
#>  atkinson    2021   1   6 3.2127 0.1232       FALSE
#>      gini    2021   1   6 2.7836 0.1463       FALSE
#>     watts    2021   1   6 0.2706 0.6216       FALSE
#>       sen    2021   1   6 0.2726 0.6203       FALSE
#>      fgt0    2021   1   6 0.3132 0.5960       FALSE
#>      fgt1    2021   1   6 0.2773 0.6174       FALSE
#>  atkinson  change   1   6 0.8402 0.3947       FALSE
#>      gini  change   1   6 0.6925 0.4372       FALSE
#>     watts  change   1   6 1.2360 0.3088       FALSE
#>       sen  change   1   6 1.2528 0.3058       FALSE
#>      fgt0  change   1   6 1.8394 0.2238       FALSE
#>      fgt1  change   1   6 1.3194 0.2944       FALSE
plot(b, "map", index = "fgt0")
```
