# Compare a legacy and a corrected bundle (errata)

Diffs every Phase I index value and growth rate, every signal, every
register entry and every cross-national test of two
[`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)s,
one computed with `legacy = TRUE` (the published computation) and one
with the corrected defaults, plus the Phase II summary when both carry
an extract. This is the data of the errata report
(`render_report(type = "errata")`).

## Usage

``` r
compare_legacy(bundle_legacy, bundle_corrected)
```

## Arguments

- bundle_legacy:

  An `spc_bundle` from `run_monitoring(legacy = TRUE)`.

- bundle_corrected:

  An `spc_bundle` from
  [`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md).

## Value

An object of class `spc_errata`: a list of data frames

- `indices`: one row per level (region, country), unit, index and
  quantity (`year` is a profile year or `"growth"`), with `legacy`,
  `corrected`, `diff` (corrected minus legacy), `rel_diff_pct` and, for
  growth rates, `sign_change` (the direction of change reverses);

- `signals`: one row per level, unit and index, with the S2 flags of
  each profile, S3 and the priority in each mode and `changed`;

- `register`: one row per region in either register, with the priority
  in each mode and `status` (`"kept"`, `"dropped"`, `"added"`);

- `anova`: one row per index and profile, with F and p in each mode and
  `changed` (the 5% conclusion differs);

- `mplpms`: the Phase II table rows of the two extracts (or `NULL`);

- `link`: the reading of each region in the two link tables (or `NULL`);

- `summary`: counts of compared and changed items by component;

- `dropped`: legacy indices without a counterpart.

## Details

Legacy indices are matched to their corrected counterparts by name:
`Atkinson` -\> `atkinson`, `Gini` -\> `gini`, `watts`, `sen`, and
`foster1` (the headcount ratio) -\> `fgt0`. The legacy `foster0` column
is not a poverty measure (audit finding A2) and has no counterpart; it
is listed in `dropped`.

## See also

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md),
[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 4,
                     ea_per_region = 6, hh_per_ea = 8,
                     population_seed = 1, seed = 2, truth = FALSE)
p <- as_profile(sim, region_id = "region_id", strata = "strata")
st <- c("indices", "signals", "register", "anova")
bl <- run_monitoring(NULL, p, steps = st, legacy = TRUE)
bc <- run_monitoring(NULL, p, steps = st)
er <- compare_legacy(bl, bc)
er
#> <spc_errata> legacy vs corrected, bloc
#>     component compared changed                              criterion
#>       indices      100      94        relative difference above 0.01%
#>  growth_rates       50      10           direction of change reversed
#>       signals       50      25 any S2/S3 flag or the priority differs
#>      register        8       0           entered or left the register
#>         anova       10       0                  5% conclusion differs
#> Register: kept 8, dropped 0, added 0
#> Legacy indices without a counterpart: foster0
head(er$indices)
#>     level country   region    index legacy_index year     legacy  corrected
#> 1  region     C01 Region 1 atkinson     Atkinson 2018 0.05730491 0.06257234
#> 16 region     C01 Region 2 atkinson     Atkinson 2018 0.06039585 0.07114908
#> 31 region     C01 Region 3 atkinson     Atkinson 2018 0.06852873 0.06900524
#> 46 region     C01 Region 4 atkinson     Atkinson 2018 0.05067409 0.04160623
#> 61 region     C02 Region 5 atkinson     Atkinson 2018 0.04870938 0.04391995
#> 76 region     C02 Region 6 atkinson     Atkinson 2018 0.07206720 0.07154106
#>             diff rel_diff_pct sign_change
#> 1   0.0052674325    9.1919400          NA
#> 16  0.0107532253   17.8045760          NA
#> 31  0.0004765079    0.6953403          NA
#> 46 -0.0090678563  -17.8944646          NA
#> 61 -0.0047894305   -9.8326653          NA
#> 76 -0.0005261454   -0.7300761          NA
```
