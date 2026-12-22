# Read a policy map

Reads and checks an editable YAML policy map (see
[`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)).

## Usage

``` r
read_policy_map(
  policy = system.file("policy", "waemu_policy.yaml", package = "RegionSPC")
)
```

## Arguments

- policy:

  Path of a YAML file; default the WAEMU map shipped in
  `inst/policy/waemu_policy.yaml` (Table 10 of the companion article).

## Value

A data frame with one row per rule: `id`, `finding`, `trigger`,
`target`, `instrument`, `lead_actor`, `indicator`, `sdg` (comma-
separated goals), `indices`, `top`; attributes `bloc` and `source`.

## Examples

``` r
if (requireNamespace("yaml", quietly = TRUE)) {
  pm <- read_policy_map()
  pm[, c("id", "trigger", "sdg")]
}
#>                               id            trigger      sdg
#> 1          poverty_growth_remote         top_growth     1, 2
#> 2 persistent_poverty_lean_season persistent_poverty     1, 2
#> 3          calendar_disbursement            flagged     1, 2
#> 4               education_margin               bloc     4, 8
#> 5                  gender_credit               bloc 1, 5, 10
#> 6            urban_rural_markets    high_dispersion    8, 10
#> 7              dependence_strong    high_dependence 1, 2, 12
#> 8                dependence_weak     low_dependence 1, 2, 12
#> 9          structural_investment         structural       10
```
