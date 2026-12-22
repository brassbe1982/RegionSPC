# Map monitoring signals to policy instruments (Table 10)

Turns the regions flagged by the monitoring scheme into a table of
policy instruments, lead actors and monitoring indicators, tagged with
the UN Sustainable Development Goals, following the signal -\>
instrument -\> indicator logic of Table 10 of the companion article. The
rules live in an editable YAML file (the WAEMU map is shipped in
`inst/policy/waemu_policy.yaml`; see
[`read_policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/read_policy_map.md));
each rule has a trigger evaluated on the columns of an
[`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
table:

- `bloc`: a bloc-level finding (e.g. the education premia), listed once
  for the bloc;

- `flagged`: every flagged region;

- `priority3`, `persistent_poverty`, `rising_poverty`: Phase I signals
  (priority 3; S2 on a poverty index in both profiles; S3 on a poverty
  index);

- `top_growth`: the growth of one of the rule's `indices` ranks among
  the `top` largest of all regions (`growth_rank_<index>` of
  [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md):
  the growth rate by default);

- `structural`: an adverse regional effect that persists after
  conditioning in Phase II, a significantly lower mean or higher
  dispersion (`reading == "structural"`; see
  [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md));

- `high_dispersion`: the regional scale effect is in the top quartile;

- `high_dependence`, `low_dependence`: the regional tau is in the top or
  bottom quartile. Row 7 of the published Table 10 (dependence) is split
  into the two dependence rules, one instrument for each end of the
  range.

## Usage

``` r
policy_map(
  x = NULL,
  policy = system.file("policy", "waemu_policy.yaml", package = "RegionSPC")
)
```

## Arguments

- x:

  Optional
  [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
  table (or a data frame with its columns, e.g. an
  [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
  for `priority3` and `flagged`). `NULL` returns the policy table
  itself.

- policy:

  Path of the YAML policy map.

## Value

An object of class `spc_policy_map`: a data frame with one row per
region and matching rule (`unit` is `"<bloc> (bloc)"` for bloc rules),
with `country`, `region`, `rule`, `finding`, `instrument`, `lead_actor`,
`indicator`, `sdg`, `target`. With `x = NULL`, the rules (Table 10).

## Details

Triggers are matched against this fixed list, never evaluated as code,
and the YAML file is read with `eval.expr = FALSE`, so an `!expr` tag in
an edited or shared policy file cannot run R code.

## See also

[`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md),
[`read_policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/read_policy_map.md)

## Examples

``` r
if (requireNamespace("yaml", quietly = TRUE)) {
  policy_map()[, c("id", "trigger", "sdg")]       # Table 10
  lk <- data.frame(country = c("MLI", "TGO"), region = c("Kidal", "Savanes"),
                   priority = c(3, 3), growth_rank_watts = c(1, 9),
                   persistent_poverty = c(FALSE, TRUE),
                   reading = c("structural", "compositional"),
                   tau_quartile = c(1, 4), sigma_quartile = c(2, 4))
  pm <- policy_map(lk)
  pm[, c("unit", "rule", "sdg")]
}
#> <spc_policy_map> 10 unit-instrument pairs for 3 units
#>           unit                           rule      sdg
#>    Kidal (MLI)          poverty_growth_remote     1, 2
#>  Savanes (TGO) persistent_poverty_lean_season     1, 2
#>    Kidal (MLI)          calendar_disbursement     1, 2
#>  Savanes (TGO)          calendar_disbursement     1, 2
#>   WAEMU (bloc)               education_margin     4, 8
#>   WAEMU (bloc)                  gender_credit 1, 5, 10
#>  Savanes (TGO)            urban_rural_markets    8, 10
#>  Savanes (TGO)              dependence_strong 1, 2, 12
#>    Kidal (MLI)                dependence_weak 1, 2, 12
#>    Kidal (MLI)          structural_investment       10
```
