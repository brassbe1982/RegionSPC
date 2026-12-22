# Register of flagged regions (Table 9)

Builds the monitoring register of Phase I: for each chart (an index and
an S2 profile, or an index and its S3 growth), the units with the most
extreme flagged values, aggregated into one row per unit with the
signals triggered, a rule text and a priority. This is the register of
Table 9 of the companion article, generated from the rules instead of by
judgement.

## Usage

``` r
spc_register(
  signals,
  top_n = 5,
  rules = c("S2", "S3"),
  profiles = NULL,
  indices = NULL,
  calibrated = FALSE
)
```

## Arguments

- signals:

  An
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object.

- top_n:

  Number of units kept per chart; `NULL` keeps every flagged unit.

- rules:

  Rules generating entries: any of `"S2"` and `"S3"`.

- profiles:

  Profiles (years) whose S2 flags generate entries; default both
  profiles of `signals`.

- indices:

  Indices used; default all indices of `signals`.

- calibrated:

  Use the probabilistic flags (`S2cal`, `S3cal`) instead of the
  article's rules.

## Value

An object of class `spc_register`: a data frame with one row per flagged
unit and columns of the unit (e.g. `country`, `region`), `signals`
(compact list such as `"S2 2018: Watts, Sen; S3: Gini"`), `rule` (text
with the rule in brackets, as in Table 9), `priority`, `n_entries` and
`best_rank` (best rank of the unit within a chart). The attribute
`entries` holds the long table of chart entries.

## Details

Entries are ranked within each chart: S2 entries by the index value, S3
entries by the growth rate (a rise from a zero base, whose growth rate
is undefined, ranks first). The priority of a unit is the largest
priority of its indices (among `indices`) in `signals` (3: S2 in the
latest profile and S3 on the same poverty index; 2: the same on an
inequality index; 1: a single signal), computed from the calibrated
flags when `calibrated = TRUE`. It describes the unit, not only the
charts in which it ranks in the top `top_n`, so the `rule` text names
every index on which the unit records S2 (latest profile) and S3, the
basis of priorities 2 and 3, even when that index did not make the cut
of its charts; `signals` lists the chart entries only.

## See also

[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md),
[`plot_register()`](https://brassbe1982.github.io/RegionSPC/reference/plot_register.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
reg <- spc_register(sig, top_n = 3)
reg
#> <spc_register> 16 regions flagged (top 3 per chart)
#>  country region            priority
#>  CIV     Moronou           3
#>     signals: S2 2021: Watts, FGT(0) headcount
#>  BFA     Plateau-Central   3
#>     signals: S3: Watts, FGT(0) headcount
#>  BFA     Centre            3
#>     signals: S2 2021: Watts; S3: Watts
#>  CIV     Yamoussoukro      3
#>     signals: S2 2021: FGT(0) headcount
#>  CIV     San-Pédro         3
#>     signals: S2 2021: Watts
#>  CIV     N'zi              3
#>     signals: S2 2021: FGT(0) headcount
#>  BFA     Boucle du Mouhoun 3
#>     signals: S3: FGT(0) headcount
#>  CIV     Bafing            2
#>     signals: S2 2021: Gini; S2 2018: FGT(0) headcount
#>  BFA     Est               2
#>     signals: S2 2021: Gini; S3: Gini
#>  CIV     Iffou             2
#>     signals: S2 2021: Gini; S3: Gini
#>  BFA     Sahel             1
#>     signals: S2 2018: Gini, Watts, FGT(0) headcount
#>  BFA     Haut-Bassins      1
#>     signals: S2 2018: Gini, Watts
#>  CIV     Grands Ponts      1
#>     signals: S3: Watts, FGT(0) headcount
#>  CIV     Marahoué          1
#>     signals: S2 2018: Watts, FGT(0) headcount
#>  CIV     Worodougou        1
#>     signals: S3: Gini
#>  CIV     Agnéby-Tiassa     1
#>     signals: S2 2018: Gini
head(attr(reg, "entries"))
#>    country        region index       type rule profile     value rank
#> 9      BFA  Haut-Bassins  gini inequality   S2    2018 0.4443996    1
#> 12     BFA         Sahel  gini inequality   S2    2018 0.4382839    2
#> 15     CIV Agnéby-Tiassa  gini inequality   S2    2018 0.4214453    3
#> 16     CIV        Bafing  gini inequality   S2    2021 0.4396529    1
#> 31     CIV         Iffou  gini inequality   S2    2021 0.4136062    2
#> 8      BFA           Est  gini inequality   S2    2021 0.4086863    3
```
