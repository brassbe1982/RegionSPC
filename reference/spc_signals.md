# Phase I signals S1, S2 and S3

Applies the signalling rules of the Phase I (unconditional) control
charts to an index table from
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md):
Table 4 of the companion article.

## Usage

``` r
spc_signals(
  x,
  indices = NULL,
  centre = c("mean", "weighted", "median", "baseline"),
  level = c("region", "country"),
  growth = c("simple", "midpoint"),
  calibrated = TRUE,
  alpha = 0.05,
  fdr = TRUE,
  quantile = c("t", "normal")
)
```

## Arguments

- x:

  An `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  (wide or long layout).

- indices:

  Indices to use; default all indices of `x`.

- centre:

  Centre line: `"mean"` (unweighted mean of the units, as in the
  article), `"weighted"` (mean weighted by the estimated population of
  each unit, column `pop` of the long table), `"median"`, or
  `"baseline"` (the unweighted mean of the base profile, used as centre
  line for every profile).

- level:

  `"region"` or `"country"`: the unit of the table. By default taken
  from the grouping of `x`; an error is raised when they disagree.

- growth:

  `"simple"` or `"midpoint"`; by default the growth type stored in `x`
  (`"midpoint"` for a legacy table).

- calibrated:

  Add the probabilistic flags (needs standard errors).

- alpha:

  Significance level of the probabilistic flags.

- fdr:

  Adjust the p-values by Benjamini-Hochberg across units.

- quantile:

  Reference distribution of the calibrated flags: `"t"` (default; t on
  the design degrees of freedom) or `"normal"`.

## Value

An object of class `spc_signals`: a data frame with one row per unit and
index and columns `index`, `type` (`"inequality"` or `"poverty"`),
`value_<year>`, `se_<year>`, `centre_<year>`, `S2_<year>`, `change`,
`change_se`, `growth`, `growth_se`, `growth_flag`, `S3`, the calibrated
columns `df_<year>` (design degrees of freedom of the unit),
`df_S2_<year>`, `p_S2_<year>`, `q_S2_<year>`, `ucl_<year>` (centre line
plus the unadjusted one-sided margin), `S2cal_<year>`, `change_df`,
`p_S3`, `q_S3`, `S3cal`, then `priority`, `priority_cal` and
`headcount_<year>` (S1). Attributes: `years`, `group_cols`, `level`,
`centre`, `centre_table` (centre line and its standard error by index
and profile), `growth`, `alpha`, `fdr`, `quantile`, `calibrated`,
`legacy`.

## Details

- **S1** (household level): a household is below the poverty line of its
  country and survey year. It is summarised regionally by the headcount
  ratio (`fgt0`; `foster1` in legacy tables), reported in the columns
  `headcount_<year>`; it is not a regional flag by itself.

- **S2**: the index of a unit exceeds the centre line of its profile.
  The centre line is, by default, the unweighted average of the index
  across all units of the table in the same profile (the 103 regions or
  the 8 countries).

- **S3**: the index rises between the two profiles. For a positive base
  value this is the rule "growth \> 0" of the article; it is evaluated
  on the change \\I_2 - I_1\\, so it stays defined when the base value
  is zero.

- A unit with S2 (in the latest profile) and S3 on the same **poverty**
  index has the highest priority (3); S2 and S3 on the same inequality
  index gives priority 2; any single signal gives priority 1.

**Probabilistic (calibrated) flags** (`calibrated = TRUE`) use the
design-based standard errors of the table:

- `S2cal_<year>`: the one-sided lower confidence bound of \\I_r - CL\\
  exceeds 0, i.e. the index is significantly above the centre line. The
  variance of the difference accounts for the estimated centre line,
  \\V(I_r - CL) = s_r^2 + \sum_j a_j^2 s_j^2 - 2 a_r s_r^2\\, where
  \\a_j\\ are the centre-line weights and units are independent (strata
  nested in regions). The median centre line is treated as fixed. Units
  with a missing value do not enter the centre line; when a unit that
  enters it has no standard error, the variance of the centre line is
  unknown and the calibrated S2 flags of that index and profile are
  `NA`. A difference with a zero standard deviation is significant
  exactly when it is positive.

- `S3cal`: the one-sided lower confidence bound of the change exceeds 0,
  with \\SE(I_2 - I_1) = \sqrt{s_1^2 + s_2^2}\\ (independent profiles).

- With `fdr = TRUE` the one-sided p-values are adjusted by
  Benjamini-Hochberg across units, separately for each index and
  profile, and a flag is raised when the adjusted value (`q_`) is below
  `alpha`. `priority_cal` is the priority computed from the calibrated
  flags.

- **Reference distribution** (`quantile = "t"`, the default): the
  p-values and margins use a t distribution on the design degrees of
  freedom of the difference, from the `df` column of
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  (clusters minus strata of each unit; see
  [`confint.spc_index_table()`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md)):
  Welch-Satterthwaite degrees of freedom for \\I_2 - I_1\\ (columns
  `change_df`) and for \\I_r - CL\\ (columns `df_S2_<year>`). With few
  clusters per unit the normal reference (`quantile = "normal"`) gives
  too many calibrated flags; a table without a `df` column (e.g. built
  before this option existed) falls back to the normal reference.

**Growth.** `growth` is \\100 (I_2 - I_1)/I_1\\ (`"simple"`) or the
midpoint rate \\100 (I_2 - I_1)/((I_1 + I_2)/2)\\; `growth_se` is its
delta-method standard error. A zero base value makes the simple rate
undefined: `growth` is then `NA` (never `Inf`) and `growth_flag` is
`"zero_baseline"` (`"zero_both"` when the midpoint rate has two zero
values; `"missing"` when a value is missing; `"ok"` otherwise).

## See also

[`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md),
[`plot_control_chart()`](https://brassbe1982.github.io/RegionSPC/reference/plot_control_chart.md),
[`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0", "watts"))
sig <- spc_signals(tab)
sig
#> <spc_signals> 153 rows: 51 regions x 3 indices
#>   centre: mean; growth: simple
#>   calibrated flags: alpha = 0.05, BH, t on design df
#>  index       type centre_2018 S2_2018 S2cal_2018 centre_2021 S2_2021 S2cal_2021
#>   gini inequality     0.31320      26          0      0.3052      26          0
#>   fgt0    poverty     0.21950      21          0      0.2030      20          0
#>  watts    poverty     0.08898      23          0      0.0711      18          0
#>  S3 S3cal zero_base S2_and_S3
#>  21     0         0        15
#>  23     0         2        16
#>  21     0         2        13
head(as.data.frame(sig)[, c("region", "index", "S2_2021", "S3",
                            "S2cal_2021", "S3cal", "priority")])
#>              region index S2_2021    S3 S2cal_2021 S3cal priority
#> 1 Boucle du Mouhoun  gini    TRUE  TRUE      FALSE FALSE        2
#> 2          Cascades  gini    TRUE  TRUE      FALSE FALSE        2
#> 3            Centre  gini    TRUE  TRUE      FALSE FALSE        2
#> 4        Centre-Est  gini    TRUE FALSE      FALSE FALSE        1
#> 5       Centre-Nord  gini    TRUE  TRUE      FALSE FALSE        2
#> 6      Centre-Ouest  gini    TRUE FALSE      FALSE FALSE        1
# legacy (published) table: no standard errors, midpoint growth
spc_signals(spc_indices(p, by = "country", legacy = TRUE))
#> No standard errors in 'x' (legacy table or se = "none"): calibrated flags are not computed.
#> <spc_signals> LEGACY 18 rows: 3 countries x 6 indices
#>   centre: mean; growth: midpoint
#>     index       type centre_2018 S2_2018 centre_2021 S2_2021 S3 zero_base
#>  Atkinson inequality     0.10230       1     0.09301       1  1         0
#>      Gini inequality     0.35620       1     0.34070       1  1         0
#>     watts    poverty     0.03805       1     0.04313       1  2         0
#>       sen    poverty     0.03972       1     0.04359       1  2         0
#>   foster0    poverty     0.98740       1     1.66300       1  2         0
#>   foster1    poverty     0.10950       1     0.11350       1  2         0
#>  S2_and_S3
#>          1
#>          1
#>          1
#>          1
#>          1
#>          1
```
