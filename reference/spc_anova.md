# Cross-national tests of regional index values

Tests whether the regional values of an index (in one profile) or their
growth rates differ between countries: the national confirmation step of
Table 4 of the companion article, where a national S2 or S3 difference
is kept only if significant at 5%.

## Usage

``` r
spc_anova(
  x,
  index,
  by = "country",
  profile = "change",
  methods = c("anova", "tukey", "welch", "games_howell"),
  conf.level = 0.95,
  alpha = 0.05
)
```

## Arguments

- x:

  An `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  grouped by country and region, an
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object, or a data frame with columns `by` and `index` (a column of
  values).

- index:

  Index name(s), e.g. `"gini"` (legacy: `"Gini"`).

- by:

  Grouping column; default `"country"`.

- profile:

  A year (e.g. `2021`) or `"change"` for the growth rates. Default
  `"change"`. Ignored when `x` is a plain data frame.

- methods:

  Any of `"anova"`, `"tukey"`, `"welch"`, `"games_howell"`.

- conf.level:

  Confidence level of the pairwise intervals.

- alpha:

  Significance level of the `significant` columns.

## Value

An object of class `spc_anova`: a list with data frames `anova`
(`index`, `profile`, `df1`, `df2`, `F`, `p`), `welch` (the same),
`tukey` and `games_howell` (`index`, `profile`, `pair`, `diff`, `lwr`,
`upr`, `p_adj`; Games-Howell also `se`, `t`, `df`), each with a
`significant` column; and `fits`, the `aov` fits by index.

## Details

- `"anova"`: one-way classical ANOVA, `stats::aov(value ~ country)`, as
  in the legacy script;

- `"tukey"`: Tukey honest significant differences,
  [`stats::TukeyHSD()`](https://rdrr.io/r/stats/TukeyHSD.html);

- `"welch"`: Welch's heteroscedastic one-way test,
  `stats::oneway.test(var.equal = FALSE)`;

- `"games_howell"`: Games-Howell pairwise comparisons (native): for
  groups \\i, j\\, \\t = (\bar y_j - \bar y_i)/\sqrt{s_i^2/n_i +
  s_j^2/n_j}\\ with Welch-Satterthwaite degrees of freedom and p-values
  from the studentised range distribution, \\P(Q \> \sqrt 2 \|t\|)\\ for
  \\k\\ groups.

Pairs are labelled `"j-i"` with difference \\\bar y_j - \bar y_i\\, as
in [`TukeyHSD()`](https://rdrr.io/r/stats/TukeyHSD.html).

## See also

[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
tab <- spc_indices(p, by = "region", indices = c("gini", "watts"))
spc_anova(tab, c("gini", "watts"), profile = 2021)
#> <spc_anova> by country; alpha = 0.05
#> 
#> Classical ANOVA
#>  index profile df1 df2      F      p significant
#>   gini    2021   2  48 1.5560 0.2215       FALSE
#>  watts    2021   2  48 0.1575 0.8547       FALSE
#> 
#> Welch one-way test
#>  index profile df1   df2      F      p significant
#>   gini    2021   2 11.57 1.6770 0.2293       FALSE
#>  watts    2021   2 14.27 0.3878 0.6855       FALSE
#> 
#> Tukey HSD: 0 of 6 pairs significant
#> 
#> Games-Howell: 0 of 6 pairs significant
spc_anova(tab, "gini", profile = "change", methods = c("anova", "welch"))
#> <spc_anova> by country; alpha = 0.05
#> 
#> Classical ANOVA
#>  index profile df1 df2     F      p significant
#>   gini  change   2  48 1.271 0.2897       FALSE
#> 
#> Welch one-way test
#>  index profile df1   df2     F      p significant
#>   gini  change   2 10.44 1.175 0.3465       FALSE
```
