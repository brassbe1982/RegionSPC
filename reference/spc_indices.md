# Phase I indices by region, country or bloc

Computes the Phase I inequality and poverty indices of every group and
survey year of a profile, their design-based standard errors and their
growth between two years.

## Usage

``` r
spc_indices(
  profile,
  by = "region",
  welfare = NULL,
  unit = c("person", "household"),
  indices = NULL,
  epsilon = 0.5,
  legacy = FALSE,
  se = c("linearization", "bootstrap", "none"),
  growth = c("simple", "midpoint"),
  years = NULL,
  line = NULL,
  weights = TRUE,
  B = 200,
  seed = NULL,
  legacy_lines = c(`2018` = 194628.8, `2021` = 247806),
  layout = c("wide", "long"),
  lonely_psu = "adjust"
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- by:

  `"region"` (country x region), `"country"`, `"bloc"`, or the name(s)
  of other profile column(s) defining groups.

- welfare:

  Name of the welfare column; `NULL` (default) uses nominal consumption
  per capita, `total / hhsize`, the measure of the companion article.
  For the official-measure robustness check, create the World Bank's
  real consumption per capita with
  `welfare_measure(profile, concept = "pcexp", name = "real_pc")` and
  pass `welfare = "real_pc"`; with the default person weights this
  reproduces the official national headcount rates of the EHCVM.

- unit:

  `"person"` (default) or `"household"`.

- indices:

  Indices to compute; default all of `"gini"`, `"atkinson"`, `"ge0"`,
  `"ge1"` (Theil), `"ge2"`, `"watts"`, `"sen"`, `"sst"`, `"fgt0"`,
  `"fgt1"`, `"fgt2"`.

- epsilon:

  Atkinson inequality aversion.

- legacy:

  Reproduce the published (legacy) computation.

- se:

  `"linearization"` (default), `"bootstrap"` or `"none"`.

- growth:

  `"simple"` (default) or `"midpoint"`; see
  [`growth_rate()`](https://brassbe1982.github.io/RegionSPC/reference/growth_rate.md).

- years:

  The two years to compare (base first); default the first and last
  years of the profile.

- line:

  Name of the poverty-line column (overrides the default).

- weights:

  Logical; `FALSE` gives unweighted indices.

- B:

  Number of bootstrap replicates.

- seed:

  Optional random seed for the bootstrap.

- legacy_lines:

  Named vector of the legacy poverty lines by year.

- layout:

  `"wide"` (default) or `"long"`; see
  [`spc_layout()`](https://brassbe1982.github.io/RegionSPC/reference/spc_layout.md).

- lonely_psu:

  Rule for strata with a single cluster, as the `survey.lonely.psu`
  option of `survey`: `"adjust"` (default; centre at the grand mean),
  `"certainty"`, `"remove"`, `"average"` or `"fail"`. Used by the
  linearisation; the bootstrap treats such strata as certainty units (no
  variance contribution).

## Value

An object of class `spc_index_table` (a data frame) with attributes
`long` (the long table: group columns, `year`, `index`, `value`, `se`,
`n`, `pop` and, in corrected mode, `df`: the design degrees of freedom
of the estimate, clusters minus strata of the group, used by
[`confint.spc_index_table()`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md)
and
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
for t-based intervals and p-values), `by`, `years`, `growth`, `legacy`,
`se`, `unit` and `layout`. In the wide layout a growth rate that is
undefined (zero base value, e.g. no poor household in the base year) is
`NA`, never `Inf` or `NaN`; see
[`spc_layout()`](https://brassbe1982.github.io/RegionSPC/reference/spc_layout.md).

## Details

**Corrected defaults** (`legacy = FALSE`):

- survey weights: `weight` (the household weight), multiplied by
  `hhsize` when `unit = "person"` so that the indices describe persons;

- each household is compared with its **own** country and year poverty
  line (`poverty_line`, or `<welfare>_line` when
  [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md)
  created one);

- FGT labels are standard: `fgt0` headcount ratio, `fgt1` poverty gap,
  `fgt2` severity;

- growth `"simple"`, \\100 (I_2 - I_1)/I_1\\, as stated in Table 4 of
  the companion article;

- the weighted Gini (also inside Sen and Sen-Shorrocks-Thon) is the
  scale-invariant Langel-Tillé estimator, not the
  [`convey::svygini()`](https://rdrr.io/pkg/convey/man/svygini.html)
  form; see
  [`gini_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md);

- zero or negative welfare is excluded only from the indices that need
  positive welfare (Atkinson, generalised entropy, Watts); the Gini,
  Sen, Sen-Shorrocks-Thon and FGT indices keep those households (a
  household with zero consumption is poor);

- standard errors by linearisation (influence functions of the
  estimators, variance by
  [`survey::svyrecvar()`](https://rdrr.io/pkg/survey/man/svyrecvar.html)
  with clusters nested in strata; the design is
  `svydesign(ids = ~cluster, strata = ~strata, weights = ~weight, nest = TRUE)`,
  strata being country x year x survey region x milieu by default, and a
  cluster being a (stratum, cluster) pair, so cluster codes may repeat
  across strata); each group is a domain of the whole design, as in
  [`convey::svyfgt()`](https://rdrr.io/pkg/convey/man/svyfgt.html) (with
  single-cluster strata and `lonely_psu = "adjust"`,
  [`convey::svygini()`](https://rdrr.io/pkg/convey/man/svygini.html) on
  a subset design centres lonely clusters on the subset only, which
  changes the SE slightly), or by a Rao-Wu rescaled cluster bootstrap
  within strata (`se = "bootstrap"`).

**Legacy mode** (`legacy = TRUE`) reproduces the published Phase I
tables exactly (audit findings A1 to A4): unweighted, per household,
welfare `total / hhsize` (`CapSpendg`), the Burkina Faso poverty lines
194,628.8 (2018) and 247,806 (2021) for every region and country,
`foster0` = `ineq::Foster(parameter = 0)` (the mean over all households
of the inverse poverty gap ratio of the poor: not a poverty measure),
`foster1` = `ineq::Foster(parameter = 1)` (the headcount ratio),
Atkinson with \\\epsilon = 0.5\\, `Gini(corr = FALSE)`, and midpoint
growth. Column names are those of the published tables (`Atkinson_2018`,
`Gini_2018`, ..., `foster1_change`).

## See also

[`growth_rate()`](https://brassbe1982.github.io/RegionSPC/reference/growth_rate.md),
[`gini_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md),
[`spc_layout()`](https://brassbe1982.github.io/RegionSPC/reference/spc_layout.md)

## Examples

``` r
p <- as_profile(waemu_synthetic)
tab <- spc_indices(p, by = "country", indices = c("gini", "fgt0", "watts"))
tab
#> <spc_index_table> 3 indices x 3 groups x 2 years
#>   by: country; unit: person; welfare: total/hhsize
#>   growth: simple (2018 -> 2021); se: linearization
#>  country gini_2018 gini_2021 gini_change gini_se_2018 gini_se_2021 fgt0_2018
#>      BFA    0.3454    0.3460      0.1913      0.02074      0.01635    0.1750
#>      CIV    0.3707    0.3396     -8.4030      0.01175      0.01237    0.2414
#>      TGO    0.3241    0.3237     -0.1190      0.01779      0.02001    0.1635
#>  fgt0_2021 fgt0_change fgt0_se_2018 fgt0_se_2021 watts_2018 watts_2021
#>     0.1499     -14.320      0.04571      0.02946    0.07622    0.06557
#>     0.2189      -9.343      0.02405      0.02283    0.09248    0.07002
#>     0.2000      22.350      0.03531      0.06240    0.06759    0.05975
#>  watts_change watts_se_2018 watts_se_2021 n_2018 n_2021
#>        -13.96       0.03061       0.01765    312    312
#>        -24.28       0.01226       0.01173    792    792
#>        -11.59       0.01742       0.02055    120    120
summary(tab)
#> Summary of index values across groups
#>  index year groups    mean      sd     min  median     max mean_se
#>   gini 2018      3 0.34670 0.02336 0.32410 0.34540 0.37070 0.01676
#>   gini 2021      3 0.33640 0.01150 0.32370 0.33960 0.34600 0.01625
#>   fgt0 2018      3 0.19330 0.04209 0.16350 0.17500 0.24140 0.03502
#>   fgt0 2021      3 0.18960 0.03563 0.14990 0.20000 0.21890 0.03823
#>  watts 2018      3 0.07876 0.01264 0.06759 0.07622 0.09248 0.02010
#>  watts 2021      3 0.06512 0.00515 0.05975 0.06557 0.07002 0.01665
spc_layout(tab, "long")[1:6, ]
#> <spc_index_table> 3 indices x 3 groups x 2 years
#>   by: country; unit: person; welfare: total/hhsize
#>   growth: simple (2018 -> 2021); se: linearization
#>  country year index  value      se   n     pop df
#>      BFA 2018  gini 0.3454 0.02074 312  637500 18
#>      BFA 2021  gini 0.3460 0.01635 312  636000 16
#>      CIV 2018  gini 0.3707 0.01175 792 1844000 41
#>      CIV 2021  gini 0.3396 0.01237 792 1753000 45
#>      TGO 2018  gini 0.3241 0.01779 120  242600  8
#>      TGO 2021  gini 0.3237 0.02001 120  254400  5
# legacy (published) computation
spc_indices(p, by = "country", legacy = TRUE)
#> <spc_index_table> LEGACY (published) 6 indices x 3 groups x 2 years
#>   by: country; unit: household; welfare: CapSpendg
#>   growth: midpoint (2018 -> 2021); se: none
#>  country Atkinson_2018 Gini_2018 Atkinson_2021 Gini_2021 Atkinson_change
#>      BFA       0.10030    0.3527       0.10560    0.3604           5.143
#>      CIV       0.11450    0.3777       0.09230    0.3401         -21.490
#>      TGO       0.09217    0.3381       0.08108    0.3216         -12.800
#>  Gini_change watts_2018 sen_2018 foster0_2018 foster1_2018 watts_2021 sen_2021
#>        2.145    0.06943  0.06991       1.3960      0.16670    0.08618  0.08117
#>      -10.460    0.01148  0.01401       0.9583      0.06187    0.02111  0.02405
#>       -5.018    0.03325  0.03523       0.6075      0.10000    0.02208  0.02554
#>  foster0_2021 foster1_2021 watts_change sen_change foster0_change
#>         1.075      0.17310        21.53      14.91         -26.02
#>         2.893      0.07576        59.09      52.78         100.50
#>         1.022      0.09167       -40.38     -31.90          50.84
#>  foster1_change n_2018 n_2021
#>           3.774    312    312
#>          20.180    792    792
#>          -8.696    120    120
```
