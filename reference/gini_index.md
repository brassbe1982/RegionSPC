# Native weighted inequality and poverty indices

Weighted, vectorised implementations of the Phase I indices for one
distribution. With `w = NULL` (unit weights) they reproduce the formulas
of the `ineq` package used by the legacy analysis (`Gini(corr = FALSE)`,
`Atkinson()`, `Watts()`, `Sen()`); with weights they follow `convey`,
except for the Gini (see below).

## Usage

``` r
gini_index(x, w = NULL)

atkinson_index(x, w = NULL, epsilon = 0.5)

ge_index(x, w = NULL, alpha = 1)

fgt_index(x, z, w = NULL, alpha = 0)

watts_index(x, z, w = NULL)

sen_index(x, z, w = NULL)

sst_index(x, z, w = NULL)
```

## Arguments

- x:

  Welfare vector.

- w:

  Weights (`NULL` for unit weights).

- epsilon:

  Atkinson inequality aversion (default 0.5, as in the companion
  article).

- alpha:

  Generalised entropy or FGT parameter.

- z:

  Poverty line(s), recycled to the length of `x`.

## Value

A number.

## Details

- `gini_index()`: Gini, \\\sum_i (2R_i - w_i) w_i x_i / (N T) - 1\\ with
  \\R_i\\ the cumulated weight up to \\i\\ in ascending order, \\N\\ the
  total weight and \\T\\ the weighted total (Langel and Tillé 2013). It
  equals the mean-difference Gini of the weighted distribution, is 0
  when all incomes are equal and does not depend on the scale of the
  weights.
  [`convey::svygini()`](https://rdrr.io/pkg/convey/man/svygini.html)
  uses \\2R_i - 1\\ instead of \\2R_i - w_i\\; with large weights (e.g.
  household weight times household size) that adds about \\1/n\\ to the
  index, so the two differ by \\\sum_i w_i (w_i - 1) x_i / (N T)\\. With
  unit weights they coincide. The Gini among the poor (Sen) and of the
  poverty gaps (Sen-Shorrocks-Thon) use the same estimator.

- `atkinson_index()`: Atkinson with inequality aversion `epsilon`.

- `ge_index()`: generalised entropy GE(`alpha`); `alpha = 1` is the
  Theil index and `alpha = 0` the mean log deviation.

- `fgt_index()`: Foster-Greer-Thorbecke, standard labels: `alpha = 0`
  headcount ratio, `alpha = 1` poverty gap index, `alpha = 2` severity
  (squared gap).

- `watts_index()`: Watts, mean of \\\log(z/x)\\ over the poor.

- `sen_index()`: Sen, \\H (I + (1 - I) G_p)\\, with \\G_p\\ the Gini
  among the poor.

- `sst_index()`: Sen-Shorrocks-Thon, \\FGT_1 (1 + G_g)\\, with \\G_g\\
  the Gini of the poverty gap ratios over the whole population.

A household is poor when \\x \< z\\ (strictly). `z` may be a vector (one
line per household, e.g. each country's own line); poverty measures are
then computed on \\x/z\\.

## Examples

``` r
x <- c(50, 120, 180, 260, 400, 900)
w <- c(2, 1, 3, 1, 1, 2)
gini_index(x)
#> [1] 0.4511344
gini_index(x, w)
#> [1] 0.4732919
atkinson_index(x, w, epsilon = 0.5)
#> [1] 0.1902899
ge_index(x, w, alpha = 1)       # Theil
#> [1] 0.3920856
fgt_index(x, z = 200, w = w, alpha = 0)  # headcount ratio
#> [1] 0.6
fgt_index(x, z = 200, w = w, alpha = 1)  # poverty gap
#> [1] 0.22
fgt_index(x, z = 200, w = w, alpha = 2)  # severity
#> [1] 0.1315
watts_index(x, z = 200, w = w)
#> [1] 0.3599496
sen_index(x, z = 200, w = w)
#> [1] 0.3116667
sst_index(x, z = 200, w = w)
#> [1] 0.363
```
