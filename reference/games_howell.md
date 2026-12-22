# Games-Howell pairwise comparisons

Pairwise mean comparisons for unequal variances and unequal group sizes
(Games and Howell, 1976). Used by
[`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md).

## Usage

``` r
games_howell(y, g, conf.level = 0.95)
```

## Arguments

- y:

  Numeric response.

- g:

  Grouping factor.

- conf.level:

  Confidence level of the intervals.

## Value

A data frame with one row per pair `"j-i"`: `pair`, `diff` (\\\bar y_j -
\bar y_i\\), `se`, `t`, `df` (Welch-Satterthwaite), `lwr`, `upr`,
`p_adj`. Groups with fewer than two observations give `NA`.

## Examples

``` r
games_howell(warpbreaks$breaks, warpbreaks$tension)
#>   pair       diff       se         t       df       lwr       upr       p_adj
#> 1  M-L -10.000000 4.432705 -2.255959 26.55353 -21.00113  1.001128 0.080082272
#> 2  H-L -14.722222 4.347743 -3.386176 25.22238 -25.54579 -3.898659 0.006355163
#> 3  H-M  -4.722222 2.915071 -1.619934 33.73996 -11.86790  2.423460 0.251298244
```
