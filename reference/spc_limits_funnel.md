# Funnel limits for regional indices

Funnel-plot control limits (Spiegelhalter, 2005) for the regional values
of an index in one profile: centre line \\\pm z \cdot SE(n)\\, where the
standard error shrinks with the effective sample size \\n\\.

## Usage

``` r
spc_limits_funnel(
  x,
  index,
  profile = NULL,
  centre = c("mean", "weighted", "median"),
  z = c(1.96, 3.09),
  n_grid = 200
)
```

## Arguments

- x:

  An `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  or an
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object.

- index:

  Index name.

- profile:

  Year of the profile; default the latest year.

- centre:

  `"mean"`, `"weighted"` or `"median"` centre line (as in
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)).

- z:

  Multipliers of the limits; default 1.96 and 3.09 (95% and 99.8%).

- n_grid:

  Number of points of the funnel curves.

## Value

An object of class `spc_funnel`: a data frame with the units, `value`,
`se`, `n`, `n_eff`, `centre`, `lower_<z>`, `upper_<z>` for each
multiplier and `outside` (above the upper limit of the widest funnel:
`"high"`, below the lower: `"low"`, else `"within"`). Attributes:
`curve` (data frame `n_eff`, `z`, `lower`, `upper`), `centre`, `s`,
`index`, `profile`, `z`.

## Details

With design-based standard errors, a pooled per-household dispersion
\\s^2 = \mathrm{median}\_r(n_r\\ SE_r^2)\\ (which carries the typical
design effect) is computed, and each unit is placed at its effective
sample size \\n^{eff}\_r = s^2 / SE_r^2\\; a unit lies outside the \\z\\
funnel exactly when \\\|I_r - CL\| \> z\\SE_r\\. Without standard errors
(legacy tables) the dispersion is estimated from the spread of the
units, \\s^2 = \mathrm{mean}\_r(n_r (I_r - CL)^2)\\, and \\n^{eff}\_r =
n_r\\ (households).

## See also

[`plot_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/plot_funnel.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
tab <- spc_indices(p, indices = "fgt0")
f <- spc_limits_funnel(tab, "fgt0")
head(f)
#>   country            region     value         se  n      pop     n_eff
#> 1     BFA Boucle du Mouhoun 0.3078960 0.17930325 24 31940.47  3.978945
#> 2     BFA          Cascades 0.0763649 0.03888249 24 95703.75 84.612820
#> 3     BFA            Centre 0.4083521 0.12699702 24 35356.94  7.931534
#> 4     BFA        Centre-Est 0.1992826 0.15853903 24 40383.07  5.089461
#> 5     BFA       Centre-Nord 0.1807155 0.07330598 24 43053.36 23.804850
#> 6     BFA      Centre-Ouest 0.2527049 0.12614957 24 23465.78  8.038456
#>      centre  lower_1.96 upper_1.96  lower_3.09 upper_3.09 outside
#> 1 0.2030066 -0.14842776  0.5544410 -0.35104043  0.7570536  within
#> 2 0.2030066  0.12679693  0.2792163  0.08285972  0.3231535     low
#> 3 0.2030066 -0.04590755  0.4519208 -0.18941418  0.5954274  within
#> 4 0.2030066 -0.10772990  0.5137431 -0.28687900  0.6928922  within
#> 5 0.2030066  0.05932689  0.3466863 -0.02350887  0.4295221  within
#> 6 0.2030066 -0.04424655  0.4502598 -0.18679557  0.5928088  within
table(f$outside)
#> 
#>   high    low within 
#>      2      9     40 
```
