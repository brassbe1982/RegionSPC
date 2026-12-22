# Funnel plot

Draws the units of a
[`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md)
result against their effective sample size, with the funnel limits of
each multiplier and the centre line.

## Usage

``` r
plot_funnel(x, index = NULL, profile = NULL, labels = TRUE, ...)
```

## Arguments

- x:

  An `spc_funnel` from
  [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md),
  or an `spc_index_table` /
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object (then `index` and `profile` are passed to
  [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md)).

- index, profile:

  Index and profile when `x` is not an `spc_funnel`.

- labels:

  Label the units outside the widest funnel.

- ...:

  Further arguments to
  [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md).

## Value

A `ggplot` object.

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
tab <- spc_indices(p, indices = "fgt0")
plot_funnel(tab, "fgt0", 2021)
```
