# Dot and limit control chart of regional indices

Draws the units of an
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
object as a dot chart, sorted by value within country: the centre line,
95% confidence bars from the design-based standard errors (t quantile on
the design degrees of freedom of each unit, as
[`confint.spc_index_table()`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md)),
the probabilistic upper limit of each unit (centre line plus the
one-sided margin of the S2\* rule, before the Benjamini-Hochberg
adjustment) and colours for the flags. With `profile = "change"` the
growth rates are drawn against 0, with delta-method confidence bars,
S3/S3\* flags and, as the probabilistic limit, the one-sided margin of
the S3\* rule (on the change) expressed on the growth scale of each
unit.

## Usage

``` r
plot_control_chart(signals, index, profile = NULL)
```

## Arguments

- signals:

  An
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object.

- index:

  Index name.

- profile:

  A year of `signals`, or `"change"`.

## Value

A `ggplot` object.

## See also

[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md),
[`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
sig <- spc_signals(spc_indices(p, indices = c("gini", "fgt0")))
plot_control_chart(sig, "fgt0", 2021)

plot_control_chart(sig, "gini", "change")
```
