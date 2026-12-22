# Plot a register of flagged regions

Tile chart of an
[`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md):
one row per flagged unit (ordered by priority), one column per chart
(index and rule), coloured by rule, with the within-chart rank printed
in each tile.

## Usage

``` r
plot_register(register)
```

## Arguments

- register:

  An
  [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
  object.

## Value

A `ggplot` object.

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
plot_register(spc_register(sig, top_n = 3))
```
