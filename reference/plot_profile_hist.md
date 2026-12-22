# Histograms of household per-capita expenditure (Figure 3)

Histograms of per-capita food and non-food expenditure, in levels and,
with `log = TRUE`, in logs, as in Figure 3 of the companion article.

## Usage

``` r
plot_profile_hist(
  profile,
  vars = c("food", "nonfood"),
  log = TRUE,
  per_capita = TRUE,
  bins = 50,
  weights = FALSE
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- vars:

  Expenditure columns of the profile; default `"food"` and `"nonfood"`.

- log:

  Add the panels of the logged values (non-positive values are left out
  of the log panels).

- per_capita:

  Divide by household size.

- bins:

  Number of histogram bins.

- weights:

  Weight the histograms by the survey weights.

## Value

A `ggplot` object.

## Examples

``` r
plot_profile_hist(as_profile(waemu_synthetic))
```
