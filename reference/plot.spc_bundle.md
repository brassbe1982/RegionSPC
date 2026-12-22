# Plot a results bundle

Draws one figure of an
[`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)
on demand (figures are not stored in the bundle).

## Usage

``` r
# S3 method for class 'spc_bundle'
plot(
  x,
  type = c("map", "national", "chart", "funnel", "register", "mplpms"),
  index = NULL,
  profile = NULL,
  param = "tau",
  ...
)
```

## Arguments

- x:

  An `spc_bundle`.

- type:

  `"map"` (regional choropleth with signal outlines,
  [`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md)),
  `"national"` (national map), `"chart"` (control chart,
  [`plot_control_chart()`](https://brassbe1982.github.io/RegionSPC/reference/plot_control_chart.md)),
  `"funnel"`
  ([`plot_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/plot_funnel.md)),
  `"register"`
  ([`plot_register()`](https://brassbe1982.github.io/RegionSPC/reference/plot_register.md))
  or `"mplpms"` (regional Phase II quantity,
  [`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md)).

- index:

  Index (default the headcount ratio: `fgt0`, or `foster1` in legacy
  mode).

- profile:

  A year or `"change"`; default the latest year.

- param:

  Phase II quantity for `type = "mplpms"`.

- ...:

  Further arguments to the plotting function.

## Value

A `ggplot` object.

## Examples

``` r
b <- read_bundle(system.file("extdata", "waemu_bundle_corrected.rds",
                             package = "RegionSPC"))
plot(b, "map", index = "fgt0", profile = 2021)

plot(b, "chart", index = "watts")

plot(b, "mplpms", param = "tau")
```
