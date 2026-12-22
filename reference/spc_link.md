# Link Phase I signals and Phase II regional estimates (Table 8)

For each flagged region, sets the unconditional estimates of Phase I
(index values, growth, S2/S3 signals and priority) beside the
conditional estimates of Phase II (the regional MRF effects of the
MPLPMS in the mean, scale and dependence equations, and the regional
average Kendall's tau): the region-by-region tabulation that Section 5.3
of the companion article requires to turn the joint readings of Table 8
into tested findings.

## Usage

``` r
spc_link(
  signals,
  regional,
  register = NULL,
  units = NULL,
  indices = NULL,
  map = NULL,
  basis = c("mean_scale", "mean"),
  rank_by = c("growth", "change")
)
```

## Arguments

- signals:

  A regional
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object.

- regional:

  An `mplpms_regional` object
  ([`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)),
  e.g. the `regional` element of a stored fit extract.

- register:

  Optional
  [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md):
  its regions are the flagged set, and its `rule` and `priority` are
  added.

- units:

  Optional data frame of units (`country`, `region`) used instead of the
  register; by default the units with priority \>= 2.

- indices:

  Phase I indices shown (default the poverty indices present plus the
  Gini index).

- map:

  Optional data frame with `region_id`, `country` and `region` (e.g.
  `unique(profile[, c("region_id", "country", "region")])`) to match
  regional effects to the Phase I units; by default the region names
  stored in `regional`.

- basis:

  Effects behind the `reading`: `"mean_scale"` (default; mean and scale
  effects, as Table 8) or `"mean"` (mean effects only).

- rank_by:

  Ranking of `growth_rank_<index>`: `"growth"` (default; growth rate) or
  `"change"` (absolute change).

## Value

An object of class `spc_link`: a data frame with one row per flagged
region (identifiers, `priority`, `rule`, Phase I columns
`<index>_<year>`, `<index>_growth`, `<index>_S3`, `growth_rank_<index>`,
`persistent_poverty`, `rising_poverty`; Phase II columns
`<param>_effect`, `<param>_se`, `<param>_lower`, `<param>_upper` for
every equation, `mu1_pct`, `mu2_pct` (percentage effects), `tau`,
`tau_quartile`, `sigma_quartile`, `reading` and `reading_effects`).
Attributes `years`, `indices`, `basis`, `rank_by`.

## Details

The `reading` column classifies each region by whether its Phase I
deviation persists after conditioning on household characteristics
(Section 2.4 and Table 8 of the companion article: "significant regional
effects in the conditional means and variances", figures 22 to 25):

- `"structural"`: an adverse regional effect is significant, i.e. the
  interval of the effect on log food or log non-food spending is below 0
  (the region spends less than households with the same characteristics
  elsewhere) or, with `basis = "mean_scale"` (default), the interval of
  a scale effect (log sigma of food or non-food) is above 0 (consumption
  is more dispersed than for comparable households elsewhere, which puts
  more of them below a line that lies under the median, and raises
  inequality): a location-specific component;

- `"higher-than-expected"`: no adverse effect, and a mean effect is
  significantly positive;

- `"compositional"`: no significant adverse or positive effect; the
  Phase I signal is consistent with the composition of the regional
  population.

`reading_effects` lists the significant effects behind the reading (e.g.
`"mu2-; sigma1+"`). `basis = "mean"` classifies on the mean effects only
(the rule before the P5/P6 audit). The intervals are the model-based
ones of `regional`; they ignore the survey design and are 1.5 to 2 times
too narrow for the WAEMU data (see
[`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)),
so borderline readings should be confirmed.

The column `tau_quartile` (1 to 4) places the regional tau among all
regions, `sigma_quartile` the larger of the two scale effects;
`persistent_poverty` is S2 on a poverty index in both profiles;
`growth_rank_<index>` ranks the units of `signals` by the growth rate of
the index (`rank_by = "growth"`, the rate of Table 4, \\100 (I_2 -
I_1)/I_1\\, as used for "highest growth" in Table 10; 1 = largest rise;
units with a zero base value, whose rate is undefined, are not ranked)
or by the absolute change \\I_2 - I_1\\ (`rank_by = "change"`).

## See also

[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md),
[`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md),
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md),
[`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)

## Examples

``` r
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
reg <- spc_register(sig, top_n = 3)
# a regional MPLPMS result for the same regions (here made up; in
# practice mplpms_regional(fit))
u <- unique(as.data.frame(sig)[, c("country", "region")])
u$region_id <- seq_len(nrow(u))
eff <- do.call(rbind, lapply(c("mu1", "mu2", "sigma1", "sigma2", "theta"),
  function(pa) data.frame(parameter = pa, region_id = as.character(u$region_id),
                          estimate = rnorm(nrow(u), 0, 0.1), se = 0.03)))
eff$lower <- eff$estimate - 1.96 * eff$se
eff$upper <- eff$estimate + 1.96 * eff$se
rg <- structure(list(effects = eff,
                     parameters = data.frame(region_id = as.character(u$region_id),
                                             tau = runif(nrow(u), 0.2, 0.5))),
                class = "mplpms_regional")
lk <- spc_link(sig, rg, register = reg, map = u)
lk[, c("country", "region", "priority", "watts_growth", "mu1_pct", "reading")]
#>    country            region priority watts_growth    mu1_pct
#> 1      CIV           Moronou        3     39.09740 -3.8661789
#> 2      BFA   Plateau-Central        3           NA 16.3203826
#> 3      BFA            Centre        3   3119.66069 -8.0166737
#> 4      CIV      Yamoussoukro        3     73.73633 -6.8304762
#> 5      CIV         San-Pédro        3    127.68515 -1.6317759
#> 6      CIV              N'zi        3    339.27205 -0.5913784
#> 7      BFA Boucle du Mouhoun        3    114.15303 -6.0723500
#> 8      CIV            Bafing        2    -72.78898 -0.4483281
#> 9      BFA               Est        2    273.49514  7.6626424
#> 10     CIV             Iffou        2    -56.16886 14.5530622
#> 11     BFA             Sahel        1    -99.26366  3.9754184
#> 12     BFA      Haut-Bassins        1    -57.80667  5.9268034
#> 13     CIV      Grands Ponts        1           NA -0.5597151
#> 14     CIV          Marahoué        1    -88.79855 -4.0650143
#> 15     CIV        Worodougou        1    129.30912 -6.6557178
#> 16     CIV     Agnéby-Tiassa        1    -82.92290 11.9064526
#>                 reading
#> 1         compositional
#> 2            structural
#> 3            structural
#> 4            structural
#> 5            structural
#> 6         compositional
#> 7            structural
#> 8            structural
#> 9            structural
#> 10 higher-than-expected
#> 11 higher-than-expected
#> 12        compositional
#> 13           structural
#> 14 higher-than-expected
#> 15           structural
#> 16 higher-than-expected
```
