# Closing the limitations of the companion article

Section 5.2 of the companion article assesses the assumptions of the
monitoring framework, and Section 5.3 specifies the region-level
analyses still required. Each one has a function in RegionSPC:

## Details

|  |  |  |
|----|----|----|
| Section | Limitation | Function(s) |
| 5.2.1 | log-normal margins checked on the pooled sample only | [`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md), [`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md), [`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md) |
| 5.2.2 | endogeneity of education and participation | [`endog_check()`](https://brassbe1982.github.io/RegionSPC/reference/endog_check.md) |
| 5.2.3 | one copula family for all regions; no lower-tail dependence | [`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md) |
| 5.2.4 | the MRF neighbourhood graph is a modelling choice | [`adjacency_sensitivity()`](https://brassbe1982.github.io/RegionSPC/reference/adjacency_sensitivity.md) |
| 5.2.5 | economic, not probabilistic, reference values; no run-length properties | [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md) (`calibrated = TRUE`), [`confint.spc_index_table()`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md), [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md), [`spc_limits_sequential()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_sequential.md), [`spc_arl()`](https://brassbe1982.github.io/RegionSPC/reference/spc_arl.md) |
| 5.2.6 | clustering and stratification ignored; nominal welfare | [`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md), [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md) (`concept = "pcexp"`, `deflate`, `price_table`) |
| 5.3 | region-level tests of the joint readings of Table 8 | [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md), [`dependence_shift()`](https://brassbe1982.github.io/RegionSPC/reference/dependence_shift.md), [`dfl_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/dfl_decompose.md), [`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md) |

[`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)
draws the stratified cluster subsamples on which the new copula fits
stay feasible.

**Section 5.2.5, probabilistic and sequential limits.** The rules of
Table 4 compare indices with the bloc-wide centre line and with their
previous value, so their false-alarm rate is not defined. Layer 6 of the
package adds calibrated alternatives: one-sided confidence bounds
against the centre line with design-based standard errors (`S2cal`,
`S3cal`, optionally with Benjamini-Hochberg control; t references on the
design degrees of freedom, which matter when a region has few
enumeration areas), funnel limits, and Shewhart, EWMA and CUSUM limits
for a series of profiles, estimated from baseline profiles, with their
average run lengths. The example below is ready for a vignette: it
monitors a headcount series of four profiles, with the first two as the
Phase I baseline.

## Examples

``` r
# Section 5.2.5: calibrated and sequential limits
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
tab <- spc_indices(p, indices = c("fgt0", "watts"))
sig <- spc_signals(tab, calibrated = TRUE, fdr = TRUE)
table(rule = sig$S2_2021, calibrated = sig$S2cal_2021)
#>        calibrated
#> rule    FALSE
#>   FALSE    64
#>   TRUE     38
head(spc_limits_funnel(tab, "fgt0"))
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
# a headcount series over four profiles; 2018 and 2021 are the baseline
s <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
                year = rep(c(2018, 2021, 2024, 2027), 3),
                value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30, 0.30,
                          0.50, 0.49, 0.50, 0.51), se = 0.01)
spc_limits_sequential(s, method = "cusum", baseline_profiles = c(2018, 2021))
#> <spc_sequential> cusum; baseline: 2018, 2021 (sigma from standard
#>     errors); 0 signal(s)
#>  unit year value   se phase   mu0    sigma       z ucl lcl statistic signal
#>     A 2018  0.40 0.01     I 0.405 0.007071 -0.7071   5   0    0.0000  FALSE
#>     A 2021  0.41 0.01     I 0.405 0.007071  0.7071   5   0    0.2071  FALSE
#>     A 2024  0.40 0.01    II 0.405 0.012250 -0.4082   5   0    0.0000  FALSE
#>     A 2027  0.47 0.01    II 0.405 0.012250  5.3070   5   0    4.8070  FALSE
#>     B 2018  0.30 0.01     I 0.305 0.007071 -0.7071   5   0    0.0000  FALSE
#>     B 2021  0.31 0.01     I 0.305 0.007071  0.7071   5   0    0.2071  FALSE
#>     B 2024  0.30 0.01    II 0.305 0.012250 -0.4082   5   0    0.0000  FALSE
#>     B 2027  0.30 0.01    II 0.305 0.012250 -0.4082   5   0    0.0000  FALSE
#>     C 2018  0.50 0.01     I 0.495 0.007071  0.7071   5   0    0.2071  FALSE
#>     C 2021  0.49 0.01     I 0.495 0.007071 -0.7071   5   0    0.0000  FALSE
#>     C 2024  0.50 0.01    II 0.495 0.012250  0.4082   5   0    0.0000  FALSE
#>     C 2027  0.51 0.01    II 0.495 0.012250  1.2250   5   0    0.7247  FALSE
# in-control and out-of-control average run lengths of the CUSUM
spc_arl(method = "cusum", shift = c(0, 1), nsim = 200, seed = 1)
#>   shift     arl        se       sdrl   mrl censored
#> 1     0 899.165 55.653642 787.061348 704.5        0
#> 2     1  10.410  0.403078   5.700383   9.0        0
```
