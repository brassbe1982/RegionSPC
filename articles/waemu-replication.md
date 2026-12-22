# Reproducing the WAEMU study: published and corrected results

RegionSPC is the companion software of *Application of Advanced
Statistical Process Control methodologies to Regional Consumption
Process Monitoring: Evidence from the WAEMU bloc* (Niankara, manuscript
under review). The study uses the EHCVM surveys of 2018/19 and 2021/22:
119,189 households in the 103 regions of the eight WAEMU countries.

The package has two modes.

- `legacy = TRUE` repeats the published computation step by step. It
  reproduces the 18 published index columns to within 2e-11, the ANOVA F
  values and Tukey contrasts, and the AIC, BIC and Kendall’s tau of the
  Gaussian row of Table 7.
- The default, corrected mode fixes the issues found while turning the
  analysis script into a package (findings A1 to A10 below) and
  recomputes everything.

The EHCVM microdata are distributed by the World Bank Microdata Library
and cannot be redistributed, so **this vignette does not run any step on
microdata**: that code is shown with `eval = FALSE`. The results shown
come from two results bundles that ship with the package. They hold
aggregates only (regional and national indices, signals, register, tests
and a Phase II extract) and were produced by the code below.

``` r

library(RegionSPC)
```

## 1. From your own copy of the data

The published analysis worked from one RData file,
`WAEMUDatPanl_comb_1821.RData`.
[`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)
reads it, drops the polygon that every household row carries (finding
A5: 2.1 GB on disk, 4.9 MB without it) and returns a profile plus the
legacy region table.

``` r

imp <- import_legacy_rdata("path/to/WAEMUDatPanl_comb_1821.RData")
p <- imp$profile          # 119,189 households, legacy column layout
```

Raw EHCVM welfare files (csv, dta or sav) enter through
[`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)
and
[`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
instead.

### Phase I in both modes

``` r

legacy    <- spc_indices(p, by = "region", legacy = TRUE)
corrected <- spc_indices(p, by = "region")      # weights, own lines, SEs
sig_l <- spc_signals(legacy)
sig_c <- spc_signals(corrected)
spc_register(sig_l, top_n = 5)   # Table 9 as published
spc_register(sig_c, top_n = 5)   # the corrected register
spc_anova(legacy, "watts")       # the published F tests and Tukey HSD
```

### The welfare measure and the official-measure robustness check

Both modes use the welfare measure of the article, nominal consumption
per capita (`dtot / hhsize`); the corrected mode changes the weights,
the poverty lines and the formulas, not the welfare concept. The
official poverty lines (`zref`) were built for the World Bank’s real
per-capita aggregate `pcexp`, so the corrected nominal headcounts are a
few points above the official rates. The official measure stays
available, and with person weights it reproduces the official national
headcount rates of the EHCVM (for example 38.5% in Benin and 41.4% in
Burkina Faso in 2018). Run it as the official-measure robustness check:

``` r

spc_indices(welfare_measure(p, concept = "pcexp", name = "real_pc"), by = "country", welfare = "real_pc")
```

The errata report (its Section 7.6) lists which conclusions depend on
this choice; for example, with `pcexp` no national headcount change
between the two profiles is significant.

### Phase II in both modes

The full-data copula fits are long (about 20 minutes for the legacy fit
and two to five hours for each corrected fit, see
[`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md)).
[`fit_cache()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
stores a fit so that it runs once.

``` r

fit_l <- fit_cache("mplpms_legacy.rds", mplpms(p, legacy = TRUE))
fit_c <- fit_cache("mplpms_corrected.rds", mplpms(p))
mplpms_table(list(legacy = fit_l, corrected = fit_c))
```

### Bundles and the errata data

``` r

bl <- run_monitoring(bloc_waemu(), p, legacy = TRUE, mplpms_fit = fit_l)
bc <- run_monitoring(bloc_waemu(), p, mplpms_fit = fit_c)
save_bundle(bl, "waemu_bundle_legacy.rds")
save_bundle(bc, "waemu_bundle_corrected.rds")
er <- compare_legacy(bl, bc)
render_report(bc, "errata", legacy_bundle = bl, format = "html")
```

## 2. The stored WAEMU results

The two bundles produced by this code ship in `inst/extdata`.

``` r

bl <- read_bundle(system.file("extdata", "waemu_bundle_legacy.rds",
                              package = "RegionSPC"))
bc <- read_bundle(system.file("extdata", "waemu_bundle_corrected.rds",
                              package = "RegionSPC"))
bl
#> <spc_bundle> WAEMU, legacy mode, profiles 2018 and 2021
#>   units: 103 regions in 8 countries
#>   households: 119,189
#>   steps: indices, signals, register, anova, mplpms, link, policy
#>   indices: Atkinson, Gini, watts, sen, foster0, foster1
#>   register: 36 regions (top 5 per chart), 26 with priority 3
#>   Phase II: legacy_N, tau = 0.348
#>   link: 36 regions (higher-than-expected 5, structural 31)
#>   policy: 127 unit-instrument pairs
#>   created 2026-12-04 11:57:29 +04 (RegionSPC 0.1.0)
bc
#> <spc_bundle> WAEMU, corrected mode, profiles 2018 and 2021
#>   units: 103 regions in 8 countries
#>   households: 119,189
#>   steps: indices, signals, register, anova, mplpms, link, policy
#>   indices: atkinson, gini, watts, sen, fgt0, fgt1, fgt2
#>   register: 26 regions (top 5 per chart), 12 with priority 3
#>   calibrated register: 23 regions
#>   Phase II: corr_N, tau = 0.349
#>   link: 26 regions (compositional 12, higher-than-expected 1,
#>       structural 13)
#>   policy: 83 unit-instrument pairs
#>   created 2026-12-04 11:57:32 +04 (RegionSPC 0.1.0)
```

### National poverty, published and corrected

The published national headcount (the column the paper labels “Foster α
= 1”, see A2) against the corrected headcount ratio:

``` r

nl <- as.data.frame(bl$indices$country)
nc <- as.data.frame(bc$indices$country)
nat <- data.frame(country = nl$country,
                  published_2018 = nl$foster1_2018,
                  published_2021 = nl$foster1_2021,
                  corrected_2018 = nc$fgt0_2018[match(nl$country, nc$country)],
                  corrected_2021 = nc$fgt0_2021[match(nl$country, nc$country)],
                  corrected_se_2021 =
                    nc$fgt0_se_2021[match(nl$country, nc$country)])
knitr::kable(nat, digits = 3)
```

| country | published_2018 | published_2021 | corrected_2018 | corrected_2021 | corrected_se_2021 |
|:---|---:|---:|---:|---:|---:|
| BEN | 0.206 | 0.225 | 0.424 | 0.384 | 0.010 |
| BFA | 0.311 | 0.313 | 0.448 | 0.447 | 0.014 |
| CIV | 0.100 | 0.146 | 0.422 | 0.395 | 0.010 |
| GNB | 0.209 | 0.322 | 0.476 | 0.519 | 0.010 |
| MLI | 0.182 | 0.258 | 0.473 | 0.491 | 0.017 |
| NER | 0.357 | 0.439 | 0.457 | 0.433 | 0.014 |
| SEN | 0.079 | 0.134 | 0.396 | 0.386 | 0.011 |
| TGO | 0.268 | 0.310 | 0.464 | 0.428 | 0.012 |

### What changes

[`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
diffs every index, growth rate, signal, register entry and
cross-national test of the two bundles.

``` r

er <- compare_legacy(bl, bc)
er
#> <spc_errata> legacy vs corrected, WAEMU
#>     component compared changed                              criterion
#>       indices     1110    1104        relative difference above 0.01%
#>  growth_rates      555     207           direction of change reversed
#>       signals      555     340 any S2/S3 flag or the priority differs
#>      register       47      32           entered or left the register
#>         anova       10       6                  5% conclusion differs
#> Register: kept 15, dropped 21, added 11
#> Legacy indices without a counterpart: foster0
er$anova
#>       index profile  F_legacy     p_legacy F_corrected p_corrected
#> 1  atkinson    2021 11.072625 3.644602e-10   3.2284057 0.004088693
#> 2      fgt0    2021  8.812195 2.570002e-08   1.6583103 0.128686377
#> 3      gini    2021  9.774433 4.027592e-09   2.8291198 0.010095288
#> 4       sen    2021  9.774315 4.028494e-09   1.9633899 0.068130530
#> 5     watts    2021  9.711229 4.540194e-09   2.0049639 0.062344201
#> 6  atkinson  change  1.756581 1.051963e-01   0.5592685 0.787095360
#> 7      fgt0  change  3.684580 1.450238e-03   1.4192078 0.206631379
#> 8      gini  change  1.494195 1.786286e-01   0.5800865 0.770554617
#> 9       sen  change  4.034958 6.550559e-04   1.4984429 0.177146118
#> 10    watts  change  3.927126 8.363274e-04   1.4217456 0.205625426
#>    significant_legacy significant_corrected changed
#> 1                TRUE                  TRUE   FALSE
#> 2                TRUE                 FALSE    TRUE
#> 3                TRUE                  TRUE   FALSE
#> 4                TRUE                 FALSE    TRUE
#> 5                TRUE                 FALSE    TRUE
#> 6               FALSE                 FALSE   FALSE
#> 7                TRUE                 FALSE    TRUE
#> 8               FALSE                 FALSE   FALSE
#> 9                TRUE                 FALSE    TRUE
#> 10               TRUE                 FALSE    TRUE
```

### The register

``` r

bc$register$rule
#> <spc_register> 26 regions flagged (top 5 per chart)
#>  country region      priority
#>  BFA     Centre-Sud  3
#>     signals: S3: Atkinson, Gini, Watts, Sen, FGT(0) headcount, FGT(1)
#>         poverty gap
#>  CIV     Folon       3
#>     signals: S2 2021: Watts, FGT(0) headcount, FGT(1) poverty gap; S3:
#>         Watts, Sen, FGT(1) poverty gap
#>  CIV     Bounkani    3
#>     signals: S2 2021: Watts, Sen, FGT(0) headcount; S3: Watts, Sen,
#>         FGT(1) poverty gap
#>  BFA     Sahel       3
#>     signals: S2 2021: Watts, Sen, FGT(0) headcount, FGT(1) poverty
#>         gap; S3: FGT(0) headcount
#>  BFA     Sud-Ouest   3
#>     signals: S2 2021: Atkinson, Gini; S3: Atkinson, Gini
#>  NER     Diffa       3
#>     signals: S3: Watts, Sen, FGT(0) headcount, FGT(1) poverty gap
#>  GNB     Oio         3
#>     signals: S2 2021: Sen, FGT(0) headcount, FGT(1) poverty gap
#>  GNB     Gabú        3
#>     signals: S2 2021: Watts, Sen, FGT(1) poverty gap
#>  SEN     Kolda       3
#>     signals: S3: Atkinson, Gini
#>  GNB     Quinara     3
#>     signals: S2 2021: FGT(0) headcount
#>  SEN     Tambacounda 3
#>     signals: S2 2018: Atkinson
#>  SEN     Sédhiou     3
#>     signals: S2 2018: FGT(0) headcount
#>  CIV     Bafing      2
#>     signals: S3: Atkinson, Gini; S2 2018: Sen, FGT(0) headcount,
#>         FGT(1) poverty gap
#>  BEN     Littoral    2
#>     signals: S2 2018: Atkinson, Gini; S2 2021: Atkinson, Gini
#>  BEN     Atakora     2
#>     signals: S2 2021: Atkinson, Gini; S3: Atkinson, Gini
#>  TGO     Savanes     1
#>     signals: S2 2018: Watts, Sen, FGT(0) headcount, FGT(1) poverty
#>         gap; S2 2021: Watts, Sen, FGT(1) poverty gap
#>  BFA     Centre      1
#>     signals: S2 2018: Atkinson, Gini; S2 2021: Atkinson, Gini; S3:
#>         FGT(0) headcount
#>  TGO     Maritime    1
#>     signals: S2 2018: Atkinson, Gini; S2 2021: Atkinson, Gini
#>  CIV     Tonkpi      1
#>     signals: S2 2018: Watts, Sen, FGT(0) headcount, FGT(1) poverty gap
#>  BFA     Nord        1
#>     signals: S2 2018: Watts, Sen, FGT(0) headcount, FGT(1) poverty gap
#>   ... 6 more rows
plot_spc_map(bc$signals$region, "fgt0", profile = 2021,
             signals = bc$signals$region, geometry = bc$geometry)
```

![](waemu-replication_files/figure-html/register-1.png)

### Phase II

``` r

rbind(published = bl$mplpms$table, corrected = bc$mplpms$table)[
  , c("copula", "AIC", "BIC", "theta", "tau", "tau_lower", "tau_upper",
      "regular")]
#>           copula        AIC        BIC     theta       tau tau_lower tau_upper
#> published      N 2569826379 2569832172 0.5171078 0.3478066 0.3475714 0.3480197
#> corrected      N    6847878    6853079 0.5187463 0.3487787 0.3448534 0.3522917
#>           regular
#> published    TRUE
#> corrected    TRUE
plot(bc, "mplpms", param = "tau")
```

![](waemu-replication_files/figure-html/table7-1.png)

The AIC of the published fit is inflated about 375-fold because the
expansion weights, whose mean is about 375, were used as frequency
weights (A6); Kendall’s tau hardly moves, but its interval widens about
17-fold here, the order of the factor of about 19 (the square root of
375) that the weights imply (the interval is simulated from the
posterior, so the ratio varies a little from run to run). The bundled
extracts carry the regional totals of
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)
(country random effect + MRF effect, and the within-country contrast),
so maps of spatial effects from these bundles show the identified
regional total by default; `effect = "mrf"` maps the raw MRF component
instead.

``` r

plot(bc, "mplpms", param = "effect_mu1")                  # regional total
```

![](waemu-replication_files/figure-html/phase2-total-1.png)

``` r

plot(bc, "mplpms", param = "effect_mu1", effect = "within")
```

![](waemu-replication_files/figure-html/phase2-total-2.png)

## 3. The audit findings

The findings below are documented in full, with every changed number,
figure and table, in the errata report (`01_Papers/Errata/` of the
project repository, rendered by `render_report(type = "errata")`).

| \# | Finding | Main consequence |
|----|----|----|
| A1 | Burkina Faso’s poverty line was used for every country | poverty levels and trends change; with each country’s own line the national headcount falls in 6 of 8 countries (significantly in 3) instead of rising everywhere |
| A2 | `ineq::Foster(parameter = p)` uses exponent p − 1, so the Foster columns are mislabelled | the “severity” column is the headcount ratio; the “incidence” column is not a poverty measure |
| A3 | Indices are unweighted and per household | levels describe the sample, not the population |
| A4 | Growth uses the midpoint formula, not the one stated in Table 4 | small changes, except a +200% ceiling from a zero base (Kidal, Dakar) |
| A5 | Every household row stores a region polygon | file size only |
| A6 | Expansion weights used as frequency weights in the copula regression | AIC/BIC about 375 times too large; intervals about 19 times too narrow |
| A7 | Positional factor recodes mislabel three variables (diploma, institutional sector, socio-professional category) | the CEPE and BAC labels are swapped, which reverses the education message |
| A8 | Small items (a hard-coded line, one sample size in the text) | negligible numerically |
| A9 | The legacy polygon list is named in GADM file order, so the MRF graph links the wrong regions | MRF component maps need redrawing; regional totals are robust |
| A10 | The text describes a country-of-origin random effect that the published code does not contain | Table 6, Figure 21 and the coefficient percentages of Section 3.3 |

Several of the article’s contributions survive the corrections (the
framework itself, the positive dependence between food and non-food
spending, the cross-country inequality differences of 2021), and the
package provides the calibrated rules, design-based intervals and
region-level tests that the article lists as further work
([`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md)).
