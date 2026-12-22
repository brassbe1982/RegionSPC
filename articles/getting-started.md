# Getting started with RegionSPC

RegionSPC monitors household consumption, poverty and inequality across
the regions of a regional bloc with statistical process control. This
vignette runs the whole Phase I workflow on the simulated households
that ship with the package:

> profile → indices → signals → register → maps → bundle → report.

Everything runs in a few seconds. No survey microdata ship with the
package; see
[`vignette("waemu-replication")`](https://brassbe1982.github.io/RegionSPC/articles/waemu-replication.md)
for the real EHCVM data and
[`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md)
for the Phase II copula model.

``` r

library(RegionSPC)
```

## 1. A household profile

A *profile* is a household table in a standard layout: country, region,
year, survey weight, cluster and stratum, food and non-food consumption,
household size and poverty line. `waemu_synthetic` has the column layout
of the EHCVM welfare files for Burkina Faso, Côte d’Ivoire and Togo in
2018 and 2021, but its values are simulated.

``` r

p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
dim(p)
#> [1] 2448   37
head(p[, c("country", "region", "region_id", "year", "weight", "food",
           "nonfood", "hhsize", "poverty_line")])
#>   country            region region_id year  weight      food   nonfood hhsize
#> 1     BFA Boucle du Mouhoun        46 2018 289.816  615289.2  227151.7      4
#> 2     BFA Boucle du Mouhoun        46 2018 297.014 1349749.7 1323255.4      6
#> 3     BFA Boucle du Mouhoun        46 2018 269.141 5330771.5 2436192.6      5
#> 4     BFA Boucle du Mouhoun        46 2018 285.291 2021373.1 1127583.5      6
#> 5     BFA Boucle du Mouhoun        46 2018 281.177  591314.7  616123.4      5
#> 6     BFA Boucle du Mouhoun        46 2018 295.838  450794.3  225147.0      4
#>   poverty_line
#> 1     194628.8
#> 2     194628.8
#> 3     194628.8
#> 4     194628.8
#> 5     194628.8
#> 6     194628.8
```

[`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
matches the regions to the bloc specification
([`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md)),
builds the strata from country, survey region and milieu, and checks the
poverty lines against the specification. Data from any other source
enter through
[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
(see
[`vignette("new-bloc")`](https://brassbe1982.github.io/RegionSPC/articles/new-bloc.md)),
and a fully simulated bloc with known shifts comes from
[`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md).

## 2. Phase I indices

[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
computes the indices by region (or country, or any grouping) for every
profile. The defaults are the corrected ones: survey weights times
household size (person-level indices), each country’s own poverty line,
standard FGT labels and design-based standard errors with t-quantiles on
the design degrees of freedom.

``` r

tab <- spc_indices(p, by = "region",
                   indices = c("gini", "atkinson", "watts", "fgt0", "fgt1"))
tab
#> <spc_index_table> 5 indices x 51 groups x 2 years
#>   by: country x region; unit: person; welfare: total/hhsize
#>   growth: simple (2018 -> 2021); se: linearization
#>  country            region gini_2018 gini_2021 gini_change gini_se_2018
#>      BFA Boucle du Mouhoun    0.2681    0.3399      26.770      0.05728
#>      BFA          Cascades    0.2684    0.3308      23.270      0.04943
#>      BFA            Centre    0.3385    0.3548       4.841      0.05311
#>      BFA        Centre-Est    0.3659    0.3413      -6.744      0.04820
#>      BFA       Centre-Nord    0.2510    0.3631      44.660      0.04633
#>      BFA      Centre-Ouest    0.3884    0.3703      -4.662      0.03170
#>      BFA        Centre-Sud    0.2571    0.3210      24.870      0.07192
#>      BFA               Est    0.1901    0.4087     115.000      0.02591
#>      BFA      Haut-Bassins    0.4444    0.2934     -33.970      0.13830
#>      BFA              Nord    0.2435    0.2932      20.420      0.02773
#>  gini_se_2021 atkinson_2018 atkinson_2021 atkinson_change atkinson_se_2018
#>       0.06297       0.06222       0.08964           44.08         0.025590
#>       0.02137       0.05715       0.09272           62.24         0.020960
#>       0.10620       0.09409       0.10580           12.41         0.022620
#>       0.05052       0.10530       0.09430          -10.42         0.026920
#>       0.02103       0.05155       0.11280          118.70         0.017600
#>       0.07494       0.13280       0.11450          -13.77         0.019020
#>       0.05744       0.06122       0.08336           36.18         0.030590
#>       0.02676       0.02962       0.13760          364.40         0.007716
#>       0.05747       0.16440       0.07137          -56.59         0.076830
#>       0.02557       0.04891       0.06740           37.82         0.010300
#>  atkinson_se_2021 watts_2018 watts_2021 watts_change watts_se_2018
#>           0.03206   0.022560    0.04832       114.20      0.019510
#>           0.01278   0.005263    0.03933       647.20      0.007786
#>           0.06099   0.008557    0.27550      3120.00      0.005665
#>           0.02185   0.102800    0.07237       -29.63      0.077930
#>           0.01031   0.037780    0.09408       149.00      0.025680
#>           0.04759   0.129000    0.11430       -11.40      0.091800
#>           0.03006   0.027530    0.04392        59.56      0.011580
#>           0.01762   0.012810    0.04785       273.50      0.017390
#>           0.02305   0.255300    0.10770       -57.81      0.239000
#>           0.01084   0.036600    0.01756       -52.02      0.023020
#>  watts_se_2021 fgt0_2018 fgt0_2021 fgt0_change fgt0_se_2018 fgt0_se_2021
#>        0.02532   0.05138   0.30790      499.30      0.03690      0.17930
#>        0.01786   0.01701   0.07636      349.00      0.02516      0.03888
#>        0.25080   0.16030   0.40840      154.80      0.05821      0.12700
#>        0.05102   0.33620   0.19930      -40.72      0.21070      0.15850
#>        0.03816   0.14420   0.18070       25.36      0.09799      0.07331
#>        0.12080   0.18090   0.25270       39.67      0.12120      0.12610
#>        0.05134   0.06662   0.08881       33.31      0.03181      0.10380
#>        0.03435   0.18750   0.12710      -32.21      0.06310      0.06617
#>        0.06398   0.41970   0.27270      -35.04      0.33290      0.19730
#>        0.01466   0.11900   0.05362      -54.93      0.06268      0.04478
#>  fgt1_2018 fgt1_2021 fgt1_change fgt1_se_2018 fgt1_se_2021 n_2018 n_2021
#>   0.017120   0.04278     149.800     0.014300      0.02256     24     24
#>   0.004527   0.03027     568.800     0.006696      0.01394     24     24
#>   0.008284   0.16830    1932.000     0.005430      0.13760     24     24
#>   0.084000   0.05822     -30.690     0.062580      0.04203     24     24
#>   0.032090   0.06139      91.290     0.021820      0.02490     24     24
#>   0.088020   0.07932      -9.881     0.061520      0.07577     24     24
#>   0.022510   0.03464      53.880     0.009754      0.04049     24     24
#>   0.011130   0.03656     228.400     0.014910      0.02487     24     24
#>   0.185400   0.08211     -55.720     0.170300      0.04855     24     24
#>   0.028910   0.01497     -48.210     0.016450      0.01251     24     24
#>   ... 41 more rows
head(as.data.frame(tab)[, c("country", "region", "gini_2018", "gini_2021",
                            "fgt0_2018", "fgt0_2021", "fgt0_change")])
#>   country            region gini_2018 gini_2021  fgt0_2018 fgt0_2021
#> 1     BFA Boucle du Mouhoun 0.2680971 0.3398604 0.05137608 0.3078960
#> 2     BFA          Cascades 0.2683864 0.3308495 0.01700820 0.0763649
#> 3     BFA            Centre 0.3384556 0.3548388 0.16028963 0.4083521
#> 4     BFA        Centre-Est 0.3659348 0.3412554 0.33617478 0.1992826
#> 5     BFA       Centre-Nord 0.2510294 0.3631355 0.14415832 0.1807155
#> 6     BFA      Centre-Ouest 0.3883796 0.3702743 0.18092433 0.2527049
#>   fgt0_change
#> 1   499.29830
#> 2   348.98866
#> 3   154.75889
#> 4   -40.72053
#> 5    25.35907
#> 6    39.67435
```

The welfare measure is the one of the article, nominal consumption per
capita (`total / hhsize`), in both modes. The official EHCVM poverty
lines were built for the World Bank’s real per-capita aggregate `pcexp`,
so the nominal headcounts are not the official poverty rates. The
official measure stays available as a robustness check; with person
weights it reproduces the official national headcount rates:

``` r

spc_indices(welfare_measure(p, concept = "pcexp", name = "real_pc"), by = "country", welfare = "real_pc", indices = "fgt0")
#> <spc_index_table> 1 index x 3 groups x 2 years
#>   by: country; unit: person; welfare: real_pc
#>   growth: simple (2018 -> 2021); se: linearization
#>  country fgt0_2018 fgt0_2021 fgt0_change fgt0_se_2018 fgt0_se_2021 n_2018
#>      BFA    0.1784    0.1455     -18.400      0.04611      0.03027    312
#>      CIV    0.2332    0.2239      -3.996      0.02350      0.02205    792
#>      TGO    0.1642    0.2470      50.430      0.03542      0.07019    120
#>  n_2021
#>     312
#>     792
#>     120
```

`legacy = TRUE` reproduces the published computation instead
(unweighted, per household, Burkina Faso’s line for every country, the
[`ineq::Foster`](https://rdrr.io/pkg/ineq/man/pov.html) exponents and
midpoint growth); it exists to replicate the paper, not for new
analyses.

## 3. Signals

The signalling rules of the companion article compare each region with
the bloc-wide centre line (S2: level above the centre line) and with its
own previous value (S3: rising).
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
applies them and, by default, adds their calibrated versions (`S2cal`,
`S3cal`): one-sided tests against the centre line and the previous value
with the design-based standard errors and a Benjamini-Hochberg
adjustment across regions.

``` r

sig <- spc_signals(tab)
sig
#> <spc_signals> 255 rows: 51 regions x 5 indices
#>   centre: mean; growth: simple
#>   calibrated flags: alpha = 0.05, BH, t on design df
#>     index       type centre_2018 S2_2018 S2cal_2018 centre_2021 S2_2021
#>      gini inequality     0.31320      26          0     0.30520      26
#>  atkinson inequality     0.08491      25          0     0.07802      22
#>     watts    poverty     0.08898      23          0     0.07110      18
#>      fgt0    poverty     0.21950      21          0     0.20300      20
#>      fgt1    poverty     0.06677      21          0     0.05322      18
#>  S2cal_2021 S3 S3cal zero_base S2_and_S3
#>           0 21     0         0        15
#>           0 22     0         0        14
#>           0 21     0         2        13
#>           0 23     0         2        16
#>           0 20     0         2        13
s <- as.data.frame(sig)
head(s[s$index == "fgt0", c("region", "S2_2021", "S3", "S2cal_2021",
                            "S3cal", "priority")])
#>                region S2_2021    S3 S2cal_2021 S3cal priority
#> 154 Boucle du Mouhoun    TRUE  TRUE      FALSE FALSE        3
#> 155          Cascades   FALSE  TRUE      FALSE FALSE        1
#> 156            Centre    TRUE  TRUE      FALSE FALSE        3
#> 157        Centre-Est   FALSE FALSE      FALSE FALSE        1
#> 158       Centre-Nord   FALSE  TRUE      FALSE FALSE        1
#> 159      Centre-Ouest    TRUE  TRUE      FALSE FALSE        3
```

The rule flags have no false-alarm control: in the Monte Carlo study
shipped in `inst/montecarlo/`, rules S2 and S3 flag about half of the
regions of a bloc that is entirely in control. The calibrated flags keep
the false-alarm rate near its nominal level (see
[`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md)).

## 4. The register of flagged regions

[`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
turns the signals into the register of Table 9 of the article: the top
regions of each chart, the rules they meet and a priority score (3 when
a region is both high and rising on a poverty index).

``` r

reg <- spc_register(sig, top_n = 3)
reg
#> <spc_register> 16 regions flagged (top 3 per chart)
#>  country region            priority
#>  BFA     Centre            3
#>     signals: S2 2021: Watts, FGT(1) poverty gap; S3: Watts, FGT(1)
#>         poverty gap
#>  CIV     Moronou           3
#>     signals: S2 2021: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  BFA     Plateau-Central   3
#>     signals: S3: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  CIV     San-Pédro         3
#>     signals: S2 2021: Watts, FGT(1) poverty gap
#>  CIV     Yamoussoukro      3
#>     signals: S2 2021: FGT(0) headcount
#>  CIV     N'zi              3
#>     signals: S2 2021: FGT(0) headcount
#>  BFA     Boucle du Mouhoun 3
#>     signals: S3: FGT(0) headcount
#>  BFA     Est               2
#>     signals: S2 2021: Gini, Atkinson; S3: Gini, Atkinson
#>  CIV     Iffou             2
#>     signals: S2 2021: Gini, Atkinson; S3: Gini, Atkinson
#>  CIV     Bafing            2
#>     signals: S2 2021: Gini, Atkinson; S2 2018: FGT(0) headcount
#>  BFA     Sahel             1
#>     signals: S2 2018: Gini, Atkinson, Watts, FGT(0) headcount, FGT(1)
#>         poverty gap
#>  BFA     Haut-Bassins      1
#>     signals: S2 2018: Gini, Atkinson, Watts, FGT(1) poverty gap
#>  CIV     Grands Ponts      1
#>     signals: S3: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  CIV     Marahoué          1
#>     signals: S2 2018: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  CIV     Worodougou        1
#>     signals: S3: Gini, Atkinson
#>  CIV     Agnéby-Tiassa     1
#>     signals: S2 2018: Gini, Atkinson
plot_register(reg)
```

![](getting-started_files/figure-html/register-1.png)

## 5. Maps and charts

Maps join the indices to the bundled open-licence region layer
(`waemu_regions`, see `inst/COPYRIGHTS`). Regions that meet S2 or S3 are
outlined.

``` r

plot_spc_map(tab, "fgt0", profile = 2021, signals = TRUE)
```

![](getting-started_files/figure-html/maps-1.png)

``` r

plot_spc_map(tab, "gini", profile = "change", signals = TRUE)
```

![](getting-started_files/figure-html/maps-2.png)

A control chart shows each region against the centre line, and a funnel
plot against limits that widen as the effective sample size falls.

``` r

plot_control_chart(sig, "fgt0", 2021)
```

![](getting-started_files/figure-html/charts-1.png)

``` r

plot_funnel(tab, "fgt0", 2021)
```

![](getting-started_files/figure-html/charts-2.png)

`plot_spc_map(..., interactive = TRUE)` draws the same maps with
‘leaflet’.

## 6. A results bundle

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)
runs the steps above (and, when given, the ANOVA tests, a stored Phase
II extract, the Phase I–Phase II link and the policy map) and collects
everything in one `spc_bundle`. The bundle holds aggregates only, so it
can be shared when the microdata cannot.

``` r

b <- run_monitoring(bloc_waemu(), p,
                    steps = c("indices", "signals", "register", "anova"),
                    indices = c("gini", "watts", "fgt0", "fgt1"))
b
#> <spc_bundle> WAEMU, corrected mode, profiles 2018 and 2021
#>   units: 51 regions in 3 countries
#>   households: 2,448
#>   steps: indices, signals, register, anova
#>   indices: gini, watts, fgt0, fgt1
#>   register: 24 regions (top 5 per chart), 12 with priority 3
#>   calibrated register: 0 regions
#>   created 2026-12-22 05:15:22 UTC (RegionSPC 0.1.0)
summary(b)
#> Monitoring bundle: WAEMU, corrected mode, 2018 vs 2021
#> 
#> Households by country and year:
#>        year
#> country 2018 2021
#>     BFA  312  312
#>     CIV  792  792
#>     TGO  120  120
#> 
#> Regional signals:
#>  index       type centre_2018 S2_2018 S2cal_2018 centre_2021 S2_2021 S2cal_2021
#>   gini inequality     0.31320      26          0     0.30520      26          0
#>  watts    poverty     0.08898      23          0     0.07110      18          0
#>   fgt0    poverty     0.21950      21          0     0.20300      20          0
#>   fgt1    poverty     0.06677      21          0     0.05322      18          0
#>  S3 S3cal zero_base S2_and_S3
#>  21     0         0        15
#>  21     0         2        13
#>  23     0         2        16
#>  20     0         2        13
#> 
#> Register (first 10 regions):
#>  country            region priority
#>      CIV           Moronou        3
#>      CIV         San-Pédro        3
#>      BFA            Centre        3
#>      BFA   Plateau-Central        3
#>      CIV           Cavally        3
#>      CIV      Yamoussoukro        3
#>      CIV              N'zi        3
#>      TGO          Plateaux        3
#>      CIV            Bélier        3
#>      BFA Boucle du Mouhoun        3
#> 
#> Cross-national ANOVA:
#>  index profile df1 df2       F       p significant
#>   gini    2021   2  48 1.55586 0.22146       FALSE
#>  watts    2021   2  48 0.15753 0.85469       FALSE
#>   fgt0    2021   2  48 0.51242 0.60228       FALSE
#>   fgt1    2021   2  48 0.09172 0.91252       FALSE
#>   gini  change   2  48 1.27143 0.28970       FALSE
#>  watts  change   2  46 2.53325 0.09043       FALSE
#>   fgt0  change   2  46 1.28895 0.28533       FALSE
#>   fgt1  change   2  46 2.79600 0.07146       FALSE
plot(b, "map", index = "fgt0")
```

![](getting-started_files/figure-html/bundle-1.png)

Bundles are saved and read back with
[`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md)
and
[`read_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md);
[`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
diffs a legacy and a corrected bundle (the data of the errata report).

``` r

f <- file.path(tempdir(), "bundle.rds")
save_bundle(b, f)
identical(read_bundle(f)$indices, b$indices)
#> [1] TRUE
```

## 7. Reports

[`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)
renders one of five ‘Quarto’ templates from a bundle: a bloc report, a
national report, a regional brief, the errata report and a technical
appendix, in English or French, as html, docx or pdf. It needs the
Quarto command-line tool, so it is not run here.

``` r

render_report(b, "bloc", lang = "en", format = "html",
              output_dir = tempdir())
render_report(b, "regional_brief", lang = "fr", format = "docx",
              output_dir = tempdir(),
              params = list(country = "BFA", region = "Sahel"))
```

The same bundles drive the Shiny platform, RegionSPCapp.

## Where next

- [`vignette("waemu-replication")`](https://brassbe1982.github.io/RegionSPC/articles/waemu-replication.md):
  reproducing the published results and the corrected ones from your own
  copy of the EHCVM data.
- [`vignette("new-bloc")`](https://brassbe1982.github.io/RegionSPC/articles/new-bloc.md):
  another regional bloc.
- [`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md):
  the functions that address the limitations of the article, with the
  Monte Carlo summary.
- [`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md):
  the Phase II copula regression.
