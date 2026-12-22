# Addressing the limitations of the monitoring framework

Section 5.2 of the companion article lists six limitations of the
monitoring framework, and Section 5.3 the region-level analyses it
leaves for further work. RegionSPC has a function for each (see
[`?limitations`](https://brassbe1982.github.io/RegionSPC/reference/limitations.md)).
This vignette takes them in turn, each with a short simulated example
and, where it exists, the stored result on the WAEMU data (aggregates
computed from the EHCVM microdata, which do not ship with the package).

Steps that fit a copula regression take seconds to minutes, so their
code is shown with `eval = FALSE` and their output is read from small
files computed by `data-raw/vignette_precompute.R` with exactly that
code.

``` r

library(RegionSPC)
pre <- readRDS("precomputed/limitations.rds")    # simulated examples
waemu <- readRDS("precomputed/waemu_limitations.rds")  # WAEMU aggregates
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
```

## 5.2.1 Log-normal margins

The Phase II model assumes log-normal margins, checked on the pooled
sample only.
[`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md)
tests the probability integral transforms (PIT) of a fitted model by
subgroup (residency, gender of the head, the poorest regions);
[`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md)
extracts them from a fit. Under a correct model the PITs are uniform:

``` r

set.seed(2)
n <- 3000
pit <- data.frame(u1 = runif(n), u2 = runif(n),
                  Residency = sample(c("Urban", "Rural"), n, TRUE),
                  hgender2 = sample(c("Male", "Female"), n, TRUE),
                  region_id = sample(1:10, n, TRUE),
                  food = rlnorm(n, 13), nonfood = rlnorm(n, 12),
                  hhsize = 5, weight = 1)
md <- margin_diagnostics(pit)
md
#> <spc_margin_diag> quantile-residual checks for 7 subgroup levels
#>          subgroup                    level response    n     mean    sd
#>               all           All households     food 3000  0.01630 1.010
#>               all           All households  nonfood 3000  0.00764 1.010
#>         residency                    Rural     food 1526  0.01690 1.000
#>         residency                    Rural  nonfood 1526  0.04990 1.050
#>         residency                    Urban     food 1474  0.01560 1.030
#>         residency                    Urban  nonfood 1474 -0.03610 0.979
#>            gender                   Female     food 1513  0.00839 1.020
#>            gender                   Female  nonfood 1513 -0.02250 1.020
#>            gender                     Male     food 1487  0.02430 1.010
#>            gender                     Male  nonfood 1487  0.03840 1.010
#>  poorest_quintile            Other regions     food 2384  0.01260 1.010
#>  poorest_quintile            Other regions  nonfood 2384  0.01190 1.020
#>  poorest_quintile Poorest-quintile regions     food  616  0.03060 1.040
#>  poorest_quintile Poorest-quintile regions  nonfood  616 -0.00867 0.987
#>  skewness   ks_D tail05
#>   0.02020 0.0191 0.0470
#>  -0.02710 0.0149 0.0490
#>  -0.02670 0.0201 0.0498
#>  -0.02660 0.0355 0.0518
#>   0.06550 0.0213 0.0441
#>  -0.04710 0.0264 0.0461
#>   0.00502 0.0256 0.0449
#>  -0.04820 0.0235 0.0529
#>   0.03620 0.0165 0.0491
#>  -0.00254 0.0293 0.0451
#>  -0.01240 0.0209 0.0466
#>  -0.06020 0.0197 0.0482
#>   0.13400 0.0280 0.0487
#>   0.11100 0.0227 0.0519
#> Note: KS p-values are nominal: the margins were fitted to the same
#>     data, so they are conservative (too large); compare ks_D across
#>     subgroups.
```

[`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md)
refits the margins (log-normal, gamma, Weibull, Dagum, Singh-Maddala, …)
by subgroup and ranks them by AIC:

``` r

ms <- margin_select_subgroup(p, by = "gender",
                             margins = c("LN", "GA", "DAGUM"),
                             covariates = c("year", "hhsize"), n_max = 600)
```

``` r

attr(pre$margin_select, "best")
#>   subgroup          level response margin   n LN_delta_AIC
#> 1      all All households     food  DAGUM 600     0.753604
#> 2      all All households  nonfood     LN 600     0.000000
#> 3   gender         Female     food     LN 467     0.000000
#> 4   gender         Female  nonfood     LN 467     0.000000
#> 5   gender           Male     food     LN 600     0.000000
#> 6   gender           Male  nonfood     LN 600     0.000000
```

On the WAEMU data the log-normal is the best margin in only 1 of 14
subgroup-by-response cells; Singh-Maddala, Dagum and Fisk margins fit
better (`LN_delta_AIC` is the AIC gap of the log-normal):

``` r

knitr::kable(waemu$margin_best, digits = 1)
```

| subgroup         | level                    | response | margin |    n | LN_delta_AIC |
|:-----------------|:-------------------------|:---------|:-------|-----:|-------------:|
| all              | All households           | food     | SM     | 3000 |         12.4 |
| all              | All households           | nonfood  | DAGUM  | 3000 |         21.0 |
| residency        | Rural                    | food     | SM     | 3000 |          9.1 |
| residency        | Rural                    | nonfood  | FISK   | 3000 |         34.0 |
| residency        | Urban                    | food     | SM     | 3000 |         43.1 |
| residency        | Urban                    | nonfood  | DAGUM  | 3000 |         32.0 |
| gender           | Female                   | food     | SM     | 3000 |         47.5 |
| gender           | Female                   | nonfood  | FISK   | 3000 |         16.3 |
| gender           | Male                     | food     | SM     | 3000 |          3.1 |
| gender           | Male                     | nonfood  | DAGUM  | 3000 |         19.3 |
| poorest_quintile | Other regions            | food     | SM     | 3000 |         40.8 |
| poorest_quintile | Other regions            | nonfood  | DAGUM  | 3000 |         25.2 |
| poorest_quintile | Poorest-quintile regions | food     | LN     | 3000 |          0.0 |
| poorest_quintile | Poorest-quintile regions | nonfood  | DAGUM  | 3000 |          3.1 |

## 5.2.2 Endogeneity of education and participation

[`endog_check()`](https://brassbe1982.github.io/RegionSPC/reference/endog_check.md)
fits a recursive copula model in which a binary covariate (e.g. a
diploma) is endogenous, and reports the correlation `rho` between the
unobservables of the two equations.

``` r

set.seed(5)
n <- 1500
cl <- rep(1:150, each = 10)
z <- rnorm(150)[cl]
e1 <- rnorm(n); e2 <- 0.4 * e1 + sqrt(1 - 0.16) * rnorm(n)
ed <- as.integer(0.8 * z + e1 > 0)
d <- data.frame(food = exp(12 + 0.3 * ed + 0.5 * e2), cluster = cl,
                educ = ed, x = rnorm(n), weight = 1)
endog_check(d, outcome = "food", endog = "educ", covariates = "x")
```

The method needs a valid instrument. The default leave-one-out cluster
mean is invalid when outcomes share cluster effects, as they do in the
EHCVM (residual intra-cluster correlation about 0.3), so **no WAEMU
result is reported** and the function prints a caution. Give a credible
instrument in `instrument` before reading `rho`.

## 5.2.3 One copula family for all regions

[`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md)
selects a copula family by region, by country or for the set of flagged
regions from the PITs of a fit, and reports Kendall’s tau and the tail
dependence coefficients. The PITs of the simulated Phase II fit of
[`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md)
(a Gaussian copula with tau = 0.35):

``` r

pit2 <- readRDS("precomputed/phase2.rds")$pit
lc <- local_copula(pit2, by = "region_id", engine = "grid", min_n = 50)
lc[, c("unit", "n", "family", "tau", "lambda_L")]
#>   unit   n   family       tau lambda_L
#> 1    1 182    frank 0.4154380        0
#> 2    2 163 gaussian 0.3772736        0
#> 3    3 146 gaussian 0.4077814        0
#> 4    4 175   gumbel 0.2931205        0
#> 5    5 156 gaussian 0.3609976        0
#> 6    6 163   gumbel 0.2963812        0
#> 7    7 164 gaussian 0.2874748        0
#> 8    8 168 gaussian 0.3750339        0
#> 9    9 183 gaussian 0.3845148        0
```

On the WAEMU data the t copula beats the Gaussian in all eight
countries, with modest lower-tail dependence:

``` r

knitr::kable(waemu$local_copula_country[, c("unit", "n", "family", "tau",
                                            "lambda_L",
                                            "delta_aic_gaussian")],
             digits = 3)
```

| unit |     n | family |   tau | lambda_L | delta_aic_gaussian |
|:-----|------:|:-------|------:|---------:|-------------------:|
| BEN  | 16044 | t      | 0.406 |    0.028 |             59.754 |
| BFA  | 14186 | t      | 0.399 |    0.028 |             49.398 |
| CIV  | 25957 | t      | 0.289 |    0.007 |             89.033 |
| GNB  | 10702 | t      | 0.339 |    0.015 |             42.865 |
| MLI  | 12745 | t      | 0.349 |    0.013 |             45.359 |
| NER  | 12646 | t      | 0.332 |    0.005 |             26.996 |
| SEN  | 14276 | t      | 0.391 |    0.096 |            210.030 |
| TGO  | 12633 | t      | 0.355 |    0.039 |             96.324 |

## 5.2.4 The neighbourhood graph

The MRF smoother needs a neighbourhood graph, which is a modelling
choice.
[`adjacency_sensitivity()`](https://brassbe1982.github.io/RegionSPC/reference/adjacency_sensitivity.md)
refits the spatial model with several graphs and compares the regional
effects.

``` r

set.seed(6)
sim <- mplpms_simulate(n = 1500, n_regions = 12, ncol = 4)
adjacency_sensitivity(sim$data, types = c("rook", "queen", "knn"),
                      reference = "rook", geometry = sim$geometry,
                      covariates = c("year", "x1", "x2"), k = 3)$comparison
```

``` r

pre$adjacency[, c("type", "reference", "parameter", "spearman_total",
                  "max_abs_diff")]
#>    type reference parameter spearman_total max_abs_diff
#> 1 queen      rook       mu1       0.993007  0.005583457
#> 2 queen      rook       mu2       0.993007  0.010308720
#> 3   knn      rook       mu1       1.000000  0.012790291
#> 4   knn      rook       mu2       0.986014  0.015299702
```

On the WAEMU data the regional totals are essentially invariant to the
graph, including the scrambled legacy graph (finding A9):

``` r

knitr::kable(waemu$adjacency[, c("type", "parameter", "spearman_total",
                                 "spearman_region", "max_abs_diff")],
             digits = 3)
```

| type           | parameter | spearman_total | spearman_region | max_abs_diff |
|:---------------|:----------|---------------:|----------------:|-------------:|
| rook           | mu1       |          1.000 |           1.000 |        0.000 |
| rook           | mu2       |          1.000 |           1.000 |        0.000 |
| within_country | mu1       |          1.000 |           0.916 |        0.025 |
| within_country | mu2       |          1.000 |           1.000 |        0.019 |
| distance       | mu1       |          0.999 |           0.907 |        0.044 |
| distance       | mu2       |          1.000 |           0.854 |        0.065 |
| knn            | mu1       |          1.000 |           0.958 |        0.024 |
| knn            | mu2       |          1.000 |           1.000 |        0.042 |
| legacy         | mu1       |          0.999 |           0.768 |        0.068 |
| legacy         | mu2       |          0.999 |           0.685 |        0.124 |

## 5.2.5 Reference values and run lengths

The rules S2 and S3 compare indices with an economic reference (the bloc
mean, the previous value), so their false-alarm rate is undefined.
RegionSPC adds calibrated flags with design-based standard errors,
funnel limits, and Shewhart, EWMA and CUSUM limits for series of three
or more profiles, with their average run lengths.

``` r

tab <- spc_indices(p, indices = c("fgt0", "watts"))
sig <- spc_signals(tab, calibrated = TRUE, fdr = TRUE)
s <- as.data.frame(sig)
table(rule = s$S2_2021, calibrated = s$S2cal_2021)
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

series <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
                     year = rep(c(2018, 2021, 2024, 2027), 3),
                     value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30,
                               0.30, 0.50, 0.49, 0.50, 0.51), se = 0.01)
spc_limits_sequential(series, method = "cusum",
                      baseline_profiles = c(2018, 2021))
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
spc_arl(method = "cusum", shift = c(0, 1), nsim = 200, seed = 1)
#>   shift     arl        se       sdrl   mrl censored
#> 1     0 899.165 55.653642 787.061348 704.5        0
#> 2     1  10.410  0.403078   5.700383   9.0        0
```

On the WAEMU data, the number of regions flagged by each rule and by its
calibrated version:

``` r

knitr::kable(waemu$flags)
```

| index | S2_2021_rule | S2_2021_calibrated | S3_rule | S3_calibrated | priority3_rule | priority3_calibrated |
|:---|---:|---:|---:|---:|---:|---:|
| atkinson | 43 | 12 | 19 | 0 | 0 | 0 |
| fgt0 | 64 | 29 | 44 | 5 | 30 | 4 |
| fgt1 | 52 | 27 | 35 | 7 | 24 | 4 |
| fgt2 | 48 | 22 | 38 | 6 | 25 | 3 |
| gini | 45 | 15 | 20 | 0 | 0 | 0 |
| sen | 53 | 27 | 38 | 7 | 25 | 4 |
| watts | 49 | 26 | 36 | 6 | 23 | 3 |

### Monte Carlo summary

The Monte Carlo study in `inst/montecarlo/` simulates a 103-region bloc
in which no region is out of control, then shifts ten regions. Per rule:
the false-alarm rate (share of in-control regions flagged per profile),
the in-control average run length and the power against a fall of 0.2
log points in mean consumption.

``` r

mc <- utils::read.csv(system.file("montecarlo", "results",
                                  "mc_signals_headline.csv",
                                  package = "RegionSPC"),
                      check.names = FALSE)
knitr::kable(mc[mc$index == "fgt0",
                c("rule", "far", "arl0", "power_t1_mean_-0.2")],
             digits = 3, row.names = FALSE)
```

| rule      |   far |      arl0 | power_t1_mean\_-0.2 |
|:----------|------:|----------:|--------------------:|
| S2        | 0.488 |     2.049 |               1.000 |
| S3        | 0.501 |     1.718 |               0.994 |
| S2&S3     | 0.369 |     2.370 |               0.993 |
| S2p       | 0.036 |    27.664 |               0.930 |
| S3p       | 0.051 |    18.673 |               0.810 |
| S2\*      | 0.000 |  9298.810 |               0.529 |
| S3\*      | 0.001 |  1956.460 |               0.365 |
| S2*&S3*   | 0.000 | 29758.800 |               0.300 |
| funnel95  | 0.018 |    55.150 |               0.876 |
| funnel998 | 0.001 |  1791.370 |               0.477 |
| shewhart  | 0.001 |   905.817 |               0.449 |
| ewma      | 0.004 |   324.378 |               0.092 |
| cusum     | 0.003 |   438.487 |               0.024 |

Rules S2 and S3 flag about half of the in-control regions; the
calibrated rules (S2\*, S3\*, the 99.8% funnel and the Shewhart chart)
keep the false-alarm rate small while still detecting shifts of 0.2 to
0.3 log points. The index study checks the design-based intervals:

``` r

mi <- utils::read.csv(system.file("montecarlo", "results",
                                  "mc_indices.csv", package = "RegionSPC"))
knitr::kable(mi[mi$icc == 0.2 & mi$index %in% c("gini", "fgt0", "watts"),
                c("index", "n", "bias", "se_ratio", "coverage")],
             digits = 3, row.names = FALSE)
```

| index |   n |   bias | se_ratio | coverage |
|:------|----:|-------:|---------:|---------:|
| gini  | 120 | -0.007 |    0.881 |    0.894 |
| gini  | 240 | -0.003 |    0.926 |    0.911 |
| gini  | 480 | -0.002 |    0.963 |    0.925 |
| gini  | 960 | -0.001 |    0.964 |    0.932 |
| watts | 120 |  0.000 |    0.907 |    0.886 |
| watts | 240 |  0.000 |    0.948 |    0.905 |
| watts | 480 |  0.000 |    0.966 |    0.925 |
| watts | 960 |  0.000 |    0.985 |    0.938 |
| fgt0  | 120 |  0.000 |    0.959 |    0.931 |
| fgt0  | 240 |  0.000 |    0.989 |    0.933 |
| fgt0  | 480 |  0.001 |    0.970 |    0.940 |
| fgt0  | 960 |  0.000 |    1.000 |    0.946 |

and the Phase II study the copula regression (coverage of model-based
intervals; 50 replications):

``` r

mm <- utils::read.csv(system.file("montecarlo", "results",
                                  "mc_mplpms.csv", package = "RegionSPC"))
knitr::kable(mm[, c("scenario", "parameter", "true", "bias", "coverage")],
             digits = 3, row.names = FALSE)
```

| scenario      | parameter               |   true |   bias | coverage |
|:--------------|:------------------------|-------:|-------:|---------:|
| A_covariates  | mu1:(Intercept)         | 13.000 |  0.001 |     0.90 |
| A_covariates  | mu1:as.factor(year)2021 |  0.100 |  0.002 |     0.76 |
| A_covariates  | mu1:x1                  |  0.200 |  0.001 |     0.90 |
| A_covariates  | mu1:x2yes               |  0.300 |  0.001 |     0.84 |
| A_covariates  | mu2:(Intercept)         | 12.500 |  0.004 |     0.90 |
| A_covariates  | mu2:as.factor(year)2021 |  0.100 |  0.001 |     0.86 |
| A_covariates  | mu2:x1                  |  0.100 |  0.000 |     0.92 |
| A_covariates  | mu2:x2yes               |  0.400 | -0.005 |     0.86 |
| A_covariates  | sigma1                  |  0.500 | -0.004 |       NA |
| A_covariates  | sigma2                  |  0.600 | -0.003 |       NA |
| A_covariates  | tau                     |  0.350 |  0.000 |     0.80 |
| B_bloc_design | mu1:(Intercept)         | 12.200 | -0.007 |     0.78 |
| B_bloc_design | mu1:as.factor(year)2021 |  0.059 |  0.000 |     0.76 |
| B_bloc_design | mu1:urban               |  0.300 |  0.009 |     0.64 |
| B_bloc_design | mu2:(Intercept)         | 11.900 | -0.007 |     0.76 |
| B_bloc_design | mu2:as.factor(year)2021 |  0.059 |  0.002 |     0.76 |
| B_bloc_design | mu2:urban               |  0.300 |  0.007 |     0.78 |
| B_bloc_design | sigma1                  |  0.550 | -0.006 |       NA |
| B_bloc_design | sigma2                  |  0.650 | -0.008 |       NA |
| B_bloc_design | tau                     |  0.350 |  0.000 |     0.88 |

## 5.2.6 Survey design and the welfare measure

The published model ignores the clustering and stratification of the
survey.
[`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)
refits the Phase II model on cluster bootstrap samples drawn within
strata and reports the design effects of the coefficients and of the
dependence.

``` r

set.seed(7)
sim <- mplpms_simulate(n = 1200, n_regions = 6, ncol = 3)
d <- sim$data
d$cluster <- paste(d$region_id, sample(1:8, nrow(d), TRUE))
d$strata <- d$region_id
f <- mplpms_formula(d, mean_covariates = "x1",
                    disp_covariates = character(), country_re = FALSE,
                    region_smooth = "re")
design_bootstrap(d, formula = f, B = 8, cores = 1, recode = "none")$summary
```

``` r

pre$design
#>     equation coefficients median_deft median_deff   min_deff max_deff
#> 1        mu1            2   0.9615054   1.4915521 0.04346054 2.939644
#> 2        mu2            2   0.8200485   0.7346029 0.32581605 1.143390
#> 3     sigma1            1   1.2322054   1.5183301 1.51833015 1.518330
#> 4     sigma2            1   1.1414386   1.3028822 1.30288219 1.302882
#> 5      theta            1   1.8151208   3.2946634 3.29466339 3.294663
#> 6 dependence            1   1.8978762   3.6019342 3.60193425 3.601934
```

On a WAEMU subsample of 10,024 households (841 clusters, B = 50) the
median design effects are between 2.3 and 4.3, so model-based intervals
are about 1.5 to 2 times too narrow:

``` r

knitr::kable(waemu$design[, c("equation", "median_deft", "median_deff")],
             digits = 2)
```

| equation   | median_deft | median_deff |
|:-----------|------------:|------------:|
| mu1        |        1.80 |        3.24 |
| mu2        |        2.05 |        4.19 |
| sigma1     |        1.70 |        2.96 |
| sigma2     |        2.06 |        4.27 |
| theta      |        1.65 |        2.73 |
| dependence |        1.53 |        2.34 |

The welfare measure is set by
[`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md):
nominal or real (`pcexp`) consumption, per capita or per adult
equivalent, with spatial and temporal deflators.

``` r

q <- welfare_measure(p, name = "nominal_pc")          # the paper's measure
q <- welfare_measure(q, concept = "pcexp", name = "real_pc")
q <- welfare_measure(q, deflate = "both", name = "nominal_deflated")
summary(q[, c("nominal_pc", "real_pc", "nominal_deflated")])
#>    nominal_pc         real_pc        nominal_deflated 
#>  Min.   :  32976   Min.   :  34220   Min.   :  34220  
#>  1st Qu.: 334870   1st Qu.: 333731   1st Qu.: 333731  
#>  Median : 530811   Median : 534541   Median : 534541  
#>  Mean   : 659828   Mean   : 660390   Mean   : 660390  
#>  3rd Qu.: 829947   3rd Qu.: 819042   3rd Qu.: 819042  
#>  Max.   :5607392   Max.   :5666652   Max.   :5666652
```

## 5.3 Region-level tests of the Phase I–Phase II readings

Table 8 of the article reads Phase I signals jointly with Phase II
parameters.
[`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
builds that table region by region,
[`dfl_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/dfl_decompose.md)
splits an index change into a composition and a within part, and
[`dependence_shift()`](https://brassbe1982.github.io/RegionSPC/reference/dependence_shift.md)
tests whether the dependence between food and non-food spending rose
more where poverty rose.

``` r

p$urban <- factor(p$milieu == 1)
dfl_decompose(p, covariates = c("urban", "hhsize", "hage"),
              index = "fgt0", by = "country")
#>   group index year0 year1        i0        i1 counterfactual      change
#> 1   BFA  fgt0  2018  2021 0.1749905 0.1499326      0.1354095 -0.02505789
#> 2   CIV  fgt0  2018  2021 0.2414298 0.2188737      0.2087011 -0.02255612
#> 3   TGO  fgt0  2018  2021 0.1634568 0.1999889      0.1974251  0.03653210
#>   composition      within composition_share
#> 1 0.014523099 -0.03958099       -0.57958188
#> 2 0.010172642 -0.03272876       -0.45099248
#> 3 0.002563813  0.03396829        0.07017972
```

``` r

set.seed(4)
sim <- mplpms_simulate(n = 1500, n_regions = 6, ncol = 3)
dependence_shift(sim$data, mean_covariates = c("year", "x1"),
                 disp_covariates = "year", region_smooth = "re",
                 recode = "none")$regions
```

``` r

pre$shift[, c("region_id", "tau_2018", "tau_2021", "dtau", "p_value")]
#>   region_id  tau_2018  tau_2021          dtau   p_value
#> 1         4 0.3944895 0.4316352  0.0371456828 0.3386667
#> 2         1 0.4011836 0.4235706  0.0223869531 0.5771093
#> 3         2 0.3971055 0.4027509  0.0056454209 0.8892893
#> 4         6 0.4221686 0.4215958 -0.0005728604 0.9886065
#> 5         3 0.4223582 0.4193705 -0.0029876647 0.9410453
#> 6         5 0.4134503 0.3758664 -0.0375839509 0.3304580
```

On the WAEMU data there is no association between the change in
dependence and the change in poverty across the 103 regions:

``` r

knitr::kable(waemu$shift[waemu$shift$index == "watts",
                         c("test", "estimate", "p_value")],
             digits = 3, row.names = FALSE)
```

| test                                 | estimate | p_value |
|:-------------------------------------|---------:|--------:|
| spearman(dtau, poverty change)       |    0.020 |   0.844 |
| WLS slope of deta on poverty change  |   -0.040 |   0.920 |
| Welch: dtau, S3 regions minus others |    0.004 |   0.885 |
| spearman(dtau, poverty growth rate)  |    0.009 |   0.932 |
