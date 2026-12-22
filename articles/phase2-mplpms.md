# Phase II: the multi-parameter copula model (MPLPMS)

Phase II of the framework models food and non-food consumption of each
household jointly, with a bivariate copula regression (the
multi-parameter location, scale and dependence model, MPLPMS) fitted by
the ‘GJRM’ package. Five parameters are monitored, each with its own
regression equation:

- `mu1`, `mu2`: the location of log food and log non-food consumption;
- `sigma1`, `sigma2`: their scale;
- `theta`: the copula dependence parameter, reported as Kendall’s tau.

Each equation can have a Markov random field (MRF) smoother over the
regions and a country random effect, so every monitored parameter gets a
regional map.

Copula fits are not run when this vignette is built. The code is shown
as it was run, on simulated data, and its results are read from a small
file written by `data-raw/vignette_precompute.R`.

``` r

library(RegionSPC)
pre <- readRDS("precomputed/phase2.rds")
```

## 1. The formula builder

[`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)
builds the five equations. Without arguments it gives the specification
of Table 6 of the article for the EHCVM covariates; with a profile it
drops covariates that are absent or constant and, by default, uses the
queen adjacency of the bundled WAEMU layer, restricted to the regions
present in the profile.

``` r

mplpms_formula()
#> <mplpms_formula> five equations; region smoother 'mrf' (xt: nb for 103
#>     regions)
#>   mu1    food ~ as.factor(year) + as.factor(wave) + Residency +
#>          s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) +
#>          hgender2 + s(hage) + hmstat4 + hreligion2 + heduc2 +
#>          LiteracyStat + hdiploma2 + hhandig2 + hSectEconAct +
#>          hOccupStat7D3 + hOccupStat12M + hhsize
#>   mu2    nonfood ~ as.factor(year) + as.factor(wave) + Residency +
#>          s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) +
#>          hgender2 + s(hage) + hmstat4 + hreligion2 + heduc2 +
#>          LiteracyStat + hdiploma2 + hhandig2 + hSectEconAct +
#>          hOccupStat7D3 + hOccupStat12M + hhsize
#>   sigma1 ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
#>   sigma2 ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
#>   theta  ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
```

For simulated data, a reduced specification with a country random effect
and the simulator’s own adjacency:

``` r

set.seed(2025)
sim <- mplpms_simulate(n = 1500, n_regions = 9, ncol = 3, tau = 0.35)
f <- mplpms_formula(sim$data, mean_covariates = c("year", "x1", "x2"),
                    disp_covariates = "year", country_re = TRUE,
                    xt = sim$adjacency)
f
```

    #> <mplpms_formula> five equations; region smoother 'mrf' (xt: nb for 9 regions)
    #>   mu1    food ~ as.factor(year) + s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) + x1 + x2 
    #>   mu2    nonfood ~ as.factor(year) + s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) + x1 + x2 
    #>   sigma1 ~as.factor(year) + s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) 
    #>   sigma2 ~as.factor(year) + s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) 
    #>   theta  ~as.factor(year) + s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt)

The neighbour structure can be any `spc_adjacency` object
([`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md),
[`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)),
an mgcv `xt` list or a named neighbour list.
[`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)
links regions without a neighbour (islands) to their nearest region.

## 2. Fitting

``` r

fit <- mplpms(sim$data, formula = f)
fit
```

    #> <mplpms> N copula, margins LN/LN; n = 1,500; weights normalised
    #>   recodes: none  adjacency xt: nb 
    #>   AIC 82,007.82  BIC 82,165.08
    #>   sigma1 0.4845  sigma2 0.6046  theta 0.5351  tau 0.3595
    #>   regular fit; 0.35 min

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
checks the fit with
[`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md):
a positive-definite Hessian, a small gradient, and a dependence away
from the boundary of what the copula family can represent.
`multistart > 1` refits from several starting points and keeps the best
regular fit. The simulated truth is tau = 0.35, sigma = (0.5, 0.6).

## 3. Survey weights: normalised by default (finding A6)

The EHCVM expansion weights sum to the number of households in the
population (about 21 million in 2018), with a mean of about 375. Passed
to `gjrm()` as they are, they act as frequency weights: the likelihood
counts every household about 375 times, so

- the AIC and BIC are inflated about 375-fold, and
- the standard errors shrink by about the square root of 375,
  i.e. 19-fold.

Point estimates do not depend on the scale of the weights.
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
therefore divides the weights by their mean (`weights = "normalised"`,
the default), so that they sum to the sample size. `weights = "raw"`
reproduces the published fit and gives a warning outside
`legacy = TRUE`. Even normalised weights leave the survey design out of
the intervals; see
[`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)
in
[`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md).

## 4. The comparison table

[`mplpms_table()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_table.md)
gives one row of the Table 7 analogue per fit, and
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)
fits a grid of copulas (and margins) and ranks them: regular fits first,
by AIC.

``` r

cmp <- mplpms_compare(sim$data, copulas = c("N", "C0", "F"), formula = f,
                      n.sim = 100, keep_fits = FALSE)
cmp$table
```

    #>   copula      AIC delta_AIC       tau tau_lower tau_upper regular rank
    #> 1      N 82007.82   0.00000 0.3595386 0.3305112 0.3892230    TRUE    1
    #> 2      F 82064.87  57.04738 0.3525344 0.3254536 0.3719863    TRUE    2
    #> 3     C0 82151.93 144.11615 0.2799226 0.2572731 0.3119569    TRUE    3

Sigma, theta and tau vary by household, and the table reports one
interval for each. `interval = "mean"` (default) gives the posterior
interval of the household average; `interval = "gjrm_summary"`
reproduces what GJRM’s
[`summary()`](https://rdrr.io/r/base/summary.html) prints (and hence the
published Table 7): the household-level intervals averaged over
households, which is wider when the parameter varies with covariates.

``` r

mplpms_table(list(gauss = fit), n.sim = 200)
mplpms_table(list(gauss = fit), n.sim = 200, interval = "gjrm_summary")
```

    #>       interval    sigma1 sigma1_lower sigma1_upper       tau tau_lower
    #> 1         mean 0.4844934    0.4697978    0.5042380 0.3595272 0.3324061
    #> 2 gjrm_summary 0.4844934    0.4616458    0.5113688 0.3595272 0.3110597
    #>   tau_upper
    #> 1 0.3891292
    #> 2 0.4099834

## 5. Regional results

[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)
extracts the regional results of a fit:

- `effects`: the raw MRF effect of each region in each equation;
- `totals`: the regional total (country effect + MRF effect) and the
  within-country contrast (the MRF effect relative to the mean of the
  country’s regions), with standard errors from the joint posterior;
- `parameters`: the survey-weighted regional averages of the fitted
  parameters (sigma, theta, tau);
- `percent`: the mean-equation coefficients as percentage effects, 100
  (exp(b) - 1); the intercepts are log levels, not contrasts, so their
  percentages are `NA`.

With normalised weights the split between the country random effect and
the MRF is only weakly identified: the two terms trade off, and the raw
MRF effect alone can move a lot between specifications. The total and
the within-country contrast are identified, so maps of spatial effects
show the total by default.

``` r

reg <- mplpms_regional(fit, geometry = sim$geometry)
```

``` r

reg <- pre$regional
reg
#> <mplpms_regional> 9 regions
#>   effects for mu1, mu2, sigma1, sigma2, theta
#>   regional tau: 0.339 to 0.372
#>   regional sigma1: 0.481 to 0.488; sigma2: 0.604 to 0.605
#>   percent effects: intercepts are NA (not a percentage effect)
head(reg$totals[reg$totals$parameter == "mu1",
                c("region_id", "country", "total", "total_se", "within",
                  "within_se")])
#>   region_id country        total   total_se      within  within_se
#> 1         1     AAA  0.236862170 0.03204891  0.15696101 0.02811340
#> 2         2     BBB  0.229796456 0.03316095  0.26749333 0.03203873
#> 3         3     BBB -0.005850856 0.03490732  0.03184601 0.03302947
#> 4         4     AAA  0.095053990 0.03144853  0.01515283 0.02717052
#> 5         5     BBB  0.080835219 0.03408251  0.11853209 0.03261596
#> 6         6     BBB -0.141830778 0.03246412 -0.10413391 0.03115667
reg$percent[, c("parameter", "term", "percent", "percent_lower",
                "percent_upper")]
#>   parameter                term   percent percent_lower percent_upper
#> 1       mu1         (Intercept)        NA            NA            NA
#> 2       mu1 as.factor(year)2021  8.115818      2.878015      13.62029
#> 3       mu1                  x1 20.165076     17.370147      23.02656
#> 4       mu1               x2yes 37.756786     31.007664      44.85360
#> 5       mu2         (Intercept)        NA            NA            NA
#> 6       mu2 as.factor(year)2021 10.035358      3.451633      17.03807
#> 7       mu2                  x1  7.869837      4.741786      11.09131
#> 8       mu2               x2yes 51.189384     41.978648      60.99766
```

The simulated regional fields are recovered by the totals:

``` r

t1 <- reg$totals[reg$totals$parameter == "mu1", ]
tr <- pre$truth$effects
cor(t1$total, tr$mu1[match(t1$region_id, tr$region_id)])
#> [1] 0.9721896
```

``` r

plot_mplpms_map(reg, "effect_mu1")                     # regional total
```

![](phase2-mplpms_files/figure-html/maps-1.png)

``` r

plot_mplpms_map(reg, "effect_mu1", effect = "within")  # within country
```

![](phase2-mplpms_files/figure-html/maps-2.png)

``` r

plot_mplpms_map(reg, "tau")
```

![](phase2-mplpms_files/figure-html/maps-3.png)

`effect = "mrf"` maps the raw MRF term.
[`mplpms_smooths()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_smooths.md)
returns the age smooth and the country effects (Figure 21 of the
article).

## 6. Joint probabilities

[`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)
gives, for each household, the probability that both food and non-food
consumption fall below thresholds (the bloc means, as in the article,
each country’s poverty line split by its food share, or your own), under
the fitted copula and under independence, and averages them by region,
country or year.

``` r

pr <- mplpms_probs(fit, "bloc_mean")
pr_pl <- mplpms_probs(fit, "poverty_line", by = "country")
```

``` r

pre$probs
#> <mplpms_probs> thresholds 'bloc_mean' (household rows not stored)
#>   mean joint probability over groups 48.12% vs 41.36% under
#>       independence (weighted by group size)
#>   9 groups; joint/independence ratio 1.07 to 1.37
pre$probs_pl$regional
#>   country   n  p_joint  p_indep       p1       p2    ratio
#> 1     AAA 521 30.20287 25.71099 38.12798 41.63590 1.174707
#> 2     BBB 979 41.45312 37.04870 50.66669 52.21768 1.118882
plot_mplpms_map(pre$probs, "ratio", geometry = pre$sim_geometry)
```

![](phase2-mplpms_files/figure-html/probs-out-1.png)

Extracts and stored bundles keep only these regional averages; printing
them summarises the groups.

## 7. Runtime

Fit time grows quickly with the number of households and regions. The
simulated fit above (1,500 households, 9 regions) took 21 seconds. On
the full WAEMU data (119,189 households, 103 regions):

- the legacy fit (raw weights) takes about 20 minutes;
- corrected fits with normalised weights take two to five hours each
  (Gaussian about 2.5 hours, Joe about 4.6 hours on one core), because
  the smoothing-parameter loop iterates many more times.

Practical options:

- [`fit_cache()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
  stores a fit and reads it back on later runs;
- `mplpms_compare(..., parallel = )` fits several copulas at once, and
  `cache_dir` keeps each fit;
- [`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)
  draws a stratified cluster subsample (whole enumeration areas) on
  which exploratory fits stay short;
- `iterlimsp` (passed to
  [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html)) caps the
  smoothing-parameter iterations;
- `run_monitoring(mplpms_fit = )` takes a stored fit or extract, so
  reports and the Shiny app never refit.
