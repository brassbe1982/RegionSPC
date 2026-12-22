# Monitoring another regional bloc

Nothing in RegionSPC is specific to WAEMU except the built-in bloc
specification,
[`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md),
and its bundled region layer. This vignette sets up a fictitious bloc,
the *Lake Union*, with three countries and fifteen regions, and runs the
monitoring workflow on it. It then sketches the same steps for a real
bloc such as ECOWAS or CEMAC.

``` r

library(RegionSPC)
```

## 1. Households and geometry

[`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md)
draws a synthetic bloc with a survey design (enumeration areas within
regions), a known truth and, here, two regions whose mean consumption
falls by 0.4 log points between the two profiles. Its truth holds a
square-grid region layer, which stands in for your own boundaries.

``` r

sim <- simulate_bloc(n_countries = 3, regions_per_country = 5,
                     ea_per_region = 8, hh_per_ea = 10,
                     shifts = data.frame(region_id = c(4, 12), type = "mean",
                                         size = -0.4),
                     population_seed = 3, seed = 4, n_truth = 40)
tr <- attr(sim, "truth")
head(sim[, c("country", "region", "region_id", "year", "hhweight", "dali",
             "dnal", "hhsize", "zref")])
#>   country   region region_id year hhweight      dali      dnal hhsize     zref
#> 1     C01 Region 1         1 2018 469.6529 2192836.0  457905.2      5 236136.8
#> 2     C01 Region 1         1 2018 469.6529 3535497.3 4170250.9      9 236136.8
#> 3     C01 Region 1         1 2018 469.6529 1263506.3  487033.5      4 236136.8
#> 4     C01 Region 1         1 2018 469.6529 1208695.1  445164.4      5 236136.8
#> 5     C01 Region 1         1 2018 469.6529 1224475.6 1062968.1      6 236136.8
#> 6     C01 Region 1         1 2018 469.6529  345050.7  999489.9      4 236136.8
geo <- tr$geometry
geo
#> Simple feature collection with 15 features and 3 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 0 ymin: 0 xmax: 4 ymax: 4
#> CRS:           NA
#> First 10 features:
#>    region_id    region country                       geometry
#> 1          1  Region 1     C01 POLYGON ((0 0, 1 0, 1 1, 0 ...
#> 2          2  Region 2     C01 POLYGON ((1 0, 2 0, 2 1, 1 ...
#> 3          3  Region 3     C01 POLYGON ((2 0, 3 0, 3 1, 2 ...
#> 4          4  Region 4     C01 POLYGON ((3 0, 4 0, 4 1, 3 ...
#> 5          5  Region 5     C01 POLYGON ((0 1, 1 1, 1 2, 0 ...
#> 6          6  Region 6     C02 POLYGON ((1 1, 2 1, 2 2, 1 ...
#> 7          7  Region 7     C02 POLYGON ((2 1, 3 1, 3 2, 2 ...
#> 8          8  Region 8     C02 POLYGON ((3 1, 4 1, 4 2, 3 ...
#> 9          9  Region 9     C02 POLYGON ((0 2, 1 2, 1 3, 0 ...
#> 10        10 Region 10     C02 POLYGON ((1 2, 2 2, 2 3, 1 ...
```

With real data the geometry is any `sf` polygon layer with the columns
`country`, `region` and `region_id`, for example a geoBoundaries ADM1
download read with
[`sf::st_read()`](https://r-spatial.github.io/sf/reference/st_read.html).

## 2. The bloc specification

A
[`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
lists the countries (with the administrative level of their monitoring
regions), the region crosswalk (survey region codes to monitoring
regions, which is where merges such as Ménaka into Gao are declared) and
the poverty lines by country and year.

``` r

r <- tr$regions
spec <- bloc_spec(
  name = "Lake Union",
  countries = data.frame(country = unique(r$country),
                         name = c("Northland", "Midland", "Southland"),
                         admin_level = 1),
  regions = data.frame(country = r$country, code = r$region_id,
                       region = r$region, region_id = r$region_id),
  poverty_lines = tr$poverty_lines,
  currency = "LUD")
spec
#> <bloc_spec> Lake Union: 3 countries, 15 monitoring regions, currency
#>     LUD
#>   poverty lines for year(s): 2018, 2021
#>   regions per country: C01=5 C02=5 C03=5
```

Specifications are plain lists and can be kept as YAML files:

``` r

f <- file.path(tempdir(), "lake_union.yaml")
write_bloc_spec(spec, f)
identical(read_bloc_spec(f)$poverty_lines, spec$poverty_lines)
#> [1] TRUE
```

## 3. The profile

[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
maps the columns of any household table onto the profile layout. The
simulated table uses the column names of the EHCVM welfare files
(`hhweight`, `grappe`, `dali`, `dnal`, `zref`), which are the defaults;
with your own data you name the columns.

``` r

p <- as_profile(sim, region_id = "region_id", strata = "strata")
p[1:3, c("country", "region", "region_id", "year", "weight", "cluster",
         "strata", "food", "nonfood")]
#>   country   region region_id year   weight    cluster              strata
#> 1     C01 Region 1         1 2018 469.6529 C01:2018:1 C01:2018:Region 1:1
#> 2     C01 Region 1         1 2018 469.6529 C01:2018:1 C01:2018:Region 1:1
#> 3     C01 Region 1         1 2018 469.6529 C01:2018:1 C01:2018:Region 1:1
#>      food   nonfood
#> 1 2192836  457905.2
#> 2 3535497 4170250.9
#> 3 1263506  487033.5
```

## 4. Monitoring

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)
takes the specification, the profile and the geometry.

``` r

b <- run_monitoring(spec, p, geometry = geo,
                    steps = c("indices", "signals", "register", "anova"),
                    indices = c("gini", "watts", "fgt0", "fgt1"))
b
#> <spc_bundle> Lake Union, corrected mode, profiles 2018 and 2021
#>   units: 15 regions in 3 countries
#>   households: 2,400
#>   steps: indices, signals, register, anova
#>   indices: gini, watts, fgt0, fgt1
#>   register: 13 regions (top 5 per chart), 5 with priority 3
#>   calibrated register: 1 region
#>   created 2026-12-22 05:15:32 UTC (RegionSPC 0.1.0)
b$register$rule
#> <spc_register> 13 regions flagged (top 5 per chart)
#>  country region    priority
#>  C01     Region 4  3
#>     signals: S3: Gini, Watts, FGT(0) headcount, FGT(1) poverty gap; S2
#>         2021: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  C03     Region 12 3
#>     signals: S3: Gini, Watts, FGT(0) headcount, FGT(1) poverty gap; S2
#>         2021: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  C02     Region 6  3
#>     signals: S2 2018: Gini, Watts, FGT(0) headcount, FGT(1) poverty
#>         gap; S2 2021: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  C01     Region 1  3
#>     signals: S2 2021: Gini, Watts, FGT(0) headcount, FGT(1) poverty
#>         gap; S3: Watts, FGT(0) headcount, FGT(1) poverty gap
#>  C02     Region 8  3
#>     signals: S2 2021: Watts, FGT(0) headcount, FGT(1) poverty gap; S3:
#>         Watts, FGT(0) headcount, FGT(1) poverty gap
#>  C01     Region 5  2
#>     signals: S2 2018: Gini, Watts, FGT(0) headcount, FGT(1) poverty
#>         gap; S2 2021: Gini
#>  C02     Region 10 2
#>     signals: S2 2021: Gini; S3: Gini, Watts; S2 2018: FGT(0) headcount
#>  C03     Region 14 2
#>     signals: S2 2021: Gini; S3: Gini; S2 2018: Watts
#>  C01     Region 3  2
#>     signals: S3: Gini, FGT(0) headcount, FGT(1) poverty gap
#>  C02     Region 9  2
#>     signals: S2 2018: FGT(0) headcount, FGT(1) poverty gap
#>  C03     Region 11 1
#>     signals: S2 2018: Gini, Watts, FGT(0) headcount, FGT(1) poverty
#>         gap; S2 2021: Gini
#>  C01     Region 2  1
#>     signals: S2 2018: Gini
#>  C03     Region 15 1
#>     signals: S2 2018: Gini
plot(b, "map", index = "fgt0", profile = "change")
```

![](new-bloc_files/figure-html/run-1.png)

The two regions with a simulated fall in consumption are known:

``` r

tr$shifted
#> [1]  4 12
```

## 5. Phase II adjacency

The Markov random field smoother of the Phase II model needs a neighbour
structure for the regions.
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)
builds it from the geometry (queen or rook contiguity, contiguity within
countries, a distance band or k nearest neighbours), and
[`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)
links any region without a neighbour (an island) to its nearest region.

``` r

a <- mplpms_adjacency(geo, type = "queen")
a
#> <spc_adjacency> type 'queen': 15 regions, 39 links, mean 5.2
#>     neighbours
#>   mgcv xt element: nb
```

Pass it to `mplpms_formula(profile, xt = a)` or
`mplpms(profile, adjacency = a)`; see
[`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md).

## 6. A real bloc: ECOWAS or CEMAC as a sketch

For a real bloc the steps are the same; only the inputs change. A sketch
for the six CEMAC countries, with harmonised household surveys and an
ADM1 boundary layer supplied by the user:

``` r

library(sf)
regions <- read.csv("cemac_regions.csv")      # country, code, region, region_id
lines   <- read.csv("cemac_poverty_lines.csv")  # country, year, poverty_line
spec <- bloc_spec(
  name = "CEMAC",
  countries = data.frame(country = c("CMR", "CAF", "TCD", "COG", "GNQ", "GAB"),
                         name = c("Cameroon", "Central African Republic",
                                  "Chad", "Congo", "Equatorial Guinea",
                                  "Gabon"),
                         admin_level = 1),
  regions = regions, poverty_lines = lines, currency = "XAF")

geo <- st_read("cemac_adm1.gpkg")             # e.g. geoBoundaries ADM1
geo <- bloc_geometry(spec, regions = geo, region_col = "shapeName")

hh <- read.csv("cemac_households.csv")
p  <- as_profile(hh, country = "iso3", region = "adm1_name",
                 year = "survey_year", weight = "hh_weight",
                 cluster = "psu", strata = "stratum", hhsize = "hh_size",
                 poverty_line = "zline", food = "food_exp",
                 nonfood = "nonfood_exp", bloc = "CEMAC")
b <- run_monitoring(spec, p, geometry = geo)
render_report(b, "bloc", lang = "fr", format = "docx")
```

Points to check for a new bloc:

- poverty lines: one per country and year, in the currency and welfare
  concept of the consumption aggregate (nominal or real per capita, see
  [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md));
- the survey design: cluster and stratum identifiers, so that the
  standard errors and calibrated signals are design based;
- the region crosswalk: every survey region must map to exactly one
  monitoring region, and the names of the geometry must match it
  ([`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  checks this);
- the licence of the boundary layer, if you redistribute it.
