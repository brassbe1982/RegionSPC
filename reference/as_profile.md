# Household profile: the generic schema of RegionSPC

`as_profile()` turns any household-level data frame into an
`spc_profile`, the schema used by every analysis function of the package
whatever the bloc. The arguments name the source columns; the profile
uses the standard names below.

## Usage

``` r
as_profile(
  data,
  country = "country",
  region = "region",
  year = "year",
  weight = "hhweight",
  cluster = "grappe",
  hhsize = "hhsize",
  poverty_line = "zref",
  food = "dali",
  nonfood = "dnal",
  total = "dtot",
  wave = "vague",
  strata = NULL,
  milieu = "milieu",
  region_id = NULL,
  pcexp = "pcexp",
  eqadu1 = "eqadu1",
  eqadu2 = "eqadu2",
  def_spa = "def_spa",
  def_temp = "def_temp",
  nest_cluster = TRUE,
  keep = TRUE,
  bloc = NA_character_
)
```

## Arguments

- data:

  A data frame with one row per household.

- country, region, year, weight, cluster, hhsize, poverty_line:

  Names of the required source columns.

- food, nonfood, total:

  Names of the consumption columns. `total` may be `NULL`, in which case
  it is `food + nonfood`.

- wave, strata, milieu, region_id:

  Names of optional source columns (`NULL` if absent).

- pcexp, eqadu1, eqadu2, def_spa, def_temp:

  Names of optional columns; a name that is not in `data` is ignored.

- nest_cluster:

  If `TRUE` (default) cluster identifiers are prefixed by country and
  year so that they are unique across surveys.

- keep:

  Keep the other columns of `data` as covariates.

- bloc:

  Optional bloc name stored as an attribute.

## Value

A data frame of class `c("spc_profile", "data.frame")`.

## Details

|  |  |
|----|----|
| Profile column | Meaning |
| `country` | country code (upper case) |
| `region` | monitoring region name |
| `region_id` | integer region index (optional) |
| `year` | survey year (the monitoring period) |
| `wave` | data-collection wave within the survey (optional) |
| `weight` | household sampling weight |
| `cluster` | primary sampling unit, made unique within country and year |
| `strata` | sampling stratum |
| `milieu` | urban (1) / rural (2) (optional) |
| `food`, `nonfood`, `total` | annual household consumption |
| `hhsize` | household size |
| `poverty_line` | poverty line per person and year |
| `pcexp`, `eqadu1`, `eqadu2`, `def_spa`, `def_temp` | optional |

When `strata` is `NULL` the strata are built as country x year x region
x milieu (EHCVM has no stratum variable; the sample is stratified by
region and milieu within each country and survey). All other columns of
`data` are kept as covariates after the schema columns.

## See also

[`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md),
[`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md),
[`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md)

## Examples

``` r
p <- as_profile(waemu_synthetic)
p
#> <spc_profile> 2,448 households, 3 countries, 51 regions
#>   years: 2018 (n=1,224), 2021 (n=1,224)
#>   clusters: 306  strata: 173
#>   optional columns present: pcexp, eqadu1, eqadu2, def_spa, def_temp
#>   covariates (6): hhid, menage, hgender, hage, heduc, hdiploma
head(p[, 1:10])
#>   country region region_id year wave  weight      cluster milieu       strata
#> 1     BFA      1        NA 2018    2 289.816 BFA:2018:101      1 BFA:2018:1:1
#> 2     BFA      1        NA 2018    2 297.014 BFA:2018:101      1 BFA:2018:1:1
#> 3     BFA      1        NA 2018    2 269.141 BFA:2018:101      1 BFA:2018:1:1
#> 4     BFA      1        NA 2018    2 285.291 BFA:2018:101      1 BFA:2018:1:1
#> 5     BFA      1        NA 2018    2 281.177 BFA:2018:101      1 BFA:2018:1:1
#> 6     BFA      1        NA 2018    2 295.838 BFA:2018:101      1 BFA:2018:1:1
#>        food
#> 1  615289.2
#> 2 1349749.7
#> 3 5330771.5
#> 4 2021373.1
#> 5  591314.7
#> 6  450794.3
```
