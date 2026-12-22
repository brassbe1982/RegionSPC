# Bloc specification

A bloc specification holds everything that is country-specific in a
regional monitoring exercise: the member countries and the
administrative level at which each one is monitored, the crosswalk from
survey region codes to monitoring regions (including merges), the
poverty line of each country and year, the currency, optional deflators
and the settings of the legacy (published) analysis. All other functions
of the package take the specification as an argument, so a new bloc only
needs a new specification.

## Usage

``` r
bloc_spec(
  name,
  countries,
  regions,
  poverty_lines,
  currency = NA_character_,
  deflators = NULL,
  legacy = NULL,
  notes = NULL
)
```

## Arguments

- name:

  Short name of the bloc, e.g. `"WAEMU"`.

- countries:

  Data frame with columns `country` (ISO3 code), `name` and
  `admin_level` (the GADM level of the monitoring regions).

- regions:

  Data frame (the region crosswalk) with columns `country`, `code` (the
  region code used in the survey files), `region` (monitoring region
  name) and `region_id` (an integer index of the monitoring region, used
  by spatial smoothers). Several codes may map to the same region (a
  merge). Optional columns such as `admin1` and `note` are kept.

- poverty_lines:

  Data frame with columns `country`, `year` and `poverty_line` (one row
  per country and year).

- currency:

  Currency code, e.g. `"XOF"`.

- deflators:

  Optional data frame with columns `country`, `year` and `deflator`,
  used for cross-country price adjustment by
  [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md).

- legacy:

  Optional list with settings of the published analysis, e.g.
  `list(poverty_lines = data.frame(year = c(2018, 2021), poverty_line = c(194628.8, 247806)))`.

- notes:

  Optional character vector of free-text notes.

## Value

An object of class `bloc_spec` (a named list).

## See also

[`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md),
[`read_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md),
[`write_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md)

## Examples

``` r
spec <- bloc_spec(
  name = "Toy",
  countries = data.frame(country = c("AAA", "BBB"), name = c("A", "B"),
                         admin_level = 1),
  regions = data.frame(country = c("AAA", "AAA", "BBB"), code = c(1, 2, 1),
                       region = c("North", "South", "Capital"),
                       region_id = 1:3),
  poverty_lines = data.frame(country = c("AAA", "BBB"), year = 2020,
                             poverty_line = c(100, 150)),
  currency = "XOF")
spec
#> <bloc_spec> Toy: 2 countries, 3 monitoring regions, currency XOF
#>   poverty lines for year(s): 2020
#>   regions per country: AAA=2 BBB=1
```
