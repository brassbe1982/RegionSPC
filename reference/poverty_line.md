# Poverty line lookup

Returns the poverty line of each (country, year) pair from a bloc
specification.

## Usage

``` r
poverty_line(spec, country, year)
```

## Arguments

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
  object.

- country:

  Character vector of country codes.

- year:

  Vector of survey years (same length as `country`).

## Value

A numeric vector of poverty lines (`NA` where none is defined).

## Examples

``` r
spec <- bloc_waemu()
poverty_line(spec, c("BFA", "CIV"), c(2018, 2018))
#> [1] 194628.8 345520.3
```
