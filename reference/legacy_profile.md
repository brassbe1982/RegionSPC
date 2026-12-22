# Profile from the legacy WAEMU analysis data

Converts the household table of the legacy analysis (`WAEMUDatPanl`,
without its geometry column) into an
[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
object. The legacy monitoring region (`NAME_2`) becomes `region`,
`GID_0` becomes `country` and `region_2` becomes `region_id`; every
other column, including the raw EHCVM codes and the legacy recodes, is
kept as a covariate. The strata are country x year x survey region code
(`region`, kept as `region_code`) x milieu, so that regions merged for
monitoring (Ménaka into Gao, Taoudénit into Timbuktu, Lomé commune into
Maritime) keep their own sampling strata.

## Usage

``` r
legacy_profile(data)
```

## Arguments

- data:

  The legacy household data frame (e.g. the derived file
  `waemu_households_legacy.rds`, or the `profile` element of
  [`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)).

## Value

An `spc_profile`.

## Examples

``` r
# a toy table with the legacy column names
toy <- data.frame(NAME_2 = "Centre", GID_0 = "BFA", region_2 = "65",
  year = 2018, hhweight = 100, grappe = 1:4, milieu = 1, vague = 1,
  dali = 5e5, dnal = 4e5, dtot = 9e5, hhsize = 3, zref = 194628.8,
  pcexp = 3e5)
legacy_profile(toy)
#> <spc_profile> bloc WAEMU: 4 households, 1 country, 1 region
#>   years: 2018 (n=4)
#>   clusters: 4  strata: 1
#>   optional columns present: pcexp
```
