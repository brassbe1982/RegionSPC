# Harmonise EHCVM welfare files into one profile

Stacks EHCVM welfare data frames (as returned by
[`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)),
maps survey region codes to monitoring regions with the crosswalk of a
bloc specification (applying merges such as Ménaka into Gao), fills
missing poverty lines from the specification, and returns an
[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
object. Columns present in only some inputs are kept, with `NA`
elsewhere.

## Usage

``` r
harmonise_profiles(..., spec = bloc_waemu(), use_spec_lines = FALSE)

read_ehcvm_welfare_df(data)
```

## Arguments

- ...:

  Data frames from
  [`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md),
  or a single list of them.

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md);
  default
  [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md).

- use_spec_lines:

  If `TRUE`, the poverty line of every household is taken from `spec`
  (by country and year) instead of the file's `zref` when the
  specification has one. When `FALSE` (default) a warning names the
  country-years whose file `zref` differs from the specification (e.g.
  Burkina Faso 2021: 247,806 in the `_2b_` file, 247,861.5 in the full
  welfare file).

- data:

  A data frame with EHCVM welfare columns.

## Value

An `spc_profile` with `region` holding the monitoring region name and
`region_id` its index, plus the original region code in `region_code`.
The strata are country x year x survey region code x milieu.

## Functions

- `read_ehcvm_welfare_df()`: Harmonise a data frame already in memory
  (same rules as
  [`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)).

## Examples

``` r
a <- read_ehcvm_welfare_df(subset(waemu_synthetic, year == 2018))
b <- read_ehcvm_welfare_df(subset(waemu_synthetic, year == 2021))
p <- harmonise_profiles(a, b)
p
#> <spc_profile> bloc WAEMU: 2,448 households, 3 countries, 51 regions
#>   years: 2018 (n=1,224), 2021 (n=1,224)
#>   clusters: 306  strata: 173
#>   optional columns present: pcexp, eqadu1, eqadu2, def_spa, def_temp
#>   covariates (18): hhid, menage, zae, hgender, hage, hmstat,
#>       hreligion, hnation, halfab, heduc, hdiploma, hhandig, ...
```
