# Write and read a bloc specification as YAML

`write_bloc_spec()` stores a
[`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
object as a YAML file that can be edited by hand; `read_bloc_spec()`
reads it back and validates it.

## Usage

``` r
write_bloc_spec(spec, file)

read_bloc_spec(file)
```

## Arguments

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
  object.

- file:

  Path of the YAML file.

## Value

`write_bloc_spec()` returns `file` invisibly; `read_bloc_spec()` returns
a `bloc_spec` object.

## Examples

``` r
if (requireNamespace("yaml", quietly = TRUE)) {
  f <- file.path(tempdir(), "waemu.yml")
  write_bloc_spec(bloc_waemu(), f)
  spec <- read_bloc_spec(f)
  spec
}
#> <bloc_spec> WAEMU: 8 countries, 103 monitoring regions, currency XOF
#>   region merges: 3 region(s) combine several codes
#>   poverty lines for year(s): 2018, 2021
#>   regions per country: BEN=12 BFA=13 CIV=33 GNB=9 MLI=9 NER=8 SEN=14
#>       TGO=5
#>   legacy settings: yes
```
