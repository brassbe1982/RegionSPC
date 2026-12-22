# Growth rate of an index between two profiles

`type = "simple"` is \\100 (I_2 - I_1) / I_1\\, the formula stated in
Table 4 of the companion article (the default). `type = "midpoint"` is
\\100 (I_2 - I_1) / ((I_1 + I_2) / 2)\\, the formula the legacy code
actually used (audit finding A4). The midpoint rate is symmetric and
bounded in \\\[-200, 200\]\\; the simple rate is undefined when \\I_1 =
0\\.

## Usage

``` r
growth_rate(x, y, type = c("simple", "midpoint"))
```

## Arguments

- x:

  Index in the base period.

- y:

  Index in the comparison period.

- type:

  `"simple"` or `"midpoint"`.

## Value

Numeric vector of percentage changes.

## Examples

``` r
growth_rate(0.40, 0.36)
#> [1] -10
growth_rate(0.40, 0.36, "midpoint")
#> [1] -10.52632
```
