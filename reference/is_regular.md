# Regularity checks of a fitted copula regression

Checks the three conditions under which the MPLPMS estimates can be
trusted: the observed information (Hessian of the penalised
log-likelihood) is positive definite, the largest absolute gradient
component is small, and the dependence of the households is away from
the boundary of what the copula family can represent.

## Usage

``` r
is_regular(fit, grad_tol = 0.1, boundary_tol = 0.01, max_boundary_share = 0.01)
```

## Arguments

- fit:

  An `mplpms` or `gjrm` object.

- grad_tol:

  Tolerance for the largest absolute gradient component.

- boundary_tol:

  Distance, on the Kendall's tau scale, to an end of the family's tau
  range below which a household counts as on the boundary.

- max_boundary_share:

  Largest share of households allowed on the boundary.

## Value

A list of class `mplpms_regular`: `regular` (all checks pass), `pd`,
`eigen_min`, `eigen_max`, `max_grad`, `grad_ok`, `theta_range`,
`tau_range`, `tau_bounds`, `boundary_share`, `boundary_ok`, `converged`.

## Details

The boundary is judged on the scale of Kendall's tau, where every family
has a fixed range: \\(-1, 1)\\ for the Gaussian, t, Frank and Plackett
copulas, \\(0, 1)\\ for Clayton, Joe, Gumbel, Galambos and Hougaard and
their survival versions (\\(-1, 0)\\ for their 90 and 270 degree
rotations), \\\[(5 - 8 \log 2)/3, 1/3\]\\ for Ali-Mikhail-Haq and
\\\[-2/9, 2/9\]\\ for Farlie-Gumbel-Morgenstern. A household is on the
boundary when its tau lies within `boundary_tol` of an end of that
range: a dependence the family cannot reach (e.g. AMH or FGM for
strongly dependent data), the independence edge of a one-sided family,
or the numerical caps that GJRM puts on the linear predictor of theta
(which map to tau within about 1e-3 of the ends). A household also
counts as on the boundary when its theta reaches the value at which
[`GJRM::theta2tau()`](https://rdrr.io/pkg/GJRM/man/SemiParBIV.fit.post.html)
truncates it (Clayton 28, Joe 30, Gumbel 17, Frank 35, Galambos 45).
Moderate dependence is never flagged, whatever the scale of theta (e.g.
a Clayton theta of 0.2, tau = 0.09).

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md),
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  fit <- mplpms(sim$data, formula = f)
  is_regular(fit)
}
#> <regularity> regular
#>   Hessian positive definite: TRUE (eigenvalues 171 to 1.01e+12)
#>   max |gradient|: 2.06e-10
#>   theta range: 0.6472 to 0.6472; tau range: 0.4481 to 0.4481
#>   share of households at the boundary: 0
# }
```
