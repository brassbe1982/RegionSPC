#' Simulate data for the MPLPMS
#'
#' Draws households on a grid of regions with log-normal food and non-food
#' consumption joined by a Gaussian copula: smooth spatial effects in both
#' means, two covariates, a year effect, and a known Kendall's tau. Used by
#' the tests and examples to check that [mplpms()] recovers the truth.
#'
#' @param n Number of households.
#' @param n_regions Number of regions (laid out on a grid with `ncol`
#'   columns).
#' @param ncol Grid columns.
#' @param tau Kendall's tau of the Gaussian copula.
#' @param sigma Standard deviations of the two log responses.
#' @param beta Coefficients of `x1` (continuous) and `x2` (binary) in the
#'   two mean equations (a 2 x 2 matrix, one column per equation).
#' @param year_effect Effect of the second year on both log means.
#' @param weight_mean Mean of the (log-normal) sampling weights.
#' @return A list with `data` (a data frame with `food`, `nonfood`,
#'   `region_id`, `region`, `country`, `year`, `weight`, `x1`, `x2`,
#'   `hhsize`, `poverty_line`), `geometry` (an `sf` grid), `adjacency`
#'   (rook contiguity, [region_adjacency()]) and `truth` (`tau`, `rho`,
#'   `effects`: the region effects of the two means, centred).
#' @export
#' @examples
#' sim <- mplpms_simulate(n = 500, n_regions = 6, ncol = 3)
#' head(sim$data)
#' sim$truth$effects
mplpms_simulate <- function(n = 2000, n_regions = 12, ncol = 4, tau = 0.35,
                            sigma = c(0.5, 0.6),
                            beta = matrix(c(0.2, 0.3, 0.1, 0.4), 2),
                            year_effect = 0.1, weight_mean = 375) {
  nrow_g <- ceiling(n_regions / ncol)
  cells <- expand.grid(col = seq_len(ncol), row = seq_len(nrow_g))[
    seq_len(n_regions), ]
  sq <- function(x0, y0) sf::st_polygon(list(rbind(
    c(x0, y0), c(x0 + 1, y0), c(x0 + 1, y0 + 1), c(x0, y0 + 1), c(x0, y0))))
  ids <- as.character(seq_len(n_regions))
  geom <- sf::st_sf(region_id = ids, region = paste0("R", ids),
                    country = ifelse(cells$col <= ncol / 2, "AAA", "BBB"),
                    geometry = sf::st_sfc(mapply(sq, cells$col, cells$row,
                                                 SIMPLIFY = FALSE)))
  adj <- region_adjacency(geom, "rook")
  # smooth spatial fields, centred
  e1 <- 0.4 * sin(cells$col / ncol * pi) + 0.2 * cos(cells$row)
  e2 <- 0.3 * cos(cells$col / ncol * 2) - 0.25 * sin(cells$row / 2)
  e1 <- e1 - mean(e1)
  e2 <- e2 - mean(e2)
  r <- sample.int(n_regions, n, replace = TRUE)
  x1 <- stats::rnorm(n)
  x2 <- stats::rbinom(n, 1, 0.4)
  year <- sample(c(2018L, 2021L), n, replace = TRUE)
  rho <- sin(pi * tau / 2)
  z1 <- stats::rnorm(n)
  z2 <- rho * z1 + sqrt(1 - rho^2) * stats::rnorm(n)
  mu1 <- 13 + e1[r] + beta[1, 1] * x1 + beta[2, 1] * x2 +
    year_effect * (year == 2021L)
  mu2 <- 12.5 + e2[r] + beta[1, 2] * x1 + beta[2, 2] * x2 +
    year_effect * (year == 2021L)
  w <- stats::rlnorm(n, log(weight_mean) - 0.5 * 0.6^2, 0.6)
  d <- data.frame(food = exp(mu1 + sigma[1] * z1),
                  nonfood = exp(mu2 + sigma[2] * z2),
                  region_id = ids[r], region = paste0("R", ids[r]),
                  country = geom$country[r], year = year, weight = w,
                  x1 = x1, x2 = factor(ifelse(x2 == 1, "yes", "no")),
                  hhsize = sample(1:8, n, replace = TRUE),
                  poverty_line = 2e5, stringsAsFactors = FALSE)
  list(data = d, geometry = geom, adjacency = adj,
       truth = list(tau = tau, rho = rho, sigma = sigma,
                    effects = data.frame(region_id = ids, mu1 = e1,
                                         mu2 = e2)))
}
