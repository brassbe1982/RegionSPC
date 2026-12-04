# Synthetic bloc and bundles for the pipeline and report tests (no
# microdata). Cached so that the bundles are built once per test run.

.pipe_cache <- new.env(parent = emptyenv())

pipe_sim <- function() {
  if (is.null(.pipe_cache$sim)) {
    .pipe_cache$sim <- simulate_bloc(
      n_countries = 3, regions_per_country = 5, ea_per_region = 8,
      hh_per_ea = 10,
      shifts = data.frame(region_id = c(2, 7, 12), type = "mean",
                          size = -0.4),
      population_seed = 11, seed = 12, n_truth = 40)
  }
  .pipe_cache$sim
}

pipe_profile <- function() {
  as_profile(pipe_sim(), region_id = "region_id", strata = "strata")
}

pipe_geometry <- function() attr(pipe_sim(), "truth")$geometry

pipe_spec <- function() {
  tr <- attr(pipe_sim(), "truth")
  r <- tr$regions
  bloc_spec(
    name = "Synthetic bloc",
    countries = data.frame(country = unique(r$country),
                           name = paste("Country", unique(r$country)),
                           admin_level = 1),
    regions = data.frame(country = r$country, code = r$region_id,
                         region = r$region, region_id = r$region_id),
    poverty_lines = tr$poverty_lines, currency = "XOF")
}

# an mplpms_regional object built from the simulation truth, standing in
# for a stored MPLPMS extract (the tests never run a long copula fit)
pipe_regional <- function() {
  tr <- attr(pipe_sim(), "truth")
  e <- tr$mplpms$effects
  r <- tr$regions
  set.seed(3)
  rid <- as.character(e$region_id)
  eff <- do.call(rbind, lapply(c("mu1", "mu2", "sigma1", "sigma2", "theta"),
    function(pa) {
      est <- switch(pa, mu1 = e$mu1, mu2 = e$mu2,
                    stats::rnorm(nrow(e), 0, 0.05))
      data.frame(parameter = pa, region_id = rid, estimate = est,
                 se = 0.03, lower = est - 1.96 * 0.03,
                 upper = est + 1.96 * 0.03,
                 region_name = r$region[match(e$region_id, r$region_id)],
                 stringsAsFactors = FALSE)
    }))
  par <- data.frame(region_id = rid, n = 120,
                    mu1 = 12.2 + e$mu1, mu2 = 11.9 + e$mu2,
                    sigma1 = 0.55, sigma2 = 0.65,
                    theta = 0.52 + stats::rnorm(nrow(e), 0, 0.03),
                    stringsAsFactors = FALSE)
  par$tau <- 2 / pi * asin(par$theta)
  par$region_name <- r$region[match(e$region_id, r$region_id)]
  geo <- tr$geometry
  structure(list(effects = eff, parameters = par, percent = NULL,
                 geometry = geo, region = "region_id",
                 settings = list(copula = "N")),
            class = "mplpms_regional")
}

pipe_extract <- function() {
  list(name = "synthetic_N",
       table = data.frame(model = "synthetic_N", copula = "N",
                          margins = "LN/LN", n = 2400L, AIC = 1e5,
                          BIC = 1.01e5, logLik = -5e4, edf = 40,
                          sigma1 = 0.55, sigma2 = 0.65, theta = 0.52,
                          tau = 0.348, tau_lower = 0.33, tau_upper = 0.36,
                          regular = TRUE),
       regional = pipe_regional())
}

pipe_bundles <- function() {
  if (is.null(.pipe_cache$bundles)) {
    p <- pipe_profile()
    ex <- pipe_extract()
    .pipe_cache$bundles <- list(
      corrected = run_monitoring(pipe_spec(), p, mplpms_fit = ex,
                                 geometry = pipe_geometry()),
      legacy = run_monitoring(pipe_spec(), p, mplpms_fit = ex,
                              geometry = pipe_geometry(), legacy = TRUE))
  }
  .pipe_cache$bundles
}
