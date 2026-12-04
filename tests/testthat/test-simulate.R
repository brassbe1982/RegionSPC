small_bloc <- function(...) {
  simulate_bloc(n_countries = 2, regions_per_country = 3, ea_per_region = 6,
                hh_per_ea = 5, population_seed = 1, seed = 2, n_truth = 40,
                ...)
}

test_that("simulate_bloc() returns an as_profile()-ready design and a truth", {
  sim <- small_bloc()
  expect_s3_class(sim, "data.frame")
  expect_true(all(c("country", "region", "region_id", "year", "strata",
                    "milieu", "grappe", "hhweight", "hhsize", "dali", "dnal",
                    "dtot", "food_pc", "nonfood_pc", "zref") %in% names(sim)))
  # 6 regions x 2 years x 6 areas x 5 households
  expect_equal(nrow(sim), 6 * 2 * 6 * 5)
  expect_setequal(unique(sim$country), c("C01", "C02"))
  expect_equal(sort(unique(sim$year)), c(2018L, 2021L))
  expect_true(all(sim$hhweight > 0) && all(sim$hhsize >= 1))
  expect_equal(sim$dtot, sim$dali + sim$dnal)
  expect_equal(sim$dali, sim$food_pc * sim$hhsize)
  # two strata per region and year, at least two areas in each
  ea <- unique(sim[, c("strata", "grappe")])
  expect_true(all(table(ea$strata) >= 2))
  expect_equal(length(unique(sim$strata)), 6 * 2 * 2)
  # households of an area share stratum and weight
  key <- paste(sim$country, sim$year, sim$grappe)
  expect_true(all(tapply(sim$strata, key, function(v) length(unique(v))) == 1))
  expect_true(all(tapply(sim$hhweight, key, function(v) length(unique(v))) == 1))
  # one poverty line per country x year, in the truth
  tr <- attr(sim, "truth")
  pl <- unique(sim[, c("country", "year", "zref")])
  expect_equal(nrow(pl), 4)
  expect_equal(pl$zref, tr$poverty_lines$poverty_line[
    match(paste(pl$country, pl$year), paste(tr$poverty_lines$country,
                                            tr$poverty_lines$year))])
  expect_named(tr, c("indices", "regional", "regions", "shifts", "shifted",
                     "poverty_lines", "mplpms", "params", "geometry",
                     "adjacency"))
  expect_equal(nrow(tr$regional), 12)
  expect_equal(nrow(tr$indices), 12 * 11)
  expect_s3_class(tr$geometry, "sf")
  expect_s3_class(tr$adjacency, "spc_adjacency")
  expect_equal(colMeans(tr$mplpms$effects[, c("mu1", "mu2")]), c(mu1 = 0, mu2 = 0))
  # as_profile() and the index pipeline run on it
  p <- as_profile(sim, region_id = "region_id", strata = "strata")
  expect_s3_class(p, "spc_profile")
  expect_equal(p$poverty_line, sim$zref)
  tab <- spc_indices(p, indices = c("gini", "fgt0"))
  expect_equal(nrow(tab), 6)
  p2 <- small_bloc(profile = TRUE)
  expect_s3_class(p2, "spc_profile")
  expect_identical(attr(p2, "truth")$regional, tr$regional)
})

test_that("simulate_bloc() is reproducible with its seeds", {
  a <- small_bloc(truth = FALSE)
  b <- small_bloc(truth = FALSE)
  expect_identical(as.data.frame(a), as.data.frame(b))
  # a new sample from the same population
  c2 <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                      ea_per_region = 6, hh_per_ea = 5, population_seed = 1,
                      seed = 3, truth = FALSE)
  expect_false(isTRUE(all.equal(a$dtot, c2$dtot)))
  expect_identical(attr(a, "truth")$regions, attr(c2, "truth")$regions)
  expect_identical(attr(a, "truth")$poverty_lines,
                   attr(c2, "truth")$poverty_lines)
  # another population
  d <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                     ea_per_region = 6, hh_per_ea = 5, population_seed = 9,
                     seed = 2, truth = FALSE)
  expect_false(isTRUE(all.equal(attr(a, "truth")$regions$effect_food,
                                attr(d, "truth")$regions$effect_food)))
  # the population seed does not disturb the caller's stream
  set.seed(5)
  x1 <- stats::runif(3)
  set.seed(5)
  invisible(.with_seed(1, stats::rnorm(10)))
  expect_identical(stats::runif(3), x1)
})

test_that("injected shifts appear in the truth, and only there", {
  sh <- data.frame(region_id = c(2, 4, 6),
                   type = c("mean", "inequality", "dependence"),
                   size = c(-0.3, 0.3, 0.4))
  s0 <- small_bloc()
  s1 <- small_bloc(shifts = sh)
  t0 <- attr(s0, "truth")
  t1 <- attr(s1, "truth")
  expect_equal(t1$shifted, c(2, 4, 6))
  expect_equal(t1$shifts$from, rep(2021L, 3))
  r1 <- t1$regional
  expect_equal(r1$shifted, r1$region_id %in% c(2, 4, 6) & r1$year == 2021)
  expect_equal(r1$tau[r1$region_id == 6], c(0.35, 0.75))
  expect_equal(r1$sigma1[r1$region_id == 4], c(0.55, 0.55 * 1.3))
  v <- function(tr, id, idx, yr)
    tr$indices$value[tr$indices$region_id == id & tr$indices$index == idx &
                       tr$indices$year == yr]
  # a fall in consumption raises poverty and leaves inequality unchanged
  expect_gt(v(t1, 2, "fgt0", 2021), v(t1, 2, "fgt0", 2018) + 0.05)
  expect_equal(v(t1, 2, "gini", 2021), v(t1, 2, "gini", 2018),
               tolerance = 1e-8)
  # a mean-preserving spread raises inequality; stronger dependence too
  expect_gt(v(t1, 4, "gini", 2021), v(t1, 4, "gini", 2018) + 0.04)
  expect_gt(v(t1, 6, "gini", 2021), v(t1, 6, "gini", 2018))
  # unshifted regions and years: identical truth and identical households
  # (common random numbers)
  same <- !t1$indices$region_id %in% c(2, 4, 6) | t1$indices$year == 2018
  expect_equal(t1$indices$value[same], t0$indices$value[same])
  keep <- !(s1$region_id %in% c(2, 4, 6) & s1$year == 2021)
  expect_equal(s1$dtot[keep], s0$dtot[keep])
  expect_false(isTRUE(all.equal(s1$dtot[!keep], s0$dtot[!keep])))
  # a shift from a later profile
  s3 <- simulate_bloc(n_countries = 1, regions_per_country = 2,
                      years = c(2018, 2021, 2024), ea_per_region = 4,
                      hh_per_ea = 2, shifts = data.frame(region_id = 1,
                      type = "mean", size = -0.2, from = 2021),
                      population_seed = 1, seed = 1, n_truth = 30)
  rg <- attr(s3, "truth")$regional
  expect_equal(rg$shifted, rg$region_id == 1 & rg$year >= 2021)
  # input errors
  expect_error(small_bloc(shifts = data.frame(region_id = 99, type = "mean",
                                              size = 1)), "not in the bloc")
  expect_error(small_bloc(shifts = data.frame(region_id = 1, type = "level",
                                              size = 1)), "Unknown shift")
  expect_error(small_bloc(copula = "C0", tau = -0.2), "tau > 0")
})

test_that("simulate_truth() matches closed forms for a log-normal margin", {
  # non-food negligible and no urban premium: welfare is log-normal
  s <- simulate_bloc(n_countries = 1, regions_per_country = 1, years = 2018,
                     mu = c(12, -30), sigma = c(0.5, 0.5), urban_effect = 0,
                     region_effect = "none", country_sd = 0, icc = 0,
                     ea_per_region = 2, hh_per_ea = 1,
                     poverty_lines = data.frame(country = "C01", year = 2018,
                                                poverty_line = exp(11.8)),
                     population_seed = 1, seed = 1, truth = FALSE)
  tv <- simulate_truth(s, n = 300)
  val <- stats::setNames(tv$value, tv$index)
  sg <- 0.5
  d <- (11.8 - 12) / sg
  expect_equal(unname(val["gini"]), 2 * stats::pnorm(sg / sqrt(2)) - 1,
               tolerance = 3e-3)
  expect_equal(unname(val["atkinson"]), 1 - exp(-0.5 * sg^2 / 2),
               tolerance = 3e-3)
  expect_equal(unname(val["ge0"]), sg^2 / 2, tolerance = 3e-3)
  expect_equal(unname(val["ge1"]), sg^2 / 2, tolerance = 3e-3)
  # the headcount is a step function on the grid: error below 1/n
  expect_lt(abs(unname(val["fgt0"]) - stats::pnorm(d)), 1 / 300)
  expect_equal(unname(val["watts"]),
               (11.8 - 12) * stats::pnorm(d) + sg * stats::dnorm(d),
               tolerance = 3e-3)
  tv1 <- simulate_truth(s, indices = "atkinson", epsilon = 1, n = 300)
  expect_equal(tv1$value, 1 - exp(-sg^2 / 2), tolerance = 3e-3)
  # a country is the mixture of its regions: identical regions give the
  # regional value
  s2 <- simulate_bloc(n_countries = 1, regions_per_country = 3,
                      region_effect = "none", urban_share = 0.3,
                      ea_per_region = 2, hh_per_ea = 1, population_seed = 1,
                      seed = 1, truth = FALSE)
  tr <- simulate_truth(s2, indices = c("gini", "fgt0"), n = 60)
  tc <- simulate_truth(s2, by = "country", indices = c("gini", "fgt0"),
                       n = 60)
  expect_equal(tc$value, tr$value[tr$region_id == 1], tolerance = 1e-8)
  expect_error(simulate_truth(data.frame(a = 1)), "simulate_bloc")
})

test_that("non-Gaussian copulas and the MRF field have the stated dependence", {
  for (cp in c("C0", "F")) {
    s <- simulate_bloc(n_countries = 1, regions_per_country = 1,
                       years = 2018, copula = cp, tau = 0.5, icc = 0,
                       urban_effect = 0, region_effect = "none",
                       ea_per_region = 20, hh_per_ea = 60,
                       population_seed = 1, seed = 3, truth = FALSE)
    kt <- stats::cor(s$food_pc, s$nonfood_pc, method = "kendall")
    expect_equal(kt, 0.5, tolerance = 0.06)
  }
  g <- bloc_geometry()
  s <- simulate_bloc(geometry = g, years = 2018, ea_per_region = 2,
                     hh_per_ea = 1, region_sd = 0.3, country_sd = 0,
                     population_seed = 3, seed = 1, truth = FALSE)
  tr <- attr(s, "truth")
  expect_equal(length(unique(s$region_id)), 103)
  expect_equal(length(unique(s$country)), 8)
  e <- tr$regions$effect_food
  nb <- tr$adjacency$nb
  nbmean <- vapply(seq_along(nb), function(i) {
    v <- nb[[i]][nb[[i]] > 0]
    if (length(v)) mean(e[v]) else NA_real_
  }, numeric(1))
  # spatially smooth: a region resembles its neighbours
  expect_gt(stats::cor(e, nbmean, use = "complete.obs"), 0.4)
  expect_equal(stats::sd(e), 0.3, tolerance = 0.35)
})

test_that("the estimators recover the simulated truth (small scale)", {
  skip_on_cran()
  sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                       ea_per_region = 30, hh_per_ea = 12,
                       population_seed = 2, seed = 4, n_truth = 200)
  p <- as_profile(sim, region_id = "region_id", strata = "strata")
  l <- attr(spc_indices(p, indices = c("gini", "atkinson", "watts", "fgt0",
                                       "fgt1"), layout = "long"), "long")
  tv <- attr(sim, "truth")$indices
  m <- merge(l, tv, by = c("country", "region", "year", "index"),
             suffixes = c("", "_true"))
  expect_equal(nrow(m), 6 * 2 * 5)
  zz <- (m$value - m$value_true) / m$se
  expect_true(all(abs(zz) < 4))
  expect_lt(abs(mean(zz)), 0.6)
  # design effect: SEs above the simple-random-sampling ones for the
  # headcount
  f0 <- m[m$index == "fgt0", ]
  srs <- sqrt(f0$value * (1 - f0$value) / f0$n)
  expect_gt(stats::median(f0$se / srs), 1.2)
})

test_that("mplpms() recovers tau and the regional effects of simulate_bloc()", {
  skip_on_cran()
  skip_if_not_installed("GJRM")
  sim <- simulate_bloc(n_countries = 2, regions_per_country = 8,
                       ea_per_region = 8, hh_per_ea = 10, icc = 0,
                       region_sd = 0.3, population_seed = 5, seed = 6,
                       truth = FALSE)
  tr <- attr(sim, "truth")
  p <- as_profile(sim, region_id = "region_id", strata = "strata")
  p$urban <- as.integer(p$milieu == 1)
  f <- suppressMessages(mplpms_formula(
    p, mean_covariates = c("year", "urban"), disp_covariates = character(),
    response = c("food_pc", "nonfood_pc"), country_re = FALSE,
    xt = tr$adjacency))
  fit <- mplpms(p, formula = f)
  tb <- mplpms_table(list(fit), n.sim = 50)
  expect_lt(abs(tb$tau - 0.35), 0.06)
  expect_lt(abs(tb$sigma1 - 0.55), 0.05)
  rg <- mplpms_regional(fit)
  e <- rg$effects[rg$effects$parameter == "mu1", ]
  te <- tr$mplpms$effects$mu1[match(e$region_id,
                                    as.character(tr$mplpms$effects$region_id))]
  expect_gt(stats::cor(e$estimate, te), 0.8)
  pc <- rg$percent
  expect_equal(pc$estimate[pc$parameter == "mu1" & pc$term == "urban"], 0.3,
               tolerance = 0.25)
})

# ---------------------------------------------------------------------------
# Independent audit of P5/P6 (02_Methods-notes/AUDIT_P5_P6.md)

test_that("the headcount truth matches an exact integral (Gaussian copula)", {
  s <- simulate_bloc(n_countries = 1, regions_per_country = 2, years = 2018,
                     ea_per_region = 4, hh_per_ea = 1, region_effect = "re",
                     region_sd = 0.3, population_seed = 7, seed = 1,
                     truth = FALSE)
  rg <- attr(s, "truth")$regional
  rho <- sin(pi * 0.35 / 2)
  # P(exp(m1 + s1 Z1) + exp(m2 + s2 Z2) < z), Z2 | Z1 ~ N(rho Z1, 1 - rho^2)
  h <- function(m1, m2, s1, s2, z) {
    f <- function(z1) {
      a <- z - exp(m1 + s1 * z1)
      out <- numeric(length(z1))
      ok <- a > 0
      out[ok] <- pnorm((log(a[ok]) - m2 - s2 * rho * z1[ok]) /
                         (s2 * sqrt(1 - rho^2)))
      out * dnorm(z1)
    }
    integrate(f, -Inf, (log(z) - m1) / s1, rel.tol = 1e-10)$value
  }
  exact <- vapply(seq_len(nrow(rg)), function(i) {
    r <- rg[i, ]
    r$urban_share * h(r$m1_urban, r$m2_urban, r$sigma1, r$sigma2,
                      r$poverty_line) +
      (1 - r$urban_share) * h(r$m1_rural, r$m2_rural, r$sigma1, r$sigma2,
                              r$poverty_line)
  }, numeric(1))
  tv <- simulate_truth(s, indices = "fgt0", n = 300)
  expect_lt(max(abs(tv$value - exact)), 2e-4)
})

test_that("a simulated region with e areas in 2 strata has e - 2 design df", {
  sim <- simulate_bloc(n_countries = 1, regions_per_country = 3,
                       ea_per_region = 10, hh_per_ea = 4, years = 2018,
                       population_seed = 1, seed = 1, truth = FALSE)
  p <- as_profile(sim, region_id = "region_id", strata = "strata")
  l <- attr(spc_indices(p, indices = "fgt0", layout = "long"), "long")
  expect_equal(l$df, rep(8, 3))
  ci <- confint(spc_indices(p, indices = "fgt0"))
  expect_equal(ci$q, rep(qt(0.975, 8), 3))
})
