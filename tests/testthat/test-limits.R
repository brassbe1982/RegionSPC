test_that("funnel limits: outside exactly when |I - CL| > z SE", {
  v <- c(0.2, 0.25, 0.3, 0.5, 0.1, 0.33)
  se <- c(0.02, 0.05, 0.01, 0.04, 0.03, 0.10)
  tab <- mk_tab("fgt0", vals = list(v, v), ses = list(se, se))
  f <- spc_limits_funnel(tab, "fgt0", 2021, z = c(1.96, 3))
  expect_s3_class(f, "spc_funnel")
  cl <- mean(v)
  expect_equal(f$centre, rep(cl, 6))
  s2 <- median(100 * se^2)
  expect_equal(f$n_eff, s2 / se^2)
  expect_equal(f$upper_3, cl + 3 * se)
  expect_equal(f$outside, ifelse(v > cl + 3 * se, "high",
                                 ifelse(v < cl - 3 * se, "low", "within")))
  cv <- attr(f, "curve")
  expect_equal(sort(unique(cv$z)), c(1.96, 3))
  expect_true(all(diff(cv$upper[cv$z == 3]) < 0))   # funnel narrows
  expect_equal(attr(f, "s"), sqrt(s2))
  fm <- spc_limits_funnel(tab, "fgt0", 2021, centre = "median")
  expect_equal(fm$centre[1], median(v))
})

test_that("funnel without SEs uses the dispersion of the units", {
  v <- c(0.2, 0.25, 0.3, 0.5)
  tab <- mk_tab("foster1", vals = list(v, v), legacy = TRUE)
  f <- spc_limits_funnel(tab, "foster1")
  expect_false(attr(f, "has_se"))
  expect_equal(f$n_eff, rep(100, 4))
  expect_equal(attr(f, "s"), sqrt(mean(100 * (v - mean(v))^2)))
  expect_error(spc_limits_funnel(tab, "gini"), "No values")
})

seq_data <- function() {
  data.frame(unit = rep(c("A", "B"), each = 4),
             year = rep(c(2018, 2021, 2024, 2027), 2),
             value = c(0.40, 0.42, 0.38, 0.50, 0.30, 0.31, 0.29, 0.30),
             se = 0.01)
}

test_that("funnel: a weighted centre needs unit populations", {
  tab <- mk_tab("fgt0", vals = list(c(0.2, 0.4, 0.3), c(0.2, 0.4, 0.3)),
                ses = list(rep(0.02, 3), rep(0.02, 3)), pop = c(1, 2, 3))
  f <- spc_limits_funnel(tab, "fgt0", centre = "weighted")
  expect_equal(f$centre[1], sum(c(1, 2, 3) * c(0.2, 0.4, 0.3)) / 6)
  s <- spc_signals(tab)
  expect_error(spc_limits_funnel(s, "fgt0", centre = "weighted"),
               "populations")
})

test_that("Shewhart, EWMA and CUSUM statistics are computed by hand", {
  d <- seq_data()
  sh <- spc_limits_sequential(d, method = "shewhart", L = 3)
  mu <- mean(c(0.40, 0.42, 0.38))
  # m = 3 baseline profiles with SE 0.01: V(mu0) = 3 * 0.01^2 / 9;
  # sd of I_t - mu0 is 0.01 * sqrt(1 - 2/3 + 1/3) (Phase I) and
  # 0.01 * sqrt(1 + 1/3) (Phase II)
  sig <- 0.01 * sqrt(c(2 / 3, 2 / 3, 2 / 3, 4 / 3))
  z <- (c(0.40, 0.42, 0.38, 0.50) - mu) / sig
  expect_equal(sh$sigma[sh$unit == "A"], sig)
  expect_equal(sh$z[sh$unit == "A"], z)
  expect_equal(sh$signal[sh$unit == "A"], z > 3)
  expect_equal(sh$phase[sh$unit == "A"], c("I", "I", "I", "II"))
  ew <- spc_limits_sequential(d, method = "ewma", lambda = 0.2, L = 3)
  e <- numeric(4); prev <- 0
  for (t in 1:4) { prev <- 0.2 * z[t] + 0.8 * prev; e[t] <- prev }
  expect_equal(ew$statistic[ew$unit == "A"], e)
  expect_equal(ew$ucl[ew$unit == "A"],
               3 * sqrt(0.2 / 1.8 * (1 - 0.8^(2 * (1:4)))))
  cu <- spc_limits_sequential(d, method = "cusum", k = 0.5, h = 5)
  c0 <- numeric(4); prev <- 0
  for (t in 1:4) { prev <- max(0, prev + z[t] - 0.5); c0[t] <- prev }
  expect_equal(cu$statistic[cu$unit == "A"], c0)
  expect_equal(cu$signal[cu$unit == "A"], c0 > 5)
  expect_false(any(cu$signal[cu$unit == "B"]))
  expect_output(print(cu), "cusum")
  # two-sided Shewhart flags a fall
  d2 <- d; d2$value[8] <- 0.20
  expect_true(spc_limits_sequential(d2, L = 3, two_sided = TRUE)$signal[8])
  expect_false(spc_limits_sequential(d2, L = 3)$signal[8])
  # a Phase II profile with its own SE uses it
  d3 <- d; d3$se[4] <- 0.03
  s3 <- spc_limits_sequential(d3)
  expect_equal(s3$sigma[4], sqrt(0.03^2 + 3 * 0.01^2 / 9))
  # a single baseline profile: I_t = mu0 exactly in Phase I
  s1 <- spc_limits_sequential(d, baseline_profiles = 2018)
  expect_equal(s1$z[s1$year == 2018], c(0, 0))
  expect_equal(s1$sigma[s1$unit == "A" & s1$year == 2027],
               sqrt(0.01^2 + 0.01^2))
})

test_that("sequential limits without SEs pool the baseline SD", {
  d <- seq_data(); d$se <- NULL
  s <- spc_limits_sequential(d, baseline_profiles = c(2018, 2021, 2024))
  dev <- c(c(0.40, 0.42, 0.38) - 0.40, c(0.30, 0.31, 0.29) - 0.30)
  sp <- sqrt(sum(dev^2) / 4)
  expect_equal(s$sigma[1], sp * sqrt(1 - 1 / 3))      # Phase I
  expect_equal(s$sigma[4], sp * sqrt(1 + 1 / 3))      # Phase II
  expect_equal(attr(s, "sigma_source"), "pooled within-unit SD")
  expect_error(spc_limits_sequential(d[d$year < 2024, ]), "at least 3")
  expect_error(spc_limits_sequential(d, baseline_profiles = 2018),
               "at least 2")
  expect_error(spc_limits_sequential(d, baseline_profiles = 1999),
               "baseline_profiles")
})

test_that("Phase II false-alarm rate is nominal with an estimated baseline", {
  # in-control units, 2 baseline profiles: ignoring the estimation of mu0
  # (the previous standardisation) gave P(Z > 2 / sqrt(1.5)) = 0.051 instead
  # of the nominal P(Z > 2) = 0.023 for a one-sided 2-sigma Shewhart rule
  set.seed(11)
  nu <- 4000
  se <- runif(nu, 0.01, 0.03)
  d <- data.frame(unit = rep(sprintf("u%04d", seq_len(nu)), each = 3),
                  year = rep(c(2018, 2021, 2024), nu),
                  se = rep(se, each = 3))
  d$value <- 0.4 + rnorm(nrow(d), 0, d$se)
  s <- spc_limits_sequential(d, L = 2)
  rate <- mean(s$signal[s$phase == "II"])
  expect_equal(rate, pnorm(2, lower.tail = FALSE),
               tolerance = 4 * sqrt(0.023 * 0.977 / nu) / 0.023)
  expect_lt(rate, 0.035)
  zz <- s$z[s$phase == "II"]
  expect_equal(sd(zz), 1, tolerance = 0.05)
})

test_that("sequential limits accept a multi-year index table", {
  tab <- mk_tab("gini", vals = list(c(0.3, 0.4), c(0.31, 0.41),
                                    c(0.3, 0.5)),
                ses = list(c(0.01, 0.01), c(0.01, 0.01), c(0.01, 0.01)),
                years = c(2018L, 2021L, 2024L))
  s <- spc_limits_sequential(tab, "gini")
  expect_equal(nrow(s), 6)
  expect_equal(s$signal, c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_error(spc_limits_sequential(tab), "index")
})

test_that("spc_arl: ARL0 of the S2 rule is 2, ARL falls with a shift", {
  a0 <- spc_arl(method = "shewhart", L = 0, nsim = 2000, max_run = 500,
                seed = 3)
  expect_equal(a0$arl, 2, tolerance = 0.1)
  a <- spc_arl(method = "shewhart", L = 2, shift = c(0, 2), nsim = 400,
               max_run = 1000, seed = 3)
  expect_equal(a$arl[1], 1 / pnorm(2, lower.tail = FALSE), tolerance = 0.15)
  expect_lt(a$arl[2], a$arl[1])
  expect_equal(a, spc_arl(method = "shewhart", L = 2, shift = c(0, 2),
                          nsim = 400, max_run = 1000, seed = 3))
  # censored runs: a warning, and the ARL is a lower bound
  expect_warning(ce <- spc_arl(method = "cusum", h = 50, nsim = 20,
                               max_run = 30, seed = 1), "lower bound")
  expect_equal(ce$censored, 1)
  expect_equal(ce$arl, 30)
  ew <- spc_arl(function(n) rnorm(n), method = "ewma", shift = 3, nsim = 50,
                max_run = 500, seed = 1)
  expect_lt(ew$arl, 5)
  expect_error(spc_arl(function(n) rnorm(2), nsim = 2, max_run = 5),
               "n values")
  # two-sided rules signal falls
  expect_lt(spc_arl(method = "cusum", shift = -2, two_sided = TRUE,
                    nsim = 50, max_run = 500, seed = 2)$arl, 10)
})

test_that("spc_arl reproduces the textbook in-control ARLs (audit)", {
  skip_on_cran()   # about 5 s
  # 3-sigma Shewhart: 370.4 two-sided, 740.8 one-sided (independent normal
  # data). The previous version had no two-sided rule and censored runs at
  # 2000, which biased the one-sided ARL0 down to about 700.
  sh2 <- spc_arl(method = "shewhart", L = 3, two_sided = TRUE, nsim = 3000,
                 seed = 21)
  expect_lt(abs(sh2$arl - 1 / (2 * pnorm(-3))), 3.5 * sh2$se)
  sh1 <- spc_arl(method = "shewhart", L = 3, nsim = 3000, seed = 22)
  expect_lt(abs(sh1$arl - 1 / pnorm(-3)), 3.5 * sh1$se)
  expect_equal(sh1$censored, 0)
  # tabular CUSUM k = 0.5, h = 5: Markov-chain (Brook-Evans) ARL0 = 930.9
  # one-sided, 465 two-sided (Montgomery, Table 9.3)
  cu1 <- spc_arl(method = "cusum", nsim = 1500, seed = 23)
  expect_lt(abs(cu1$arl - 930.9), 3.5 * cu1$se)
  cu2 <- spc_arl(method = "cusum", two_sided = TRUE, nsim = 1500, seed = 24)
  expect_lt(abs(cu2$arl - 465), 3.5 * cu2$se)
  # EWMA lambda = 0.2, L = 3, two-sided: about 558 with asymptotic limits
  # (Lucas and Saccucci, 1990); the exact limits signal slightly earlier
  ew <- spc_arl(method = "ewma", two_sided = TRUE, nsim = 1500, seed = 25)
  expect_lt(abs(ew$arl - 558), 4 * ew$se)
})
