# Layer 9 (limitation closers) and layer 10 (link and policy)

# Clayton copula draws by conditional inversion
r_clayton <- function(n, theta) {
  u <- runif(n); t <- runif(n)
  v <- ((t^(-theta / (1 + theta)) - 1) * u^(-theta) + 1)^(-1 / theta)
  cbind(u, v)
}
r_gauss <- function(n, rho) {
  z1 <- rnorm(n); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)
  cbind(pnorm(z1), pnorm(z2))
}

test_that("subsample_profile() keeps whole clusters and every region", {
  p <- as_profile(waemu_synthetic)
  s <- subsample_profile(p, 800, seed = 1)
  expect_s3_class(s, class(p)[1])
  expect_lt(nrow(s), nrow(p))
  expect_gt(nrow(s), 400)
  tc <- table(p$cluster)
  ts <- table(s$cluster)
  expect_true(all(ts == tc[names(ts)]))
  expect_setequal(unique(paste(s$country, s$year)),
                  unique(paste(p$country, p$year)))
  expect_identical(subsample_profile(p, 1e6), p)
  expect_error(subsample_profile(p, 10, cluster = "nope"), "not found")
  # regions kept when a region column is complete
  q <- p
  q$region_id <- as.integer(factor(paste(q$country, q$region)))
  s2 <- subsample_profile(q, 300, seed = 2)
  expect_setequal(unique(s2$region_id), unique(q$region_id))
})

test_that("tail dependence and Kendall's tau of the copula families", {
  expect_equal(.cop_tails("clayton", 0, 2)[["lambda_L"]], 2^(-1 / 2))
  expect_equal(.cop_tails("clayton", 180, 2)[["lambda_L"]], 0)
  expect_equal(.cop_tails("clayton", 180, 2)[["lambda_U"]], 2^(-1 / 2))
  expect_equal(.cop_tails("gumbel", 180, 2)[["lambda_L"]], 2 - sqrt(2))
  expect_equal(.cop_tails("gumbel", 0, 2)[["lambda_L"]], 0)
  expect_equal(unname(.cop_tails("gaussian", 0, 0.5)), c(0, 0))
  expect_equal(.cop_tails("t", 0, 0.5, 4)[["lambda_L"]],
               2 * pt(-sqrt(5 * 0.5 / 1.5), 5))
  expect_equal(.cop_tau("clayton", 0, 2), 0.5)
  expect_equal(.cop_tau("gumbel", 0, 2), 0.5)
  expect_equal(.cop_tau("clayton", 90, 2), -0.5)
  expect_equal(.cop_tau("gaussian", 0, sin(pi / 6)), 1 / 3)
  # Frank theta 5.74 has tau 0.5; Joe theta 2.856 has tau 0.5
  expect_equal(.cop_tau("frank", 0, 5.736276), 0.5, tolerance = 1e-4)
  expect_equal(.cop_tau("joe", 0, 2.85615), 0.5, tolerance = 1e-3)
  if (requireNamespace("VineCopula", quietly = TRUE))
    expect_equal(.cop_tau("joe", 0, 3), VineCopula::BiCopPar2Tau(6, 3),
                 tolerance = 1e-4)
  expect_identical(.gjrm_code("clayton", 180), "C180")
  expect_identical(.gjrm_code("gaussian", 0), "N")
})

test_that("the ML grid densities integrate to one and match closed forms", {
  g <- (1:199 - 0.5) / 199
  uv <- expand.grid(u = g, v = g)
  for (fm in list(c("gaussian", 0.5), c("clayton", 2), c("gumbel", 2),
                  c("frank", 4))) {
    l <- .ldens(fm[1], as.numeric(fm[2]), uv$u, uv$v)
    expect_equal(mean(exp(l)), 1, tolerance = 0.02, label = fm[1])
  }
  # Gumbel and Frank at independence
  expect_equal(.ldens("gumbel", 1, 0.3, 0.7), 0)
  if (requireNamespace("VineCopula", quietly = TRUE)) {
    expect_equal(exp(.ldens("gumbel", 2.5, 0.2, 0.6)),
                 VineCopula::BiCopPDF(0.2, 0.6, 4, 2.5), tolerance = 1e-8)
    expect_equal(exp(.ldens("clayton", 1.5, 0.2, 0.6)),
                 VineCopula::BiCopPDF(0.2, 0.6, 3, 1.5), tolerance = 1e-8)
    expect_equal(exp(.ldens("frank", -3, 0.2, 0.6)),
                 VineCopula::BiCopPDF(0.2, 0.6, 5, -3), tolerance = 1e-8)
  }
})

test_that("local_copula() finds lower-tail dependence where it is", {
  set.seed(11)
  n <- 1500
  a <- r_clayton(n, 2)
  b <- r_gauss(n, 0.5)
  pit <- data.frame(region_id = rep(c("A", "B"), each = n),
                    u1 = c(a[, 1], b[, 1]), u2 = c(a[, 2], b[, 2]),
                    weight = 1)
  lc <- local_copula(pit, engine = "grid")
  expect_s3_class(lc, "spc_local_copula")
  A <- lc[lc$unit == "A", ]
  B <- lc[lc$unit == "B", ]
  expect_identical(A$family, "clayton")
  expect_equal(A$lambda_L, 2^(-1 / 2), tolerance = 0.08)
  expect_gt(A$delta_aic_gaussian, 20)
  expect_identical(B$family, "gaussian")
  expect_equal(B$tau, 2 / pi * asin(0.5), tolerance = 0.05)
  expect_equal(B$lambda_L, 0)
  expect_gt(A$emp_lambda05, B$emp_lambda05)
  # flagged set and the pooled rows
  lf <- local_copula(pit, flagged = "A", engine = "grid")
  expect_identical(lf$unit, c("A", "flagged set", "other units"))
  expect_equal(lf$n, c(n, n, n))
  expect_warning(local_copula(pit, flagged = c("A", "Z"), engine = "grid"),
                 "not in the data")
  expect_error(local_copula(pit, min_n = 1e5, engine = "grid"),
               "No unit")
  expect_error(local_copula(data.frame(a = 1)), "u1 and u2")
  expect_output(print(lc), "lower-tail")
  expect_s3_class(plot(lc), "ggplot")
  g <- sf::st_sf(region_id = c("A", "B"), geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 0)))),
    sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 1), c(1, 0))))))
  expect_s3_class(plot(lc, type = "map", geometry = g), "ggplot")
  # the copula packages (about 15 s for the two engines)
  skip_on_cran()
  for (eng in c("rvinecopulib", "VineCopula")) {
    skip_if_not_installed(eng)
    le <- local_copula(pit, engine = eng)
    expect_gt(le$lambda_L[le$unit == "A"], 0.5)
    expect_equal(le$tau[le$unit == "A"], 0.5, tolerance = 0.06)
    expect_identical(le$family[le$unit == "B"], "gaussian")
  }
})

test_that("margin_diagnostics() flags a misspecified subgroup", {
  set.seed(12)
  n <- 4000
  grp <- sample(c("Rural", "Urban"), n, TRUE)
  # correct margins for urban, heavier lower tail for rural households
  z1 <- ifelse(grp == "Urban", rnorm(n), rt(n, 3))
  pit <- data.frame(u1 = pnorm(z1), u2 = runif(n), Residency = grp,
                    hgender2 = sample(c("Male", "Female"), n, TRUE),
                    region_id = sample(1:20, n, TRUE),
                    food = rlnorm(n, 13), nonfood = rlnorm(n, 12),
                    hhsize = 4, weight = runif(n, 50, 500))
  md <- margin_diagnostics(pit)
  expect_s3_class(md, "spc_margin_diag")
  t <- md$table
  expect_setequal(unique(t$subgroup),
                  c("all", "residency", "gender", "poorest_quintile"))
  ru <- t[t$subgroup == "residency" & t$response == "food", ]
  expect_gt(ru$ks_D[ru$level == "Rural"], ru$ks_D[ru$level == "Urban"])
  expect_gt(ru$tail05_ratio[ru$level == "Rural"], 1.2)
  expect_lt(ru$ks_p_sub[ru$level == "Rural"], 0.01)
  expect_gt(ru$ks_p[ru$level == "Urban"], 0.001)
  expect_gt(ru$excess_kurtosis[ru$level == "Rural"], 1)
  pq <- t[t$subgroup == "poorest_quintile", ]
  expect_setequal(unique(pq$level),
                  c("Other regions", "Poorest-quintile regions"))
  # milieu and hgender codes when the labels are absent
  pit2 <- pit[, c("u1", "u2")]
  pit2$milieu <- ifelse(grp == "Urban", 1, 2)
  pit2$hgender <- 2
  t2 <- margin_diagnostics(pit2, by = c("residency", "gender"))$table
  expect_setequal(unique(t2$level),
                  c("All households", "Rural", "Urban", "Female"))
  expect_error(margin_diagnostics(pit2, by = "poorest_quintile"), "needs")
  expect_error(margin_diagnostics(pit2, by = "nope"), "not found")
  expect_output(print(md), "subgroup levels")
  expect_s3_class(plot(md, "residency"), "ggplot")
  expect_error(plot(md, "nope"), "No subgroup")
})

test_that("mplpms_pit() returns the fitted marginal CDFs", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(1)
  sim <- mplpms_simulate(n = 900, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  fit <- mplpms(sim$data, formula = f)
  pit <- mplpms_pit(fit, covariates = "x2")
  ff <- fit$fit
  expect_equal(pit$u1, plnorm(sim$data$food, ff$eta1, ff$sigma1),
               tolerance = 1e-8)
  expect_equal(pit$u2, plnorm(sim$data$nonfood, ff$eta2, ff$sigma2),
               tolerance = 1e-8)
  expect_equal(pit$z1, qnorm(pit$u1))
  expect_true("x2" %in% names(pit))
  expect_lt(ks.test(pit$z1, "pnorm")$statistic, 0.05)
  md <- margin_diagnostics(pit, by = "x2")
  expect_true(all(md$table$ks_D < 0.08))
  lc <- local_copula(fit, engine = "grid", min_n = 50)
  expect_equal(nrow(lc), 6)
  expect_equal(stats::median(lc$tau), 0.35, tolerance = 0.1)
})

test_that("margin_select_subgroup() prefers the true margin", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(13)
  n <- 1200
  d <- data.frame(year = sample(c(2018, 2021), n, TRUE),
                  hhsize = sample(1:8, n, TRUE),
                  hgender = sample(1:2, n, TRUE), cluster = 1)
  d$food <- exp(12 + 0.05 * d$hhsize + 0.5 * rnorm(n))       # log-normal
  d$nonfood <- rgamma(n, shape = 2, rate = 2 / exp(11))       # gamma
  ms <- margin_select_subgroup(d, by = "gender", margins = c("LN", "GA"),
                               n_max = 800)
  expect_s3_class(ms, "spc_margin_select")
  b <- attr(ms, "best")
  expect_true(all(b$margin[b$response == "food"] == "LN"))
  expect_true(all(b$margin[b$response == "nonfood"] == "GA"))
  expect_true(all(ms$n <= 800))
  expect_true(all(is.finite(ms$ks_D)))
  expect_equal(sort(unique(ms$rank)), c(1, 2))
  expect_output(print(ms), "best margin")
})

test_that("dependence_shift() recovers region-specific changes in tau", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(14)
  n <- 4000
  reg <- sample(1:6, n, TRUE)
  yr <- sample(c(2018, 2021), n, TRUE)
  # dependence rises by 0.5 on the atanh scale in regions 1-3 only
  eta <- 0.4 + ifelse(reg <= 3 & yr == 2021, 0.5, 0)
  rho <- tanh(eta)
  z1 <- rnorm(n); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)
  d <- data.frame(food = exp(12 + 0.5 * z1), nonfood = exp(11 + 0.6 * z2),
                  region_id = as.character(reg), country = "AAA",
                  region = paste0("R", reg), year = yr, x1 = rnorm(n),
                  weight = 1, cluster = seq_len(n))
  ph <- data.frame(region_id = as.character(1:6),
                   change = c(0.08, 0.06, 0.07, -0.01, 0, 0.01),
                   S3 = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
  ds <- dependence_shift(d, phase1 = ph, mean_covariates = c("year", "x1"),
                         disp_covariates = "year", region_smooth = "re",
                         recode = "none", keep_fit = FALSE)
  expect_s3_class(ds, "spc_dependence_shift")
  r <- ds$regions
  up <- r$region_id %in% c("1", "2", "3")
  expect_gt(min(r$deta[up]), max(r$deta[!up]))
  expect_equal(mean(r$deta[up]), 0.5, tolerance = 0.15)
  expect_true(all(r$dtau[up] > 0.1))
  expect_true(all(is.finite(r$deta_se) & r$deta_se > 0))
  expect_true(all(c("tau_2018", "tau_2021", "poverty_change", "S3") %in%
                    names(r)))
  sp <- ds$test[ds$test$test == "spearman(dtau, poverty change)", ]
  expect_gt(sp$estimate, 0.5)
  expect_equal(nrow(ds$test), 3)
  expect_output(print(ds), "tests against")
  # without the regional main effect in the dependence equation
  d3 <- dependence_shift(d, dep_region = FALSE,
                         mean_covariates = c("year", "x1"),
                         disp_covariates = "year", region_smooth = "re",
                         recode = "none", keep_fit = TRUE)
  th <- paste(deparse(d3$fit$interaction$formula$theta, 500L), collapse = "")
  expect_false(grepl("s(region_id", th, fixed = TRUE))
  expect_true(grepl("s(region_year", th, fixed = TRUE))
  r3 <- d3$regions
  expect_gt(min(r3$deta[r3$region_id %in% c("1", "2", "3")]),
            max(r3$deta[!r3$region_id %in% c("1", "2", "3")]))
  # separate fits per profile give the same ordering
  dss <- dependence_shift(d, method = "separate",
                          mean_covariates = c("year", "x1"),
                          disp_covariates = "year", region_smooth = "re",
                          recode = "none", keep_fit = FALSE)
  rs <- dss$regions
  expect_gt(min(rs$deta[rs$region_id %in% c("1", "2", "3")]),
            max(rs$deta[!rs$region_id %in% c("1", "2", "3")]))
  expect_null(dss$test)
  expect_error(dependence_shift(d[d$year == 2018, ], recode = "none"),
               "two profiles")
})

test_that("endog_check() recovers the endogeneity correlation", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(5)
  n <- 2000
  cl <- rep(1:200, each = 10)
  zc <- rnorm(200)[cl]
  e1 <- rnorm(n)
  e2 <- 0.5 * e1 + sqrt(1 - 0.25) * rnorm(n)
  ed <- as.integer(0.8 * zc + e1 > 0)
  d <- data.frame(food = exp(12 + 0.3 * ed + 0.5 * e2), cluster = cl,
                  educ = ed, x = rnorm(n), weight = 1)
  ec <- endog_check(d, outcome = "food", endog = "educ", covariates = "x",
                    keep_fit = TRUE)
  expect_s3_class(ec, "spc_endog")
  t <- ec$table
  expect_equal(t$theta, 0.5, tolerance = 0.4)  # within 0.2 of the truth
  expect_true(t$rho_lower < t$theta && t$theta < t$rho_upper)
  expect_lt(t$p_value, 0.001)
  expect_gt(t$first_z, 5)
  expect_equal(t$theta, tanh(tail(ec$fit$coefficients, 1)[[1]]))
  # the naive effect is biased upwards; the recursive one covers 35%
  expect_gt(t$naive_lower, 100 * (exp(0.3) - 1))
  expect_lt(abs(t$effect - 100 * (exp(0.3) - 1)), 25)
  expect_lt(t$effect, t$naive_effect)
  expect_output(print(ec), "endogeneity correlation")
  # an exogenous binary variable: rho covers 0
  set.seed(51)
  d$food <- exp(12 + 0.3 * ed + 0.5 * rnorm(n))
  ex <- endog_check(d, outcome = "food", endog = "educ", covariates = "x")
  expect_lt(abs(ex$table$theta), 0.25)
  expect_lt(ex$table$rho_lower, ex$table$theta)
  expect_gt(ex$table$rho_upper, ex$table$theta)
  expect_error(endog_check(d, endog = "x"), "binary")
  expect_error(endog_check(d, endog = "educ", instrument = "nope"),
               "not found")
})

test_that("endogenous variables and the leave-one-out instrument", {
  d <- data.frame(heduc2 = c("None", "Primary", NA, "Tertiary"),
                  hOccupStat7D3 = c("Occupied", "Inactive", "Occupied", NA))
  expect_equal(.endog_binary(d, "education"), c(0, 1, NA, 1))
  expect_equal(.endog_binary(d, "participation"), c(1, 0, 1, NA))
  expect_equal(.endog_binary(data.frame(heduc = c(1, 3)), "education"),
               c(0, 1))
  expect_equal(.endog_binary(data.frame(hactiv7j = c(1, 2)),
                             "participation"), c(1, 0))
  expect_error(.endog_binary(data.frame(a = 1), "education"), "needs")
  expect_equal(.loo_mean(c(1, 0, 1, 1), c(1, 1, 1, 2)),
               c(0.5, 1, 0.5, NA))
})

test_that("adjacency_sensitivity() compares regional maps across graphs", {
  skip_if_not_installed("mgcv")
  skip_on_cran()
  set.seed(6)
  sim <- mplpms_simulate(n = 2000, n_regions = 12, ncol = 4)
  as <- adjacency_sensitivity(sim$data,
                              types = c("rook", "queen", "knn",
                                        "within_country"),
                              geometry = sim$geometry,
                              covariates = c("year", "x1", "x2"), k = 3,
                              top = 3)
  expect_s3_class(as, "spc_adjacency_sensitivity")
  cm <- as$comparison
  expect_equal(nrow(cm), 3 * 2)
  expect_true(all(cm$reference == "rook"))
  expect_true(all(cm$spearman_total > 0.7))
  expect_true(all(cm$top_overlap <= 3 & cm$bottom_overlap <= 3))
  expect_equal(nrow(as$effects), 4 * 2 * 12)
  # the total effects track the simulated regional fields
  e <- as$effects[as$effects$type == "rook" & as$effects$parameter == "mu1", ]
  tr <- sim$truth$effects
  expect_gt(cor(e$total, tr$mu1[match(e$region_id, tr$region_id)]), 0.9)
  expect_equal(as$graphs$links[as$graphs$type == "rook"], 17)
  expect_output(print(as), "reference graph")
  expect_error(adjacency_sensitivity(sim$data, types = "queen",
                                     reference = "rook"), "reference")
})

test_that("adjacency_sensitivity() with the copula engine", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(16)
  sim <- mplpms_simulate(n = 1200, n_regions = 6, ncol = 3)
  as <- adjacency_sensitivity(sim$data, types = c("rook", "queen"),
                              engine = "mplpms", geometry = sim$geometry,
                              covariates = "x1", recode = "none")
  expect_setequal(unique(as$effects$parameter), c("mu1", "mu2", "theta"))
  expect_true(all(c("aic", "regular") %in% names(as$graphs)))
  expect_true(all(abs(as$comparison$spearman_total) <= 1))
})

test_that("design_bootstrap() detects the design effect of clustering", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(17)
  ncl <- 60
  m <- 15
  cl <- rep(seq_len(ncl), each = m)
  st <- rep(rep(1:6, each = 10), each = m)
  u <- rnorm(ncl, sd = 0.4)[cl]          # strong cluster effect
  n <- ncl * m
  z1 <- rnorm(n); z2 <- 0.5 * z1 + sqrt(0.75) * rnorm(n)
  d <- data.frame(food = exp(12 + u + 0.5 * z1),
                  nonfood = exp(11 + u + 0.5 * z2), x1 = rnorm(n),
                  cluster = cl, strata = st, weight = 1,
                  region_id = as.character(st), country = "AAA",
                  year = 2018)
  f <- mplpms_formula(d, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      region_smooth = "none")
  db <- design_bootstrap(d, formula = f, B = 12, cores = 1,
                         recode = "none", seed = 3)
  expect_s3_class(db, "spc_design_bootstrap")
  expect_equal(db$B_ok, 12)
  t <- db$table
  icpt <- t[t$equation == "mu1" & t$term == "(Intercept)", ]
  expect_gt(icpt$deft, 2)
  expect_equal(icpt$deff, icpt$deft^2)
  expect_true(all(c("mu1", "mu2", "sigma1", "sigma2", "theta",
                    "dependence") %in% db$summary$equation))
  expect_equal(dim(db$replicates), c(12, nrow(t)))
  expect_output(print(db), "Rao-Wu")
  expect_error(design_bootstrap(d[, names(d) != "strata"], formula = f),
               "needed")
})

test_that("design_bootstrap() runs its replicates on two workers", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(18)
  sim <- mplpms_simulate(n = 600, n_regions = 4, ncol = 2)
  d <- sim$data
  d$cluster <- paste(d$region_id, sample(1:6, nrow(d), TRUE))
  d$strata <- d$region_id
  f <- mplpms_formula(d, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      region_smooth = "none")
  db <- design_bootstrap(d, formula = f, B = 2, cores = 2, recode = "none")
  expect_equal(db$B_ok, 2)
  expect_equal(db$settings$cores, 2)
})

test_that("real (deflated) welfare feeds the Phase I indices", {
  p <- as_profile(waemu_synthetic)
  p <- welfare_measure(p, concept = "pcexp", name = "real_pc")
  p <- welfare_measure(p, deflate = "both", name = "defl_pc")
  expect_equal(p$real_pc, p$pcexp)
  expect_equal(p$defl_pc, p$total / p$hhsize / p$def_spa / p$def_temp)
  nom <- spc_indices(p, by = "country", indices = "fgt0", se = "none")
  rea <- spc_indices(p, by = "country", welfare = "real_pc",
                     indices = "fgt0", se = "none")
  expect_false(isTRUE(all.equal(as.data.frame(nom)$fgt0_2021,
                                as.data.frame(rea)$fgt0_2021)))
  expect_true(all(as.data.frame(rea)$fgt0_2021 >= 0 &
                    as.data.frame(rea)$fgt0_2021 <= 1))
})

make_link_inputs <- function() {
  p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
  u <- unique(as.data.frame(sig)[, c("country", "region")])
  u$region_id <- as.character(seq_len(nrow(u)))
  set.seed(3)
  eff <- do.call(rbind, lapply(c("mu1", "mu2", "sigma1", "sigma2", "theta"),
    function(pa) data.frame(parameter = pa, region_id = u$region_id,
                            estimate = seq(-0.3, 0.3,
                                           length.out = nrow(u)),
                            se = 0.05, stringsAsFactors = FALSE)))
  eff$lower <- eff$estimate - 1.96 * eff$se
  eff$upper <- eff$estimate + 1.96 * eff$se
  rg <- structure(list(effects = eff,
                       parameters = data.frame(
                         region_id = u$region_id,
                         tau = seq(0.2, 0.5, length.out = nrow(u)))),
                  class = "mplpms_regional")
  list(sig = sig, rg = rg, map = u)
}

test_that("spc_link() sets Phase I and Phase II estimates side by side", {
  x <- make_link_inputs()
  reg <- spc_register(x$sig, top_n = 3)
  lk <- spc_link(x$sig, x$rg, register = reg, map = x$map, basis = "mean")
  expect_s3_class(lk, "spc_link")
  expect_equal(nrow(lk), nrow(reg))
  expect_true(all(c("watts_2018", "watts_2021", "watts_growth", "watts_S3",
                    "growth_rank_watts", "mu1_effect", "mu1_pct", "tau",
                    "tau_quartile", "sigma_quartile", "reading",
                    "persistent_poverty", "rising_poverty") %in% names(lk)))
  # values come from the right unit
  s <- as.data.frame(x$sig)
  s <- s[s$index == "watts", ]
  j <- match(paste(lk$country, lk$region), paste(s$country, s$region))
  expect_equal(lk$watts_2021, s$value_2021[j])
  e <- x$rg$effects[x$rg$effects$parameter == "mu1", ]
  expect_equal(lk$mu1_effect, e$estimate[match(lk$region_id, e$region_id)])
  expect_equal(lk$mu1_pct, 100 * (exp(lk$mu1_effect) - 1))
  # reading follows the intervals of the mean effects (basis = "mean")
  neg <- lk$mu1_upper < 0 | lk$mu2_upper < 0
  expect_true(all(lk$reading[neg] == "structural"))
  pos <- !neg & (lk$mu1_lower > 0 | lk$mu2_lower > 0)
  expect_true(all(lk$reading[pos] == "higher-than-expected"))
  expect_true(all(lk$reading[!neg & !pos] == "compositional"))
  expect_true(all(lk$tau_quartile %in% 1:4))
  expect_output(print(lk), "flagged regions")
  # default flagged set: priority >= 2
  lk2 <- spc_link(x$sig, x$rg, map = x$map)
  expect_true(all(lk2$priority >= 2))
  # a region without a Phase II estimate
  m2 <- x$map[-1, ]
  u1 <- x$map[1, c("country", "region")]
  expect_warning(spc_link(x$sig, x$rg, units = u1, map = m2),
                 "without a Phase II")
  expect_error(spc_link(as.data.frame(x$sig), x$rg), "spc_signals")
  expect_error(spc_link(x$sig, list()), "mplpms_regional")
})

test_that("policy_map() reads Table 10 and maps flagged regions", {
  skip_if_not_installed("yaml")
  pm <- policy_map()
  expect_s3_class(pm, "spc_policy_map")
  expect_equal(nrow(pm), 9)
  expect_true(all(pm$trigger %in% .policy_triggers))
  expect_true(all(nzchar(pm$sdg)))
  expect_equal(pm$sdg[pm$id == "gender_credit"], "1, 5, 10")
  expect_output(print(pm), "9 rules")
  lk <- data.frame(country = c("MLI", "TGO", "NER"),
                   region = c("Kidal", "Savanes", "Tahoua"),
                   priority = c(3, 3, 1), growth_rank_watts = c(1, 9, 40),
                   growth_rank_sen = c(2, 1, 50),
                   persistent_poverty = c(FALSE, TRUE, FALSE),
                   reading = c("structural", "compositional", NA),
                   tau_quartile = c(1, 4, 2), sigma_quartile = c(2, 4, 1))
  out <- policy_map(lk)
  rules <- function(u) out$rule[out$unit == u]
  expect_setequal(rules("Kidal (MLI)"),
                  c("poverty_growth_remote", "calendar_disbursement",
                    "dependence_weak", "structural_investment"))
  expect_setequal(rules("Savanes (TGO)"),
                  c("poverty_growth_remote", "persistent_poverty_lean_season",
                    "calendar_disbursement", "urban_rural_markets",
                    "dependence_strong"))
  expect_setequal(rules("WAEMU (bloc)"), c("education_margin",
                                           "gender_credit"))
  expect_output(print(out), "unit-instrument pairs")
  expect_error(policy_map(data.frame(a = 1)), "country")
  # an edited file
  f <- tempfile(fileext = ".yaml")
  yaml::write_yaml(list(bloc = "TEST", rules = list(list(
    id = "x", finding = "f", trigger = "priority3", target = "t",
    instrument = "i", lead_actor = "a", indicator = "ind", sdg = 1))), f)
  o2 <- policy_map(lk, policy = f)
  expect_equal(o2$unit, c("Kidal (MLI)", "Savanes (TGO)"))
  yaml::write_yaml(list(rules = list(list(
    id = "x", finding = "f", trigger = "sometimes", target = "t",
    instrument = "i", lead_actor = "a", indicator = "ind", sdg = 1))), f)
  expect_error(read_policy_map(f), "unknown trigger")
  yaml::write_yaml(list(rules = list(list(id = "x"))), f)
  expect_error(read_policy_map(f), "lacks")
  expect_error(read_policy_map(tempfile()), "not found")
})

test_that("the Section 5.2.5 example of ?limitations runs", {
  p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  tab <- spc_indices(p, indices = c("fgt0", "watts"))
  sig <- spc_signals(tab, calibrated = TRUE, fdr = TRUE)
  expect_true(all(c("S2cal_2021", "q_S2_2021") %in% names(sig)))
  s <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
                  year = rep(c(2018, 2021, 2024, 2027), 3),
                  value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30, 0.30,
                            0.50, 0.49, 0.50, 0.51), se = 0.01)
  sq <- spc_limits_sequential(s, method = "cusum",
                              baseline_profiles = c(2018, 2021))
  expect_s3_class(sq, "spc_sequential")
})

# ---------------------------------------------------------------------------
# Independent audit of P5/P6 (02_Methods-notes/AUDIT_P5_P6.md)

test_that("design degrees of freedom are clusters minus strata per domain", {
  p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  tab <- spc_indices(p, indices = c("gini", "fgt0", "watts"))
  l <- attr(tab, "long")
  expect_true("df" %in% names(l))
  pp <- as.data.frame(p)
  key <- paste(pp$country, pp$region, pp$year)
  hand <- tapply(seq_len(nrow(pp)), key, function(i)
    max(1, length(unique(paste(pp$strata[i], pp$cluster[i]))) -
          length(unique(pp$strata[i]))))
  expect_equal(l$df, as.numeric(hand[paste(l$country, l$region, l$year)]))
  # Atkinson, GE and Watts use the households with positive welfare only
  expect_equal(l$df[l$index == "watts"], l$df[l$index == "gini"])
  # country and bloc domains pool their clusters and strata
  tc <- attr(spc_indices(p, by = "country", indices = "fgt0"), "long")
  i <- pp$country == tc$country[1] & pp$year == tc$year[1]
  expect_equal(tc$df[1], length(unique(paste(pp$strata[i], pp$cluster[i]))) -
                 length(unique(pp$strata[i])))
  # legacy tables keep their published layout (no df column)
  lg <- attr(spc_indices(p, by = "country", legacy = TRUE), "long")
  expect_identical(names(lg), c("country", "year", "index", "value", "se",
                                "n", "pop"))
  # se = "none": no df
  expect_true(all(is.na(attr(spc_indices(p, indices = "gini", se = "none"),
                             "long")$df)))
})

test_that("confint() uses t quantiles on the design degrees of freedom", {
  p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  tab <- spc_indices(p, indices = c("gini", "fgt0"))
  ci <- confint(tab)
  expect_equal(ci$q, qt(0.975, ci$df))
  expect_equal(ci$lower, ci$value - qt(0.975, ci$df) * ci$se)
  expect_equal(ci$upper, ci$value + qt(0.975, ci$df) * ci$se)
  cn <- confint(tab, quantile = "normal", level = 0.9)
  expect_equal(cn$q, rep(qnorm(0.95), nrow(cn)))
  expect_true(all(ci$upper - ci$lower >= cn$upper - cn$lower, na.rm = TRUE))
  expect_true(all(ci$q > cn$q))
  expect_setequal(unique(confint(tab, parm = "gini")$index), "gini")
  expect_error(confint(tab, parm = "theil"), "not in")
  # a table without df (built before the df column existed): normal
  tb2 <- tab
  l2 <- attr(tb2, "long"); l2$df <- NULL; attr(tb2, "long") <- l2
  expect_equal(confint(tb2)$q, rep(qnorm(0.975), nrow(l2)))
  lg <- confint(spc_indices(p, by = "country", legacy = TRUE))
  expect_true(all(is.na(lg$lower)))
})

test_that("calibrated flags use Welch-Satterthwaite t references", {
  p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  tab <- spc_indices(p, by = "country", indices = c("gini", "fgt0"))
  sg <- spc_signals(tab, fdr = FALSE)
  sn <- spc_signals(tab, fdr = FALSE, quantile = "normal")
  expect_identical(attr(sg, "quantile"), "t")
  d <- as.data.frame(sg)
  dn <- as.data.frame(sn)
  # S3*: Welch-Satterthwaite df of I2 - I1
  s1 <- d$se_2018; s2 <- d$se_2021
  dfw <- (s1^2 + s2^2)^2 / (s1^4 / d$df_2018 + s2^4 / d$df_2021)
  expect_equal(d$change_df, dfw)
  expect_equal(d$p_S3, pt(d$change / d$change_se, dfw, lower.tail = FALSE))
  expect_equal(dn$p_S3, pnorm(dn$change / dn$change_se, lower.tail = FALSE))
  expect_true(all(is.infinite(dn$change_df)))
  # S2*: I_r - CL with an estimated (mean) centre line, by hand
  g <- d[d$index == "gini", ]
  R <- nrow(g); a <- 1 / R
  v <- g$se_2021^2
  V <- (1 - a)^2 * v + (sum(a^2 * v) - a^2 * v)
  den <- ((1 - a)^2 * v)^2 / g$df_2021 +
    (sum((a^2 * v)^2 / g$df_2021) - (a^2 * v)^2 / g$df_2021)
  expect_equal(g$df_S2_2021, V^2 / den)
  expect_equal(g$p_S2_2021, pt((g$value_2021 - g$centre_2021) / sqrt(V),
                               V^2 / den, lower.tail = FALSE))
  expect_equal(g$ucl_2021, g$centre_2021 + qt(0.95, V^2 / den) * sqrt(V))
  # the t reference is more conservative than the normal one
  up <- d$change > 0
  expect_true(all(d$p_S3[up] >= dn$p_S3[up]))
  expect_lte(sum(d$S3cal, na.rm = TRUE), sum(dn$S3cal, na.rm = TRUE))
  # the median centre line uses the unit's own df
  sm <- as.data.frame(spc_signals(tab, centre = "median"))
  expect_equal(sm$df_S2_2021, sm$df_2021)
  expect_output(print(sg), "t on design df")
  # legacy signals are unchanged: no df columns, no quantile attribute
  lg <- spc_signals(spc_indices(p, by = "country", legacy = TRUE))
  expect_false(any(grepl("df", names(lg))))
  expect_null(attr(lg, "quantile"))
  # chart intervals and ticks use the same references
  pc <- plot_control_chart(sg, "gini", 2021)
  pd <- pc$data
  expect_equal(pd$hi - pd$value, qt(0.975, pd$df) * pd$se)
})

test_that("rotated copulas of VineCopula keep the sign of tau", {
  expect_equal(.cop_tau("clayton", 90, -2), -0.5)
  expect_equal(.cop_tau("clayton", 270, 2), -0.5)
  expect_equal(.cop_tau("gumbel", 90, -2), -0.5)
  expect_equal(unname(.cop_tails("clayton", 90, -2)), c(0, 0))
  skip_if_not_installed("VineCopula")
  set.seed(21)
  n <- 1200
  a <- r_clayton(n, 2)
  pit <- data.frame(region_id = "A", u1 = 1 - a[, 1], u2 = a[, 2],
                    weight = 1)          # Clayton rotated 90 degrees
  le <- local_copula(pit, engine = "VineCopula", families = "clayton")
  expect_true(le$rotation %in% c(90, 270))
  expect_gt(le$par, 0)
  expect_equal(le$tau, -0.5, tolerance = 0.08)
  expect_equal(le$tau, VineCopula::BiCopPar2Tau(23, -le$par),
               tolerance = 1e-6)
})

test_that("the grid engine reports the Gaussian AIC, not independence", {
  set.seed(4)
  pit <- data.frame(region_id = "A", u1 = runif(400), u2 = runif(400),
                    weight = 1)
  lc <- local_copula(pit, engine = "grid")
  expect_identical(lc$family, "indep")
  expect_gt(lc$aic_gaussian, lc$aic)
  expect_equal(lc$delta_aic_gaussian, lc$aic_gaussian - lc$aic)
})

test_that("margin diagnostics label their KS p-values and keep the RNG", {
  set.seed(9)
  n <- 3000
  pit <- data.frame(u1 = runif(n), u2 = runif(n),
                    Residency = sample(c("Urban", "Rural"), n, TRUE))
  set.seed(1); x <- runif(2)
  set.seed(1)
  md <- margin_diagnostics(pit, by = "residency", n_ks = 500)
  expect_identical(runif(2), x)
  expect_match(md$note, "nominal")
  expect_output(print(md), "conservative")
  expect_identical(.margin_npar("BE"), 2L)
  expect_identical(.margin_npar("DAGUM"), 3L)
  expect_identical(.margin_npar("TW"), 3L)
})

test_that("subsample weights carry the inverse second-phase fractions", {
  p <- as_profile(waemu_synthetic)
  set.seed(3); x <- runif(1)
  set.seed(3)
  s <- subsample_profile(p, 700, seed = 5)
  expect_identical(runif(1), x)                  # session RNG restored
  s0 <- subsample_profile(p, 700, seed = 5, rescale = FALSE)
  expect_identical(s$cluster, s0$cluster)        # the same clusters
  g <- paste(p$country, p$year, p$region_id)
  gs <- paste(s$country, s$year, s$region_id)
  ncl <- tapply(p$cluster, g, function(v) length(unique(v)))
  kcl <- tapply(s$cluster, gs, function(v) length(unique(v)))
  fac <- as.numeric((ncl[names(kcl)] / kcl)[gs])
  expect_equal(s$weight, s0$weight * fac)
  a <- attr(s, "subsample")
  expect_true(a$rescaled)
  expect_equal(a$weight_factor, range(fac))
  # the weighted subsample represents the population of every group
  expect_equal(sum(s$weight), sum(p$weight), tolerance = 0.2)
})

test_that("design_bootstrap() resamples a subsample within its groups", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(23)
  # 6 regions x 2 strata (milieu) x 8 clusters of 12 households
  reg <- rep(1:6, each = 2 * 8 * 12)
  mil <- rep(rep(1:2, each = 8 * 12), 6)
  cl <- rep(seq_len(6 * 2 * 8), each = 12)
  n <- length(reg)
  u <- rnorm(max(cl), sd = 0.3)[cl]
  z1 <- rnorm(n); z2 <- 0.5 * z1 + sqrt(0.75) * rnorm(n)
  d <- data.frame(food = exp(12 + u + 0.5 * z1), nonfood = exp(11 + u + 0.5 * z2),
                  x1 = rnorm(n), cluster = cl, strata = paste(reg, mil),
                  region_id = as.character(reg), country = "AAA", year = 2018,
                  weight = 1)
  f <- mplpms_formula(d, mean_covariates = "x1", disp_covariates = character(),
                      country_re = FALSE, region_smooth = "none")
  # a 1/4 subsample keeps 4 of the 16 clusters of a region: many of the
  # region x milieu strata keep one cluster
  db <- design_bootstrap(d, formula = f, B = 3, cores = 1, n = n / 4,
                         recode = "none", seed = 2)
  expect_match(db$settings$boot_strata, "subsample groups")
  expect_equal(db$settings$lonely_share, 0)
  expect_equal(db$settings$strata, 6)
  # on the full sample the design strata are used
  ss <- subsample_profile(d, n / 4, seed = 2)
  expect_gt(mean(table(unique(ss[, c("strata", "cluster")])$strata) == 1), 0.2)
})

test_that("endog_check() measures the cluster component that biases rho", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  # no household-level endogeneity, but a cluster factor raises both
  # education and consumption: the leave-one-out instrument is invalid
  set.seed(11)
  n <- 3000
  cl <- rep(1:300, each = 10)
  zc <- rnorm(300)[cl]
  ed <- as.integer(0.8 * zc + rnorm(n) > 0)
  d <- data.frame(food = exp(12 + 0.3 * ed + 0.3 * zc + 0.5 * rnorm(n)),
                  cluster = cl, educ = ed, x = rnorm(n), weight = 1)
  ec <- endog_check(d, outcome = "food", endog = "educ", covariates = "x")
  t <- ec$table
  expect_lt(t$rho_upper, 0)                      # spurious negative rho
  expect_gt(t$effect, 100)                       # true effect: +35%
  expect_gt(t$outcome_icc, 0.15)
  expect_output(print(ec), "Caution")
  # without the cluster factor the diagnostic is near 0 and silent
  d$food <- exp(12 + 0.3 * ed + 0.5 * rnorm(n))
  e0 <- endog_check(d, outcome = "food", endog = "educ", covariates = "x")
  expect_lt(abs(e0$table$outcome_icc), 0.05)
  expect_false(any(grepl("Caution", capture.output(print(e0)))))
  expect_error(endog_check(d, endog = "educ", margin = "DAGUM"),
               "two-parameter")
})

test_that("ICC estimator and the raw education code", {
  set.seed(2)
  cl <- rep(1:400, each = 8)
  r <- rnorm(400, sd = sqrt(0.3))[cl] + rnorm(3200, sd = sqrt(0.7))
  expect_equal(.anova_icc(r, cl), 0.3, tolerance = 0.06)
  expect_lt(abs(.anova_icc(rnorm(3200), cl)), 0.03)
  expect_true(is.na(.anova_icc(1:3, c(1, 1, 1))))
  # pre-school (code 2) is "None" in heduc2
  expect_equal(.endog_binary(data.frame(heduc = c(1, 2, 3, 9)), "education"),
               c(0, 0, 1, 1))
})

test_that("dependence_shift() keeps the common year effect of any year column", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(31)
  n <- 2400
  reg <- sample(1:6, n, TRUE)
  yr <- sample(c(2018, 2021), n, TRUE)
  # a common rise of 0.3 (atanh scale) plus 0.5 in regions 1-3
  eta <- 0.3 + 0.3 * (yr == 2021) + ifelse(reg <= 3 & yr == 2021, 0.5, 0)
  rho <- tanh(eta)
  z1 <- rnorm(n); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)
  d <- data.frame(food = exp(12 + 0.5 * z1), nonfood = exp(11 + 0.6 * z2),
                  region_id = as.character(reg), country = "AAA",
                  region = paste0("R", reg), annee = yr, x1 = rnorm(n),
                  weight = 1, cluster = seq_len(n))
  ds <- dependence_shift(d, year = "annee",
                         mean_covariates = c("annee", "x1"),
                         disp_covariates = "annee", region_smooth = "re",
                         recode = "none", keep_fit = FALSE)
  r <- ds$regions
  lo <- r$region_id %in% c("4", "5", "6")
  expect_equal(mean(r$deta[lo]), 0.3, tolerance = 0.5)  # within 0.15
  expect_gt(min(r$deta[!lo]), max(r$deta[lo]))
})

test_that("spc_link() reads mean and scale effects and ranks growth rates", {
  x <- make_link_inputs()
  e <- x$rg$effects
  # a region whose only significant effect is a larger food dispersion
  id1 <- x$map$region_id[1]
  e$estimate[e$region_id == id1] <- 0
  e$estimate[e$region_id == id1 & e$parameter == "sigma1"] <- 0.3
  e$lower <- e$estimate - 1.96 * e$se
  e$upper <- e$estimate + 1.96 * e$se
  x$rg$effects <- e
  u1 <- x$map[1, c("country", "region")]
  lk <- spc_link(x$sig, x$rg, units = u1, map = x$map)
  expect_identical(lk$reading, "structural")
  expect_identical(lk$reading_effects, "sigma1+")
  expect_identical(attr(lk, "basis"), "mean_scale")
  lm1 <- spc_link(x$sig, x$rg, units = u1, map = x$map, basis = "mean")
  expect_identical(lm1$reading, "compositional")
  expect_identical(lm1$reading_effects, "")
  # every reading follows its effects
  la <- spc_link(x$sig, x$rg, register = spc_register(x$sig, top_n = 3),
                 map = x$map)
  adv <- la$mu1_upper < 0 | la$mu2_upper < 0 | la$sigma1_lower > 0 |
    la$sigma2_lower > 0
  fav <- la$mu1_lower > 0 | la$mu2_lower > 0
  expect_true(all(la$reading[adv] == "structural"))
  expect_true(all(la$reading[!adv & fav] == "higher-than-expected"))
  expect_true(all(la$reading[!adv & !fav] == "compositional"))
  # growth ranks: by the growth rate (Table 4) unless rank_by = "change"
  s <- as.data.frame(x$sig)
  w <- s[s$index == "watts", ]
  j <- match(paste(la$country, la$region), paste(w$country, w$region))
  expect_equal(la$growth_rank_watts,
               rank(-w$growth, na.last = "keep", ties.method = "min")[j])
  lc <- spc_link(x$sig, x$rg, register = spc_register(x$sig, top_n = 3),
                 map = x$map, rank_by = "change")
  expect_equal(lc$growth_rank_watts,
               rank(-w$change, na.last = "keep", ties.method = "min")[j])
})

test_that("a policy file cannot run R code", {
  skip_if_not_installed("yaml")
  f <- tempfile(fileext = ".yaml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("rules:",
               "  - id: !expr options(regionspc_audit_test = TRUE)",
               "    finding: f", "    trigger: flagged", "    target: t",
               "    instrument: i", "    lead_actor: a", "    indicator: x",
               "    sdg: [1]"), f)
  op <- options(yaml.eval.expr = TRUE, regionspc_audit_test = NULL)
  on.exit(options(op), add = TRUE)
  pm <- suppressWarnings(read_policy_map(f))
  expect_null(getOption("regionspc_audit_test"))
  expect_match(pm$id, "options(regionspc_audit_test", fixed = TRUE)
  writeLines(c("rules:", "  - id: x", "    finding: f",
               "    trigger: [flagged, bloc]", "    target: t",
               "    instrument: i", "    lead_actor: a", "    indicator: x",
               "    sdg: [1]"), f)
  expect_error(read_policy_map(f), "unknown trigger")
})
