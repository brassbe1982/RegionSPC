# Layer 8: MPLPMS (Phase II copula regression)

# a legacy-style household table with raw EHCVM codes
legacy_like <- function(n = 400, regions = c("48", "63", "65", "1")) {
  set.seed(42)
  r <- sample(regions, n, replace = TRUE)
  data.frame(NAME_2 = paste0("Region", r), GID_0 = "BFA", region_2 = r,
             year = sample(c(2018, 2021), n, TRUE), hhweight = runif(n, 50, 700),
             grappe = sample(1:40, n, TRUE), milieu = sample(1:2, n, TRUE),
             vague = sample(1:2, n, TRUE), dali = exp(rnorm(n, 13)),
             dnal = exp(rnorm(n, 12.5)), dtot = 1, hhsize = sample(1:9, n, TRUE),
             zref = 194628.8, hgender = sample(1:2, n, TRUE),
             hage = sample(20:80, n, TRUE), hmstat = sample(1:7, n, TRUE),
             hreligion = sample(1:5, n, TRUE), halfab = sample(0:1, n, TRUE),
             heduc = sample(1:9, n, TRUE), hdiploma = sample(0:10, n, TRUE),
             hhandig = sample(0:1, n, TRUE), hactiv7j = sample(1:5, n, TRUE),
             hactiv12m = sample(1:3, n, TRUE),
             hbranch = as.character(sample(1:11, n, TRUE)),
             stringsAsFactors = FALSE)
}

test_that("mplpms_formula() builds the five equations of Table 6", {
  f <- mplpms_formula(xt = list(nb = list(a = 2L, b = 1L)))
  expect_s3_class(f, "mplpms_formula")
  expect_named(f, c("mu1", "mu2", "sigma1", "sigma2", "theta"))
  txt <- vapply(f, function(x) paste(deparse(x, 500L), collapse = ""), "")
  expect_equal(txt[["mu1"]], paste(
    "food ~ as.factor(year) + as.factor(wave) + Residency +",
    "s(country, bs = \"re\") + s(region_id, bs = \"mrf\", xt = xt) +",
    "hgender2 + s(hage) + hmstat4 + hreligion2 + heduc2 + LiteracyStat +",
    "hdiploma2 + hhandig2 + hSectEconAct + hOccupStat7D3 + hOccupStat12M +",
    "hhsize"))
  expect_equal(txt[["sigma1"]], paste(
    "~as.factor(year) + as.factor(wave) + Residency +",
    "s(country, bs = \"re\") + s(region_id, bs = \"mrf\", xt = xt)"))
  expect_identical(f$sigma2, f$sigma1)
  expect_equal(environment(f$mu1)$xt, list(nb = list(a = 2L, b = 1L)))
  # the default adjacency is queen contiguity with the island fix
  f0 <- mplpms_formula()
  expect_length(environment(f0$mu1)$xt$nb, 103)
  expect_output(print(f), "five equations")
})

test_that("mplpms_formula() adapts to a generic bloc profile", {
  p <- as_profile(waemu_synthetic)
  expect_message(
    f <- mplpms_formula(p, region_smooth = "re", region = "region"),
    "dropped")
  s <- attr(f, "settings")
  expect_true(all(c("hgender2", "Residency") %in% s$dropped))
  expect_true(all(c("year", "hhsize", "hage") %in% s$mean_covariates))
  txt <- paste(deparse(f$mu1, 500L), collapse = "")
  expect_match(txt, "s(region, bs = \"re\")", fixed = TRUE)
  expect_match(txt, "s(hage)", fixed = TRUE)
  f2 <- suppressMessages(mplpms_formula(p, mean_covariates = c("year", "hage"),
                       disp_covariates = character(), region_smooth = "none",
                       age_smooth = FALSE, country_re = FALSE))
  expect_equal(paste(deparse(f2$mu2, 500L), collapse = ""),
               "nonfood ~ as.factor(year) + hage")
  expect_equal(paste(deparse(f2$theta, 500L), collapse = ""), "~1")
  expect_error(mplpms_formula(p, response = c("a", "b")), "not found")
})

test_that("mplpms_adjacency() links Bolama to its nearest region", {
  # on the open layer Bolama (63) touches Quinara (60): no island to link
  a <- mplpms_adjacency()
  expect_length(a$islands, 0)
  expect_equal(nrow(a$island_links), 0)
  expect_equal(a$xt$nb[["63"]], 60L)
  expect_equal(sum(lengths(a$xt$nb)) / 2, 234)
  # without Quinara, Bolama is an island and is linked to the nearest region
  g <- bloc_geometry()
  g <- g[g$region_id != 60, ]
  a1 <- mplpms_adjacency(g)
  expect_length(a1$islands, 0)
  expect_equal(a1$island_links$island, "63")
  j <- a1$island_links$linked_to
  expect_true(j %in% a1$ids[a1$xt$nb[["63"]]])
  expect_true(match("63", a1$ids) %in% a1$xt$nb[[j]])
  a0 <- mplpms_adjacency(g, islands = "none")
  expect_equal(a0$islands, "63")
  expect_equal(sum(lengths(a1$xt$nb)) / 2, sum(lengths(a0$xt$nb)) / 2 + 1)
})

test_that("the built-in legacy graph is the scrambled WAEMU.polys graph", {
  nb <- RegionSPC:::.waemu_legacy_nb
  expect_equal(names(nb), as.character(1:103))
  expect_equal(sum(lengths(nb)) / 2, 231)
  # symmetric
  expect_true(all(unlist(lapply(seq_along(nb), function(i)
    vapply(nb[[i]], function(j) i %in% nb[[j]], logical(1))))))
  # it shares only 31 links with true queen contiguity (finding A9)
  q <- region_adjacency()$xt$nb
  key <- function(l) unlist(lapply(seq_along(l), function(i)
    paste(pmin(i, l[[i]]), pmax(i, l[[i]]))))
  expect_equal(length(intersect(unique(key(nb)), unique(key(q)))), 31)
})

test_that("weights are normalised, raw or unit", {
  d <- legacy_like()
  p <- legacy_profile(d)
  f <- suppressMessages(mplpms_formula(p, xt = list(nb = RegionSPC:::.waemu_legacy_nb)))
  setup <- function(w) RegionSPC:::.mplpms_setup(p, f, w, "legacy", NULL,
                                                 FALSE, "region_id",
                                                 "country")$data
  expect_equal(mean(setup("normalised")$.mplpms_w), 1)
  expect_equal(setup("raw")$.mplpms_w, p$weight)
  expect_equal(unique(setup("none")$.mplpms_w), 1)
  expect_equal(setup("normalised")$.mplpms_w, p$weight / mean(p$weight))
})

test_that("legacy = TRUE wires raw weights, legacy recodes and the legacy graph", {
  d <- legacy_like()
  p <- legacy_profile(d)
  leg <- suppressMessages(RegionSPC:::.mplpms_setup(
    p, NULL, "raw", "legacy", NULL, TRUE, "region_id", "country"))
  cor <- suppressMessages(RegionSPC:::.mplpms_setup(
    p, NULL, "normalised", "auto", NULL, FALSE, "region_id", "country"))
  expect_identical(leg$xt, list(nb = RegionSPC:::.waemu_legacy_nb))
  expect_equal(leg$recode, "legacy")
  expect_equal(cor$recode, "ehcvm")
  expect_equal(leg$data$.mplpms_w, p$weight)
  expect_equal(mean(cor$data$.mplpms_w), 1)
  # corrected mode: the open-layer graph restricted to the 4 regions present
  # (P10); legacy mode keeps the full 103-region legacy graph
  expect_setequal(names(cor$xt$nb), c("1", "48", "63", "65"))
  expect_true(all(lengths(cor$xt$nb) > 0))
  expect_length(leg$xt$nb, 103)
  # finding A7: CEPE (code 1) and BAC (code 5) swap between the modes
  i1 <- which(p$hdiploma == 1)[1]
  i5 <- which(p$hdiploma == 5)[1]
  expect_equal(as.character(leg$data$hdiploma2[i1]), "AtMostHigh Sch. Cert.")
  expect_equal(as.character(cor$data$hdiploma2[i1]), "AtMostElemt Sch. Cert.")
  expect_equal(as.character(leg$data$hdiploma2[i5]), "AtMostElemt Sch. Cert.")
  expect_equal(as.character(cor$data$hdiploma2[i5]), "AtMostHigh Sch. Cert.")
  expect_equal(levels(cor$data$hdiploma2)[1], "None")
  expect_equal(levels(cor$data$hreligion2)[1], "None")
  expect_equal(levels(leg$data$region_id), as.character(1:103))
  # the s() terms call the registered neighbour structure
  txt <- paste(deparse(leg$fl[[3]], 500L), collapse = "")
  expect_match(txt, "RegionSPC:::.mplpms_get_xt", fixed = TRUE)
  key <- sub(".*\\.mplpms_get_xt\\(\"([^\"]+)\"\\).*", "\\1", txt)
  expect_identical(RegionSPC:::.mplpms_get_xt(key), leg$xt)
  expect_error(RegionSPC:::.mplpms_get_xt("nope"), "not registered")
  # unknown regions are refused
  p2 <- p
  p2$region_id[1] <- 999L
  expect_error(suppressMessages(RegionSPC:::.mplpms_setup(
    p2, NULL, "raw", "legacy", NULL, TRUE, "region_id", "country")),
    "neighbour list")
})

test_that("fit_cache() evaluates once and reads back", {
  d <- file.path(tempdir(), "mplpms-cache-test")
  on.exit(unlink(d, recursive = TRUE))
  n <- 0
  v1 <- fit_cache("a/b key", {n <- n + 1; 1:3}, dir = d)
  v2 <- fit_cache("a/b key", {n <- n + 1; 1:3}, dir = d)
  expect_equal(v1, v2)
  expect_equal(n, 1)
  expect_true(file.exists(fit_cache_path("a/b key", d)))
  expect_match(basename(fit_cache_path("a/b key", d)), "^a_b_key[.]rds$")
  fit_cache("a/b key", {n <- n + 1; 4}, dir = d, refresh = TRUE)
  expect_equal(n, 2)
  expect_equal(fit_cache("a/b key", 0, dir = d), 4)
})

test_that("fit_cache() invalidates on its inputs and writes atomically (audit)", {
  # the key alone cannot see a change of data or settings: 'depends' does
  d <- file.path(tempdir(), "mplpms-cache-dep")
  on.exit(unlink(d, recursive = TRUE))
  n <- 0
  x <- 1:5
  v1 <- fit_cache("k", {n <- n + 1; sum(x)}, dir = d, depends = x)
  v2 <- fit_cache("k", {n <- n + 1; sum(x)}, dir = d, depends = x)
  expect_equal(c(v1, v2, n), c(15, 15, 1))
  x <- 1:6
  v3 <- fit_cache("k", {n <- n + 1; sum(x)}, dir = d, depends = x)
  expect_equal(c(v3, n), c(21, 2))
  expect_false(identical(fit_cache_path("k", d, depends = 1:5),
                         fit_cache_path("k", d, depends = 1:6)))
  expect_match(basename(fit_cache_path("k", d, depends = x)),
               "^k_[0-9a-f]{12}[.]rds$")
  expect_length(list.files(d, "[.]rds$"), 2)
  expect_length(list.files(d, "tmp"), 0)          # no temporary file left
  # refresh overwrites an existing file and the new value is read back
  fit_cache("k", 99, dir = d, depends = x, refresh = TRUE)
  expect_equal(fit_cache("k", stop("not evaluated"), dir = d, depends = x),
               99)
  # the fingerprint is a stable function of the value (not of the session
  # or R version): a fixed reference value
  expect_identical(RegionSPC:::.hash_object(list(a = 1:3, b = "x")),
                   "059d9741a232dfb77f5dc70c447e71cf")
  expect_identical(RegionSPC:::.hash_object(data.frame(a = 1:2)),
                   RegionSPC:::.hash_object(data.frame(a = 1:2)))
})

test_that("neighbour structures are registered under content keys (audit)", {
  reg <- RegionSPC:::.mplpms_registry
  xt1 <- list(nb = list(a = 2L, b = 1L))
  xt2 <- list(nb = list(a = 2L, b = c(1L, 3L), c = 2L))
  k1 <- RegionSPC:::.register_xt(xt1)
  n0 <- length(ls(reg))
  expect_identical(RegionSPC:::.register_xt(xt1), k1)   # no duplicate entry
  expect_equal(length(ls(reg)), n0)
  k2 <- RegionSPC:::.register_xt(xt2)
  expect_false(identical(k1, k2))
  # interleaved registrations never overwrite each other
  expect_identical(RegionSPC:::.mplpms_get_xt(k1), xt1)
  expect_identical(RegionSPC:::.mplpms_get_xt(k2), xt2)
  expect_identical(RegionSPC:::.register_xt(xt1), k1)
  expect_identical(RegionSPC:::.mplpms_get_xt(k2), xt2)
  expect_match(k1, "^xt_[0-9a-f]{16}$")
})

test_that("raw weights outside legacy mode are refused politely; NA weights dropped", {
  d <- legacy_like()
  p <- legacy_profile(d)
  skip_if_not_installed("GJRM")
  expect_warning(expect_error(mplpms(p, formula = "bad", weights = "raw"),
                              "formula"), "A6")
  expect_no_warning(expect_error(mplpms(p, formula = "bad", legacy = TRUE),
                                 "formula"))
  f <- suppressMessages(mplpms_formula(
    p, xt = list(nb = RegionSPC:::.waemu_legacy_nb)))
  p2 <- p
  p2$weight[1:3] <- NA
  expect_message(s <- RegionSPC:::.mplpms_setup(p2, f, "normalised", "legacy",
                                                NULL, FALSE, "region_id",
                                                "country"), "3 household")
  expect_equal(nrow(s$data), nrow(p) - 3)
  expect_equal(mean(s$data$.mplpms_w), 1)
  # without weights the missing weights do not matter
  s0 <- RegionSPC:::.mplpms_setup(p2, f, "none", "legacy", NULL, FALSE,
                                  "region_id", "country")
  expect_equal(nrow(s0$data), nrow(p))
})

# a gjrm-like object for the regularity checks
fake_fit <- function(theta, BivD, nCa = 1) {
  list(fit = list(hessian = diag(2), gradient = c(0, 0), converged = TRUE),
       theta = theta, BivD = BivD, VC = list(nCa = nCa))
}

test_that("is_regular() judges the boundary on the tau scale (audit)", {
  skip_if_not_installed("GJRM")
  # a Clayton fit with weak but clear dependence (tau = 0.085) is regular;
  # the old rule (within 1% of a theta span of 28) called it a boundary fit
  r <- is_regular(fake_fit(rep(0.186, 20), "C0"))
  expect_true(r$regular)
  expect_equal(r$boundary_share, 0)
  expect_equal(r$tau_range, rep(0.186 / 2.186, 2))
  # moderate Joe and Gumbel dependence
  expect_true(is_regular(fake_fit(rep(1.2, 5), "G0"))$regular)
  expect_true(is_regular(fake_fit(rep(1.25, 5), "J0", nCa = 6))$regular)
  # the independence edge of a one-sided family
  expect_false(is_regular(fake_fit(rep(0.01, 5), "C0"))$regular)
  # theta beyond the value where GJRM::theta2tau() truncates it
  expect_equal(is_regular(fake_fit(c(rep(1, 9), 40), "C0"),
                          max_boundary_share = 0.2)$boundary_share, 0.1)
  # AMH cannot reach tau = 1/3: theta near 1 is its boundary
  expect_false(is_regular(fake_fit(rep(0.999, 5), "AMH"))$regular)
  expect_true(is_regular(fake_fit(rep(0.5, 5), "AMH"))$regular)
  expect_false(is_regular(fake_fit(rep(0.99, 5), "FGM"))$regular)
  # Gaussian: moderate rho is regular, the GJRM cap tanh(8.75) is not
  expect_true(is_regular(fake_fit(rep(0.6, 5), "N"))$regular)
  expect_false(is_regular(fake_fit(rep(tanh(8.75), 5), "N"))$regular)
  expect_equal(RegionSPC:::.tau_bounds("C90"), c(-1, 0))
  expect_equal(RegionSPC:::.tau_bounds("AMH")[2], 1 / 3)
  # PD and gradient checks
  bad <- fake_fit(rep(0.6, 5), "N")
  bad$fit$hessian <- diag(c(1, -1))
  expect_false(is_regular(bad)$pd)
  bad <- fake_fit(rep(0.6, 5), "N")
  bad$fit$gradient <- c(0, 2)
  expect_false(is_regular(bad)$grad_ok)
})

test_that("comparison tables rank regular fits first (audit)", {
  tab <- data.frame(model = c("a", "b", "c", "d", "e"),
                    AIC = c(100, 90, NA, 95, 80),
                    regular = c(TRUE, FALSE, TRUE, TRUE, FALSE))
  r <- RegionSPC:::.rank_table(tab)
  # an irregular fit never outranks a regular one, whatever its AIC
  expect_equal(r$model, c("d", "a", "c", "e", "b"))
  expect_equal(r$delta_AIC, c(0, 5, NA, -15, -5))
  expect_equal(r$rank, 1:5)
  # no regular fit: relative to the best fit
  r2 <- RegionSPC:::.rank_table(tab[c(2, 5), ])
  expect_equal(r2$model, c("e", "b"))
  expect_equal(r2$delta_AIC, c(0, 10))
})

# Fitted models -------------------------------------------------------------

sim_fit <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      set.seed(2024)
      sim <- mplpms_simulate(n = 2000, n_regions = 12, ncol = 4, tau = 0.35)
      f <- mplpms_formula(sim$data, mean_covariates = c("year", "x1", "x2"),
                          disp_covariates = "year", country_re = FALSE,
                          xt = sim$adjacency)
      fit <- mplpms(sim$data, formula = f)
      cache <<- list(sim = sim, f = f, fit = fit)
    }
    cache
  }
})

test_that("mplpms() recovers tau and the regional effects", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  fit <- s$fit
  expect_s3_class(fit, "mplpms")
  expect_true(fit$regularity$regular)
  expect_equal(fit$settings$weights, "normalised")
  tab <- mplpms_table(list(sim = fit), n.sim = 100)
  expect_lt(abs(tab$tau - s$sim$truth$tau), 0.05)
  expect_true(tab$tau_lower < tab$tau && tab$tau < tab$tau_upper)
  expect_lt(abs(fit$fit$sigma1.a - s$sim$truth$sigma[1]), 0.05)
  reg <- mplpms_regional(fit, geometry = s$sim$geometry)
  tr <- s$sim$truth$effects
  for (p in c("mu1", "mu2")) {
    e <- reg$effects[reg$effects$parameter == p, ]
    expect_gt(cor(e$estimate, tr[[p]][match(e$region_id, tr$region_id)]),
              0.8)
  }
  expect_equal(sort(unique(reg$effects$parameter)),
               sort(c("mu1", "mu2", "sigma1", "sigma2", "theta")))
  expect_true(all(reg$effects$lower < reg$effects$upper))
  expect_equal(nrow(reg$parameters), 12)
  expect_true(all(abs(reg$parameters$tau - 0.35) < 0.1))
  pc <- reg$percent
  x1 <- pc[pc$parameter == "mu1" & pc$term == "x1", ]
  expect_equal(x1$percent, 100 * (exp(x1$estimate) - 1))
  expect_lt(abs(x1$estimate - 0.2), 0.05)
  # P12: the intercepts are log levels, not contrasts: no percentage effect
  # (it used to be 100 (exp(b) - 1), about 4e7 %), estimate and SE kept
  ic <- pc$term == "(Intercept)"
  expect_equal(sum(ic), 2)
  expect_true(all(is.na(as.matrix(pc[ic, c("percent", "percent_lower",
                                           "percent_upper")]))))
  expect_true(all(is.finite(pc$estimate[ic]) & is.finite(pc$se[ic])))
  expect_true(all(is.finite(as.matrix(pc[!ic, c("percent", "percent_lower",
                                                "percent_upper")]))))
  expect_output(print(reg), "intercepts are NA")
  # methods
  expect_equal(AIC(fit), -2 * as.numeric(logLik(fit)) +
                 2 * attr(logLik(fit), "df"))
  expect_equal(BIC(fit), -2 * as.numeric(logLik(fit)) +
                 log(2000) * attr(logLik(fit), "df"))
  expect_equal(nobs(fit), 2000)
  expect_output(print(fit), "N copula")
  expect_output(print(reg), "12 regions")
  expect_output(print(fit$regularity), "regular")
})

test_that("regional effects are matched by name, not by position", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  nb <- s$sim$adjacency$xt$nb
  perm <- c(7, 3, 12, 1, 9, 5, 11, 2, 10, 4, 8, 6)
  # the same graph with permuted names order (indices remapped)
  nb2 <- lapply(nb[perm], function(v) match(names(nb)[v], names(nb)[perm]))
  names(nb2) <- names(nb)[perm]
  f2 <- mplpms_formula(s$sim$data, mean_covariates = c("year", "x1", "x2"),
                       disp_covariates = "year", country_re = FALSE,
                       xt = list(nb = nb2))
  fit2 <- mplpms(s$sim$data, formula = f2)
  expect_equal(levels(fit2$data$region_id), names(nb)[perm])
  e1 <- mplpms_regional(s$fit)$effects
  e2 <- mplpms_regional(fit2)$effects
  for (p in c("mu1", "mu2", "theta")) {
    a <- e1[e1$parameter == p, ]
    b <- e2[e2$parameter == p, ]
    expect_equal(b$estimate[match(a$region_id, b$region_id)], a$estimate,
                 tolerance = 1e-3)
  }
  # mgcv received the neighbour list with names = factor levels; mgcv
  # matches regions by name (knot order differs across mgcv versions)
  sm <- RegionSPC:::.find_smooth(fit2$fit$gam3, "region_id")
  expect_setequal(levels(sm$knots), names(nb2))
  nb_names <- function(l) lapply(l, function(v) sort(names(l)[as.integer(v)]))
  expect_equal(nb_names(sm$xt$nb)[names(nb2)], nb_names(nb2))
})

test_that("mplpms_probs() matches GJRM::copula.prob()", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  fit <- s$fit
  pr <- mplpms_probs(fit, by = c("region", "year"))
  y1 <- mean(s$sim$data$food)
  y2 <- mean(s$sim$data$nonfood)
  for (i in c(3, 1500)) {
    nd <- fit$data[i, , drop = FALSE]
    cj <- GJRM::copula.prob(fit$fit, y1, y2, newdata = nd)
    ci <- GJRM::copula.prob(fit$fit, y1, y2, newdata = nd, joint = FALSE)
    expect_equal(pr$households$p_joint[i], unlist(cj)[[1]], tolerance = 1e-8)
    expect_equal(pr$households$p_indep[i], unlist(ci)[[1]], tolerance = 1e-8)
  }
  expect_equal(nrow(pr$regional), 24)
  expect_true(all(pr$regional$ratio > 1))  # positive dependence
  pl <- mplpms_probs(fit, "poverty_line")
  expect_equal(nrow(pl$regional), 12)
  cu <- mplpms_probs(fit, "custom", y1 = 1e9, y2 = 1e9, by = "none")
  expect_null(cu$regional)
  expect_true(all(cu$households$p_joint > 0.99))
  expect_error(mplpms_probs(fit, "custom"), "y1")
  expect_output(print(pr), "independence")
  p <- plot_mplpms_map(pr, "p_joint", geometry = s$sim$geometry, year = 2021)
  expect_s3_class(p, "ggplot")
  expect_error(plot_mplpms_map(pr, "p_joint", geometry = s$sim$geometry),
               "year")
})

test_that("smooth extractors and maps", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  reg <- mplpms_regional(s$fit, geometry = s$sim$geometry)
  for (p in c("tau", "sigma1", "effect_mu1", "effect_theta"))
    expect_s3_class(plot_mplpms_map(reg, p), "ggplot")
  expect_error(plot_mplpms_map(reg, "nope"), "Unknown")
  sm <- mplpms_smooths(s$fit, age = "x1")
  expect_null(sm$country)
  expect_s3_class(sm, "mplpms_smooths")
  expect_output(print(sm), "country effects in no equation")
})

test_that("mplpms_compare() builds the Table 7 analogue", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  cmp <- mplpms_compare(s$sim$data, copulas = "F", formula = s$f, n.sim = 50)
  expect_s3_class(cmp, "mplpms_compare")
  cols <- c("copula", "margins", "AIC", "BIC", "logLik", "n", "iter_if",
            "iter_inner", "max_grad", "pd", "eigen_min", "eigen_max",
            "sigma1", "sigma2", "theta", "theta_lower", "theta_upper", "tau",
            "tau_lower", "tau_upper", "regular", "delta_AIC", "rank")
  expect_true(all(cols %in% names(cmp$table)))
  both <- mplpms_compare(list(N = s$fit, F = cmp$fits[[1]]), n.sim = 50)
  expect_equal(nrow(both$table), 2)
  expect_equal(both$table$AIC, sort(c(AIC(s$fit), AIC(cmp$fits[[1]]))))
  expect_equal(both$table$delta_AIC[1], 0)
  expect_equal(both$table$model[both$table$copula == "N"], "N")
  expect_output(print(both), "2 fit")
  # Gaussian data: the Gaussian copula should not lose to Frank by much
  expect_true(abs(both$table$tau[1] - 0.35) < 0.07)
})

test_that("mplpms_probs() equals GJRM::copula.prob() for many households", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  fit <- s$fit
  set.seed(8)
  idx <- sort(sample(nrow(fit$data), 40))
  for (th in c("bloc_mean", "poverty_line")) {
    pr <- mplpms_probs(fit, th, by = "none")
    h <- pr$households
    got <- t(vapply(idx, function(i) {
      nd <- fit$data[i, , drop = FALSE]
      c(unlist(GJRM::copula.prob(fit$fit, h$y1[i], h$y2[i], newdata = nd,
                                 min.pr = 1e-16, max.pr = 0.999999))[[1]],
        unlist(GJRM::copula.prob(fit$fit, h$y1[i], h$y2[i], newdata = nd,
                                 joint = FALSE, min.pr = 1e-16,
                                 max.pr = 0.999999))[[1]])
    }, numeric(2)))
    expect_equal(h$p_joint[idx], got[, 1], tolerance = 1e-10)
    expect_equal(h$p_indep[idx], got[, 2], tolerance = 1e-10)
  }
  # poverty-line thresholds: the line budget split at the national food share
  pl <- mplpms_probs(fit, "poverty_line", by = "none")$households
  fr <- fit$frame
  i <- fr$country == fr$country[1] & fr$year == fr$year[1]
  sh <- sum(fr$food[i] * fr$weight[i]) /
    sum((fr$food[i] + fr$nonfood[i]) * fr$weight[i])
  expect_equal(pl$y1[1], fr$poverty_line[1] * fr$hhsize[1] * sh)
  expect_equal(pl$y1[1] + pl$y2[1], fr$poverty_line[1] * fr$hhsize[1])
})

test_that("two fits with different graphs in one session keep their own graph", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  nb <- s$sim$adjacency$xt$nb
  # a second graph: the rook graph plus one diagonal link (regions 1 and 6)
  nb2 <- nb
  nb2[["1"]] <- sort(c(nb2[["1"]], 6L))
  nb2[["6"]] <- sort(c(nb2[["6"]], 1L))
  f2 <- mplpms_formula(s$sim$data, mean_covariates = c("year", "x1", "x2"),
                       disp_covariates = "year", country_re = FALSE,
                       xt = list(nb = nb2))
  fit2 <- mplpms(s$sim$data, formula = f2)
  graph_of <- function(fit, k) {
    sm <- RegionSPC:::.find_smooth(fit$fit[[paste0("gam", k)]], "region_id")
    unname(lapply(sm$xt$nb, as.integer))
  }
  for (k in c(1, 3, 5)) {         # mean, scale and dependence equations
    expect_equal(graph_of(s$fit, k), unname(lapply(nb, as.integer)))
    expect_equal(graph_of(fit2, k), unname(lapply(nb2, as.integer)))
  }
  # a fitted model never needs the registry again (e.g. after readRDS() in
  # a new session): clear it and use the extractors
  reg <- RegionSPC:::.mplpms_registry
  saved <- mget(ls(reg), envir = reg)
  rm(list = ls(reg), envir = reg)
  on.exit(list2env(saved, envir = reg), add = TRUE)
  expect_s3_class(mplpms_regional(fit2), "mplpms_regional")
  expect_s3_class(mplpms_probs(fit2), "mplpms_probs")
  expect_true(is.finite(AIC(fit2)))
  expect_s3_class(mplpms_table(list(fit2), n.sim = 20), "data.frame")
})

test_that("region random effects are extracted by name", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(4)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  fre <- suppressMessages(mplpms_formula(sim$data, mean_covariates = "x1",
                                         disp_covariates = character(),
                                         country_re = FALSE,
                                         region_smooth = "re"))
  fit <- mplpms(sim$data, formula = fre)
  r <- mplpms_regional(fit)
  expect_setequal(unique(r$effects$parameter),
                  c("mu1", "mu2", "sigma1", "sigma2", "theta"))
  e <- r$effects[r$effects$parameter == "mu1", ]
  expect_equal(sort(e$region_id), as.character(1:6))
  expect_equal(e$region_name, paste0("R", e$region_id))
  tr <- sim$truth$effects
  expect_gt(cor(e$estimate, tr$mu1[match(e$region_id, tr$region_id)]), 0.7)
})

test_that("three-parameter margins: theta is the last equation (audit)", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(4)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  xt <- sim$adjacency$xt
  fl <- list(food ~ x1 + s(region_id, bs = "mrf", xt = xt), nonfood ~ x1,
             ~ 1, ~ 1, ~ 1, ~ 1, ~ s(region_id, bs = "mrf", xt = xt))
  fit <- mplpms(sim$data, formula = fl, margins = c("DAGUM", "DAGUM"))
  expect_equal(RegionSPC:::.eq_params(fit$fit),
               c("mu1", "mu2", "sigma1", "sigma2", "nu1", "nu2", "theta"))
  # the regional effects of equation 7 are labelled theta (before: equation
  # 5, nu1, was taken as theta)
  r <- mplpms_regional(fit)
  expect_setequal(unique(r$effects$parameter), c("mu1", "theta"))
  th <- r$effects[r$effects$parameter == "theta", ]
  expect_gt(sd(th$estimate), 0)
  # the dependence interval is that of theta
  tb <- mplpms_table(list(fit), n.sim = 50)
  expect_equal(tb$theta, mean(fit$fit$theta))
  expect_true(tb$theta_lower < tb$theta && tb$theta < tb$theta_upper)
  expect_lt(tb$theta_upper - tb$theta_lower, 0.5)
})

test_that("mplpms_compare() never returns a stale cached fit (audit)", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(5)
  sim <- mplpms_simulate(n = 400, n_regions = 4, ncol = 2)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  d <- file.path(tempdir(), "mplpms-compare-cache")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  a <- mplpms_compare(sim$data, copulas = "N", formula = f, cache_dir = d,
                      n.sim = 20)
  b <- mplpms_compare(sim$data, copulas = "N", formula = f, cache_dir = d,
                      n.sim = 20, weights = "none")
  # different settings: a new fit, not the cached normalised-weight fit
  expect_equal(a$fits[[1]]$settings$weights, "normalised")
  expect_equal(b$fits[[1]]$settings$weights, "none")
  expect_length(list.files(d, "[.]rds$"), 2)
  # identical inputs: read back from the cache (same fit time stamp)
  a2 <- mplpms_compare(sim$data, copulas = "N", formula = f, cache_dir = d,
                       n.sim = 20)
  expect_identical(a2$fits[[1]]$time, a$fits[[1]]$time)
  expect_equal(a2$table$AIC, a$table$AIC)
  # a different profile is a new fit too
  sim2 <- sim$data
  sim2$food <- sim2$food * 1.1
  c2 <- mplpms_compare(sim2, copulas = "N", formula = f, cache_dir = d,
                       n.sim = 20)
  expect_length(list.files(d, "[.]rds$"), 3)
  expect_false(isTRUE(all.equal(c2$table$AIC, a$table$AIC)))
})

# P10 core fixes ------------------------------------------------------------

test_that("print.mplpms_probs() works without household rows (P10)", {
  reg <- data.frame(region_id = c("1", "2"), n = c(100, 300),
                    p_joint = c(30, 40), p_indep = c(20, 30),
                    p1 = 50, p2 = 50)
  reg$ratio <- reg$p_joint / reg$p_indep
  pr <- structure(list(households = NULL, regional = reg,
                       thresholds = "bloc_mean", geometry = NULL,
                       settings = list()), class = "mplpms_probs")
  expect_output(print(pr), "household rows not stored")
  expect_output(print(pr), "37.5% vs 27.5%")
  expect_output(print(pr), "2 groups")
  # as in .as_mplpms_extract(): the element removed from the list
  pr2 <- pr
  pr2["households"] <- NULL
  expect_false("households" %in% names(pr2))
  expect_output(print(pr2), "household rows not stored")
  # neither households nor groups
  pr3 <- pr2
  pr3$regional <- NULL
  expect_output(print(pr3), "no household or group probabilities")
  # with household rows: unchanged output
  pr4 <- pr
  pr4$households <- data.frame(p_joint = c(0.2, 0.4), p_indep = 0.1,
                               weight = c(1, 3))
  expect_output(print(pr4), "weighted mean joint probability 35% vs 10%")
})

test_that("the default adjacency is restricted to the regions present (P10)", {
  p <- suppressWarnings(harmonise_profiles(
    read_ehcvm_welfare_df(waemu_synthetic)))
  have <- sort(unique(as.character(p$region_id)))
  expect_lt(length(have), 103)
  expect_message(a <- RegionSPC:::.mplpms_default_adjacency(p),
                 paste0("covers ", length(have), " of the 103 regions"))
  expect_setequal(names(a$xt$nb), have)
  # the links among the regions kept are those of the full layer
  full <- mplpms_adjacency()
  fnb <- full$xt$nb
  for (r in names(a$xt$nb)) {
    kept <- names(a$xt$nb)[a$xt$nb[[r]]]
    tr <- intersect(names(fnb)[fnb[[r]]], have)
    if (r %in% a$island_links$island || r %in% a$island_links$linked_to)
      expect_true(all(tr %in% kept), info = r) else
      expect_setequal(kept, tr)
  }
  # islands: every kept region has a neighbour
  expect_length(a$islands, 0)
  expect_true(all(lengths(a$xt$nb) > 0))
  # the setup of mplpms() uses it: data levels = names of the graph
  su <- suppressMessages(RegionSPC:::.mplpms_setup(
    p, NULL, "normalised", "auto", NULL, FALSE, "region_id", "country"))
  expect_setequal(levels(su$data$region_id), have)
  expect_identical(levels(su$data$region_id), names(su$xt$nb))
  # mplpms_formula() with a profile restricts too
  f <- suppressMessages(mplpms_formula(p))
  expect_setequal(names(environment(f$mu1)$xt$nb), have)
  # a complete profile keeps the full graph, silently
  expect_silent(a2 <- RegionSPC:::.mplpms_default_adjacency(
    data.frame(region_id = 1:103)))
  expect_length(a2$xt$nb, 103)
  # regions unknown to the WAEMU layer: an informative error
  expect_error(RegionSPC:::.mplpms_default_adjacency(
    data.frame(region_id = c(1, 999))), "not in the bundled WAEMU layer")
})

test_that("a subset that isolates a region uses the island rule (P10)", {
  # Bolama (63) touches only Quinara (60) in the open layer; without
  # Quinara it becomes an island and is linked to its nearest kept region
  g <- bloc_geometry()
  gnb <- g[g$country == "GNB", ]
  keep <- setdiff(as.character(gnb$region_id), "60")
  expect_message(a <- RegionSPC:::.mplpms_default_adjacency(
    data.frame(region_id = keep)), "linked to the nearest region")
  expect_true("63" %in% a$island_links$island)
  expect_length(a$islands, 0)
  j <- a$island_links$linked_to[a$island_links$island == "63"]
  expect_true(j %in% names(a$xt$nb)[a$xt$nb[["63"]]])
  expect_true("63" %in% names(a$xt$nb)[a$xt$nb[[j]]])
})

test_that("regional totals and within-country contrasts are identified (P10)", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  set.seed(11)
  sim <- mplpms_simulate(n = 1200, n_regions = 8, ncol = 4)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = TRUE,
                      xt = sim$adjacency)
  fit <- mplpms(sim$data, formula = f)
  reg <- mplpms_regional(fit, geometry = sim$geometry)
  tot <- reg$totals
  expect_s3_class(tot, "data.frame")
  expect_true(all(tot$country_re[tot$parameter %in% c("mu1", "mu2")]))
  # total = MRF effect + country random effect
  ff <- fit$fit
  for (p in c("mu1", "mu2")) {
    k <- match(p, RegionSPC:::.eq_params(ff))
    smc <- RegionSPC:::.find_smooth(ff[[paste0("gam", k)]], "country")
    nd <- data.frame(country = factor(c("AAA", "BBB")))
    ce <- RegionSPC:::.smooth_at(ff, k, smc, nd)$estimate
    names(ce) <- c("AAA", "BBB")
    t1 <- tot[tot$parameter == p, ]
    e1 <- reg$effects[reg$effects$parameter == p, ]
    mrf <- e1$estimate[match(t1$region_id, e1$region_id)]
    expect_equal(t1$total, mrf + ce[t1$country], tolerance = 1e-8,
                 ignore_attr = TRUE)
    # within-country contrasts sum to zero in each country
    s <- tapply(t1$within, t1$country, sum)
    expect_true(all(abs(s) < 1e-8))
    expect_equal(t1$within, mrf - ave(mrf, t1$country), tolerance = 1e-8)
    expect_true(all(t1$total_se > 0 & t1$within_se > 0))
    # the total tracks the simulated regional field
    tr <- sim$truth$effects[[p]][match(t1$region_id,
                                       sim$truth$effects$region_id)]
    expect_gt(cor(t1$total, tr), 0.7)
  }
  # maps: total by default, within and raw MRF on request
  p0 <- plot_mplpms_map(reg, "effect_mu1")
  expect_s3_class(p0, "ggplot")
  v <- function(pl) pl$data$.value[match(t1$region_id <- tot$region_id[
    tot$parameter == "mu1"], pl$data$region_id)]
  m1 <- tot[tot$parameter == "mu1", ]
  expect_equal(v(p0), m1$total)
  expect_equal(v(plot_mplpms_map(reg, "effect_mu1", effect = "within")),
               m1$within)
  e1 <- reg$effects[reg$effects$parameter == "mu1", ]
  expect_equal(v(plot_mplpms_map(reg, "effect_mu1", effect = "mrf")),
               e1$estimate[match(m1$region_id, e1$region_id)])
  # an object stored before the totals existed falls back to the MRF term
  old <- reg
  old$totals <- NULL
  expect_message(plot_mplpms_map(old, "effect_mu1"), "raw MRF")
})

test_that("without a country effect the total equals the MRF effect (P10)", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  reg <- mplpms_regional(s$fit)
  t1 <- reg$totals[reg$totals$parameter == "theta", ]
  e1 <- reg$effects[reg$effects$parameter == "theta", ]
  expect_false(any(t1$country_re))
  expect_equal(t1$total, e1$estimate[match(t1$region_id, e1$region_id)],
               tolerance = 1e-10)
  expect_equal(t1$total_se, e1$se[match(t1$region_id, e1$region_id)],
               tolerance = 1e-8)
})

test_that("mplpms_table() reports mean or GJRM-summary intervals (P10)", {
  skip_if_not_installed("GJRM")
  skip_on_cran()
  s <- sim_fit()
  f <- s$fit$fit
  set.seed(1)
  m <- mplpms_table(list(s$fit), n.sim = 400)
  set.seed(1)
  g <- mplpms_table(list(s$fit), n.sim = 400, interval = "gjrm_summary")
  expect_identical(m$interval, "mean")
  expect_identical(g$interval, "gjrm_summary")
  # same points
  for (v in c("sigma1", "sigma2", "theta", "tau"))
    expect_equal(m[[v]], g[[v]])
  for (d in list(m, g)) for (v in c("sigma1", "sigma2", "theta", "tau")) {
    expect_true(d[[paste0(v, "_lower")]] < d[[v]], info = v)
    expect_true(d[[v]] < d[[paste0(v, "_upper")]], info = v)
  }
  # the GJRM-summary interval matches GJRM's summary(): household bounds
  # averaged over households
  set.seed(2)
  sg <- summary(f, n.sim = 400, prob.lev = 0.05)
  ci_th <- colMeans(sg$CItheta, na.rm = TRUE)
  ci_s1 <- colMeans(sg$CIsigma1, na.rm = TRUE)
  expect_equal(c(g$theta_lower, g$theta_upper), unname(ci_th),
               tolerance = 0.02)
  expect_equal(c(g$sigma1_lower, g$sigma1_upper), unname(ci_s1),
               tolerance = 0.02)
  # theta varies with year here, so the average of household intervals is
  # wider than the interval of the household average
  expect_gt(g$theta_upper - g$theta_lower, m$theta_upper - m$theta_lower)
  expect_error(mplpms_table(list(s$fit), interval = "nope"))
})
