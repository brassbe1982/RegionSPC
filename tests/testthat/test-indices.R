syn_profile <- function() as_profile(waemu_synthetic)

test_that("FGT alpha labels are standard", {
  x <- c(50, 80, 150, 300); z <- 100
  expect_equal(fgt_index(x, z, alpha = 0), 0.5)                       # headcount
  expect_equal(fgt_index(x, z, alpha = 1), mean(c(0.5, 0.2, 0, 0)))    # gap
  expect_equal(fgt_index(x, z, alpha = 2), mean(c(0.25, 0.04, 0, 0)))  # severity
  p <- syn_profile()
  L <- attr(spc_indices(p, by = "country", indices = c("fgt0", "fgt1", "fgt2"),
                        unit = "household", weights = FALSE, se = "none"), "long")
  s <- p$country == "BFA" & p$year == 2018
  x <- p$total[s] / p$hhsize[s]; z <- p$poverty_line[s]
  v <- function(i) L$value[L$country == "BFA" & L$year == 2018 & L$index == i]
  expect_equal(v("fgt0"), mean(x < z))
  expect_equal(v("fgt1"), mean(pmax(1 - x / z, 0)))
  expect_equal(v("fgt2"), mean(pmax(1 - x / z, 0)^2))
})

test_that("each household uses its own country-year poverty line", {
  p <- syn_profile()
  tab <- spc_indices(p, by = "bloc", indices = "fgt0", se = "none",
                     weights = FALSE, unit = "household")
  L <- attr(tab, "long")
  for (y in c(2018, 2021)) {
    s <- p$year == y
    x <- p$total[s] / p$hhsize[s]
    expect_equal(L$value[L$year == y], mean(x < p$poverty_line[s]))
    # and not a single (Burkina Faso) line
    zb <- waemu_poverty_lines$poverty_line[waemu_poverty_lines$country == "BFA" &
                                             waemu_poverty_lines$year == y]
    expect_false(isTRUE(all.equal(L$value[L$year == y], mean(x < zb))))
  }
  expect_true(all(p$poverty_line == poverty_line(bloc_waemu(), p$country, p$year)))
})

test_that("weighted indices and linearised SEs match convey", {
  skip_if_not_installed("convey")
  p <- syn_profile()
  # single-cluster strata: "certainty" is applied identically by convey on
  # subset designs (Gini, Atkinson, GE) and full designs (FGT, Watts)
  tab <- spc_indices(p, by = "country", lonely_psu = "certainty")
  L <- attr(tab, "long")
  old <- options(survey.lonely.psu = "certainty")
  on.exit(options(old))
  des <- convey::convey_prep(profile_design(p))
  for (cc in c("BFA", "CIV")) for (y in c(2018, 2021)) {
    sub <- subset(des, country == cc & year == y)
    z <- p$poverty_line[p$country == cc & p$year == y][1]
    ref <- list(
      gini = convey::svygini(~welfare, sub),
      atkinson = convey::svyatk(~welfare, sub, epsilon = 0.5),
      ge0 = convey::svygei(~welfare, sub, epsilon = 0),
      ge1 = convey::svygei(~welfare, sub, epsilon = 1),
      ge2 = convey::svygei(~welfare, sub, epsilon = 2),
      fgt0 = convey::svyfgt(~welfare, sub, g = 0, abs_thresh = z),
      fgt1 = convey::svyfgt(~welfare, sub, g = 1, abs_thresh = z),
      fgt2 = convey::svyfgt(~welfare, sub, g = 2, abs_thresh = z),
      watts = convey::svywatts(~welfare, sub, abs_thresh = z))
    for (i in names(ref)) {
      r <- L[L$country == cc & L$year == y & L$index == i, ]
      target <- unname(stats::coef(ref[[i]]))
      if (i == "gini") {
        # convey uses 2 R_i - 1 where the package uses 2 R_i - w_i; the two
        # differ by sum(w (w - 1) x) / (N T) exactly
        s <- p$country == cc & p$year == y
        xx <- p$total[s] / p$hhsize[s]; ww <- p$weight[s] * p$hhsize[s]
        target <- target - sum(ww * (ww - 1) * xx) / (sum(ww) * sum(ww * xx))
      }
      expect_equal(r$value, target, tolerance = 1e-10, label = paste(cc, y, i))
      expect_equal(r$se, as.numeric(survey::SE(ref[[i]])),
                   tolerance = if (i == "gini") 0.02 else 1e-8,
                   label = paste(cc, y, i, "SE"))
    }
  }
})

test_that("weighted Gini is scale invariant and zero for equal incomes", {
  expect_equal(gini_index(c(5, 5), c(1000, 1000)), 0)
  expect_equal(gini_index(5, 2000), 0)
  expect_equal(gini_index(rep(3, 7), runif(7, 1, 900)), 0)
  set.seed(5)
  x <- exp(rnorm(40, 10, 0.8)); w <- sample(1:9, 40, replace = TRUE)
  expect_equal(gini_index(x, w), gini_index(x, w * 377.5), tolerance = 1e-12)
  # equals the mean-difference Gini, and with integer weights the Gini of
  # the population in which household i appears w_i times
  md <- sum(outer(w, w) * abs(outer(x, x, "-"))) / (2 * sum(w) * sum(w * x))
  expect_equal(gini_index(x, w), md, tolerance = 1e-12)
  skip_if_not_installed("ineq")
  expect_equal(gini_index(x, w), ineq::Gini(rep(x, w)), tolerance = 1e-12)
  # Sen with a single poor household: its Gini among the poor is 0
  expect_equal(sen_index(c(50, 300, 400), z = 100, w = c(2000, 10, 10)),
               2000 / 2020 * 0.5)
})

test_that("clusters are nested in strata (codes may repeat across strata)", {
  skip_if_not_installed("convey")
  ws <- waemu_synthetic
  ws$psu_local <- ws$grappe %% 100        # numbering restarts in each region
  old <- options(survey.lonely.psu = "certainty")
  on.exit(options(old))
  ref_p <- as_profile(ws)
  for (cl in c("grappe", "psu_local")) {
    s <- as_profile(ws, cluster = cl, nest_cluster = FALSE)
    expect_lt(length(unique(s$cluster)), length(unique(ref_p$cluster)))
    L <- attr(spc_indices(s, by = "country", indices = c("fgt0", "gini"),
                          lonely_psu = "certainty"), "long")
    R <- attr(spc_indices(ref_p, by = "country", indices = c("fgt0", "gini"),
                          lonely_psu = "certainty"), "long")
    expect_equal(L$se, R$se, tolerance = 1e-12, label = cl)
    des <- convey::convey_prep(profile_design(s))
    for (cc in c("CIV", "TGO")) {
      sub <- subset(des, country == cc & year == 2021)
      z <- s$poverty_line[s$country == cc & s$year == 2021][1]
      expect_equal(L$se[L$country == cc & L$year == 2021 & L$index == "fgt0"],
                   as.numeric(survey::SE(convey::svyfgt(~welfare, sub, g = 0,
                                                        abs_thresh = z))),
                   tolerance = 1e-8, label = paste(cl, cc))
    }
    b1 <- attr(spc_indices(s, by = "country", indices = "fgt0",
                           se = "bootstrap", B = 20, seed = 3), "long")
    b2 <- attr(spc_indices(ref_p, by = "country", indices = "fgt0",
                           se = "bootstrap", B = 20, seed = 3), "long")
    expect_equal(b1$se, b2$se, tolerance = 1e-12, label = paste(cl, "boot"))
  }
})

test_that("zero welfare stays in FGT, Gini and Sen; dropped from Atkinson only", {
  p <- syn_profile()
  p$total[1:3] <- 0
  expect_warning(L <- attr(spc_indices(p, by = "bloc", se = "none"), "long"),
                 "excluded from atkinson")
  F0 <- attr(spc_indices(p, by = "bloc", indices = "fgt0", se = "none"), "long")
  expect_equal(L$value[L$index == "fgt0"], F0$value)
  s <- p$year == p$year[1]
  x <- p$total[s] / p$hhsize[s]; w <- p$weight[s] * p$hhsize[s]
  z <- p$poverty_line[s]
  y1 <- L$year == p$year[1]
  expect_equal(L$value[y1 & L$index == "fgt0"], sum(w * (x < z)) / sum(w))
  expect_equal(L$n[y1 & L$index == "fgt0"], sum(s))
  expect_equal(L$n[y1 & L$index == "atkinson"], sum(s) - 3)
  expect_equal(L$value[y1 & L$index == "atkinson"],
               atkinson_index(x[x > 0], w[x > 0]))
  expect_equal(L$value[y1 & L$index == "gini"], gini_index(x, w))
  expect_warning(spc_indices(p, by = "bloc", indices = "watts", se = "none"),
                 "zero or negative welfare")
  expect_no_warning(spc_indices(p, by = "bloc", indices = c("fgt0", "sen"),
                                se = "none"))
})

test_that("influence functions equal numerical derivatives (incl. Sen, SST)", {
  set.seed(3)
  n <- 60
  x <- exp(rnorm(n, 5, 0.7)); z <- rep(c(120, 150), length.out = n)
  w <- runif(n, 1, 3)
  ids <- c("gini", "atkinson", "ge0", "ge1", "ge2", "watts", "sen", "sst",
           "fgt0", "fgt1", "fgt2")
  e <- RegionSPC:::.idx_engine(x, z, w, rep(1L, n), 1L, ids, 0.5, lin = TRUE)
  h <- 1e-6
  for (id in ids) {
    num <- vapply(seq_len(n), function(i) {
      wp <- w; wp[i] <- wp[i] + h; wm <- w; wm[i] <- wm[i] - h
      (RegionSPC:::.idx_engine(x, z, wp, rep(1L, n), 1L, id, 0.5)$est[1, 1] -
         RegionSPC:::.idx_engine(x, z, wm, rep(1L, n), 1L, id, 0.5)$est[1, 1]) / (2 * h)
    }, 0)
    expect_equal(e$lin[[id]], num, tolerance = 1e-5, label = id)
  }
})

test_that("Cote d'Ivoire 2018 Watts at its own line is about 0.1566", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  p <- legacy_profile(legacy_households())
  L <- attr(spc_indices(p, by = "country", indices = "watts", weights = FALSE,
                        unit = "household", se = "none"), "long")
  v <- L$value[L$country == "CIV" & L$year == 2018]
  expect_equal(v, 0.1566, tolerance = 5e-4)
  leg <- attr(spc_indices(p, by = "country", legacy = TRUE), "long")
  expect_equal(leg$value[leg$country == "CIV" & leg$year == 2018 &
                           leg$index == "watts"], 0.02550, tolerance = 1e-3)
})

test_that("growth formulas behave as documented", {
  expect_equal(growth_rate(0.4, 0.36), -10)
  expect_equal(growth_rate(0.4, 0.36, "midpoint"), -0.04 / 0.38 * 100)
  expect_equal(growth_rate(0, 0.1, "midpoint"), 200)
  expect_true(is.infinite(growth_rate(0, 0.1)))
  p <- syn_profile()
  a <- as.data.frame(spc_indices(p, by = "country", indices = "gini", se = "none"))
  b <- as.data.frame(spc_indices(p, by = "country", indices = "gini", se = "none",
                                 growth = "midpoint"))
  expect_equal(a$gini_change, 100 * (a$gini_2021 - a$gini_2018) / a$gini_2018)
  expect_equal(b$gini_change, growth_rate(b$gini_2018, b$gini_2021, "midpoint"))
})

test_that("person weights differ from household weights", {
  p <- syn_profile()
  a <- attr(spc_indices(p, by = "bloc", indices = "fgt0", se = "none"), "long")
  b <- attr(spc_indices(p, by = "bloc", indices = "fgt0", se = "none",
                        unit = "household"), "long")
  s <- p$year == 2018
  x <- p$total[s] / p$hhsize[s]; pw <- p$weight[s] * p$hhsize[s]
  expect_equal(a$value[a$year == 2018], sum(pw * (x < p$poverty_line[s])) / sum(pw))
  expect_false(isTRUE(all.equal(a$value, b$value)))
})

test_that("bootstrap SEs are of the same order as linearised SEs", {
  p <- syn_profile()
  tb <- spc_indices(p, by = "country", indices = c("gini", "fgt0", "sen"),
                    se = "bootstrap", B = 60, seed = 11)
  tl <- spc_indices(p, by = "country", indices = c("gini", "fgt0", "sen"))
  r <- attr(tb, "long")$se / attr(tl, "long")$se
  expect_true(all(is.finite(r)))
  expect_true(all(r > 0.4 & r < 2.5))
})

test_that("index table layouts, print and summary", {
  p <- syn_profile()
  tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0"))
  expect_s3_class(tab, "spc_index_table")
  expect_true(all(c("country", "region", "gini_2018", "gini_change",
                    "gini_se_2018", "n_2018") %in% names(tab)))
  lg <- spc_layout(tab, "long")
  expect_equal(nrow(lg), 2 * 2 * nrow(tab))
  expect_equal(names(as.data.frame(lg, layout = "wide")), names(tab))
  expect_output(print(tab), "spc_index_table")
  s <- summary(tab)
  expect_output(print(s), "Summary")
  expect_equal(nrow(s), 4)
  cu <- spc_indices(p, by = "milieu", indices = "gini", se = "none")
  expect_equal(nrow(cu), 2)
})

test_that("non-positive welfare is excluded with a warning", {
  p <- syn_profile()
  p$total[1] <- 0
  expect_warning(spc_indices(p, by = "country", indices = "atkinson", se = "none"),
                 "excluded")
})

test_that("lonely-PSU rules match survey on subset designs", {
  skip_if_not_installed("convey")
  p <- syn_profile()
  des <- convey::convey_prep(profile_design(p))
  for (lp in c("adjust", "certainty", "remove", "average")) {
    old <- options(survey.lonely.psu = lp)
    L <- attr(spc_indices(p, by = "country", indices = "fgt0", lonely_psu = lp),
              "long")
    sub <- subset(des, country == "TGO" & year == 2018)
    z <- p$poverty_line[p$country == "TGO" & p$year == 2018][1]
    ref <- suppressWarnings(convey::svyfgt(~welfare, sub, g = 0, abs_thresh = z))
    expect_equal(L$se[L$country == "TGO" & L$year == 2018],
                 as.numeric(survey::SE(ref)), tolerance = 1e-8, label = lp)
    options(old)
  }
  expect_error(spc_indices(p, by = "country", indices = "fgt0",
                           lonely_psu = "fail"), "single cluster")
})
