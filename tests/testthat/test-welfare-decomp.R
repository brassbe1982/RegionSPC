test_that("welfare measures", {
  p <- as_profile(waemu_synthetic)
  p <- welfare_measure(p)
  expect_equal(p$welfare, p$total / p$hhsize)
  p <- welfare_measure(p, component = "food", name = "f")
  expect_equal(p$f, p$food / p$hhsize)
  p <- welfare_measure(p, component = "nonfood", name = "nf")
  expect_equal(p$f + p$nf, (p$food + p$nonfood) / p$hhsize)
  p <- welfare_measure(p, scale = "adult_equivalent", name = "ae")
  expect_equal(p$ae, p$total / p$eqadu1)
  p <- welfare_measure(p, deflate = "both", name = "d")
  expect_equal(p$d, p$total / p$hhsize / p$def_spa / p$def_temp)
  p <- welfare_measure(p, concept = "pcexp", name = "r")
  expect_equal(p$r, p$pcexp)
  pt <- data.frame(country = rep(c("BFA", "CIV", "TGO"), 2),
                   year = rep(c(2018, 2021), each = 3),
                   deflator = c(1, 1.2, 1.1, 1, 1.3, 1.1))
  p <- welfare_measure(p, price_table = pt, name = "ppp")
  expect_true("ppp_line" %in% names(p))
  # poverty ratios are invariant to a common price adjustment of x and z
  a <- spc_indices(p, by = "country", welfare = "ppp", indices = "fgt0", se = "none")
  b <- spc_indices(p, by = "country", indices = "fgt0", se = "none")
  expect_equal(a$fgt0_2018, b$fgt0_2018)
  q <- as_profile(waemu_synthetic, eqadu1 = NULL)
  expect_error(welfare_measure(q, scale = "adult_equivalent"), "eqadu1")
  q$def_spa <- NA
  expect_warning(welfare_measure(q, deflate = "spatial"), "def_spa")
})

test_that("GE decomposition adds up", {
  p <- as_profile(waemu_synthetic)
  for (a in 0:2) {
    d <- ge_decompose(p, group = "country", alpha = a)
    expect_equal(d$total, d$within + d$between, tolerance = 1e-10)
    tab <- attr(spc_indices(p, by = "bloc", indices = paste0("ge", a), se = "none"), "long")
    expect_equal(d$total, tab$value, tolerance = 1e-10)
  }
})

test_that("FGT subgroup decomposition adds up", {
  p <- as_profile(waemu_synthetic)
  d <- fgt_decompose(p, group = "region", alpha = 0:2)
  tot <- attr(spc_indices(p, by = "bloc", indices = c("fgt0", "fgt1", "fgt2"),
                          se = "none"), "long")
  for (y in c(2018, 2021)) for (a in 0:2) {
    s <- d$year == y & d$alpha == a
    expect_equal(sum(d$contribution[s]),
                 tot$value[tot$year == y & tot$index == paste0("fgt", a)],
                 tolerance = 1e-10)
    expect_equal(sum(d$pct_contribution[s]), 100)
  }
})

test_that("Datt-Ravallion and Shapley decompositions", {
  p <- as_profile(waemu_synthetic)
  dr <- datt_ravallion(p, by = "country")
  expect_equal(dr$growth + dr$redistribution + dr$residual, dr$change,
               tolerance = 1e-12)
  sh <- datt_ravallion(p, by = "country", method = "shapley", index = "fgt1")
  expect_equal(sh$growth + sh$redistribution, sh$change, tolerance = 1e-12)
  # pure growth: scaling year-2 welfare leaves redistribution at zero
  q <- p[p$year == 2018, ]
  q2 <- q; q2$year <- 2021L; q2$total <- q2$total * 1.2
  pq <- rbind(as.data.frame(q), as.data.frame(q2))
  d <- datt_ravallion(pq, index = "fgt0")
  expect_equal(d$redistribution, 0)
  expect_equal(d$residual, 0, tolerance = 1e-12)
})

test_that("DFL decomposition adds up and is zero without composition change", {
  p <- as_profile(waemu_synthetic)
  p$urban <- factor(p$milieu == 1)
  d <- dfl_decompose(p, covariates = c("urban", "hhsize"), index = "gini",
                     by = "country")
  expect_equal(d$composition + d$within, d$change, tolerance = 1e-12)
  expect_s3_class(attr(d, "model"), "glm")
  q <- p[p$year == 2018, ]
  q2 <- q; q2$year <- 2021L; q2$total <- q2$total * 1.1
  pq <- rbind(as.data.frame(q), as.data.frame(q2))
  d0 <- dfl_decompose(pq, covariates = c("urban", "hhsize"), index = "fgt0",
                      trim = NULL)
  expect_equal(d0$composition, 0, tolerance = 1e-8)
})
