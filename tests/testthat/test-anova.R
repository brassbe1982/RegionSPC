sim_groups <- function() {
  set.seed(42)
  g <- factor(rep(c("BEN", "BFA", "CIV", "MLI"), c(6, 9, 12, 5)))
  y <- c(rnorm(6, 1, 0.5), rnorm(9, 1.4, 1), rnorm(12, 0.9, 0.3),
         rnorm(5, 2, 1.5))
  data.frame(country = g, gini = y)
}

test_that("ANOVA and Tukey HSD reproduce stats::aov and TukeyHSD", {
  d <- sim_groups()
  a <- spc_anova(d, "gini")
  fit <- aov(gini ~ country, data = d)
  tb <- summary(fit)[[1]]
  expect_equal(a$anova$F, tb[1, "F value"])
  expect_equal(a$anova$p, tb[1, "Pr(>F)"])
  expect_equal(c(a$anova$df1, a$anova$df2), c(3, 28))
  tk <- TukeyHSD(fit)$country
  expect_equal(a$tukey$pair, rownames(tk))
  expect_equal(a$tukey$diff, unname(tk[, "diff"]))
  expect_equal(a$tukey$lwr, unname(tk[, "lwr"]))
  expect_equal(a$tukey$p_adj, unname(tk[, "p adj"]))
  expect_equal(a$tukey$significant, unname(tk[, "p adj"]) < 0.05)
  w <- oneway.test(gini ~ country, data = d, var.equal = FALSE)
  expect_equal(a$welch$F, unname(w$statistic))
  expect_equal(a$welch$p, w$p.value)
  expect_equal(a$welch$df2, unname(w$parameter[2]))
  expect_s3_class(a$fits$gini, "aov")
  expect_output(print(a), "Classical ANOVA")
})

test_that("Games-Howell matches a hand computation", {
  d <- sim_groups()
  gh <- games_howell(d$gini, d$country)
  expect_equal(nrow(gh), choose(4, 2))
  # pair CIV-BFA by hand
  y1 <- d$gini[d$country == "BFA"]; y2 <- d$gini[d$country == "CIV"]
  v1 <- var(y1) / length(y1); v2 <- var(y2) / length(y2)
  diff <- mean(y2) - mean(y1)
  se <- sqrt(v1 + v2)
  df <- (v1 + v2)^2 / (v1^2 / (length(y1) - 1) + v2^2 / (length(y2) - 1))
  p <- ptukey(abs(diff / se) * sqrt(2), 4, df, lower.tail = FALSE)
  q <- qtukey(0.95, 4, df) / sqrt(2)
  r <- gh[gh$pair == "CIV-BFA", ]
  expect_equal(r$diff, diff)
  expect_equal(r$se, se)
  expect_equal(r$df, df)
  expect_equal(r$p_adj, p)
  expect_equal(c(r$lwr, r$upr), diff + c(-1, 1) * q * se)
  # same pairs and differences as Tukey
  tk <- TukeyHSD(aov(gini ~ country, data = d))$country
  expect_equal(gh$pair, rownames(tk))
  expect_equal(gh$diff, unname(tk[, "diff"]))
  # numbers from a classical worked example (hand-computed above, fixed)
  gw <- games_howell(c(1, 2, 3, 4, 10, 11, 13), c(1, 1, 1, 1, 2, 2, 2))
  expect_equal(gw$diff, 34 / 3 - 2.5)
  expect_equal(gw$df, (var(1:4) / 4 + var(c(10, 11, 13)) / 3)^2 /
                 ((var(1:4) / 4)^2 / 3 + (var(c(10, 11, 13)) / 3)^2 / 2))
  # two groups: the studentised range with k = 2 equals Welch's t test
  wt <- t.test(c(10, 11, 13), 1:4, var.equal = FALSE)
  expect_equal(gw$p_adj, wt$p.value, tolerance = 5e-3)  # ptukey accuracy
  expect_error(games_howell(1:3, rep("a", 3)), "two groups")
})

test_that("spc_anova takes index tables and signals, profile or change", {
  p <- p3_profile()
  tab <- spc_indices(p, indices = c("gini", "watts"))
  a <- spc_anova(tab, c("gini", "watts"), profile = 2021)
  expect_equal(a$anova$index, c("gini", "watts"))
  w <- as.data.frame(tab)
  fit <- aov(gini_2021 ~ country, data = w)
  expect_equal(a$anova$F[1], summary(fit)[[1]][1, "F value"])
  s <- spc_signals(tab)
  a2 <- spc_anova(s, "gini", profile = "change", methods = "anova")
  ok <- is.finite(w$gini_change)
  fit2 <- aov(gini_change ~ country, data = w[ok, ])
  expect_equal(a2$anova$F, summary(fit2)[[1]][1, "F value"])
  expect_null(a2$tukey)
  expect_error(spc_anova(tab, "fgt2", profile = 2021), "not found")
  expect_error(spc_anova(tab, "gini", by = "zone", profile = 2021),
               "not found")
})

test_that("legacy ANOVA and Tukey reproduce the published tests", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  skip_on_cran()   # several seconds
  lp <- legacy_profile(legacy_households())
  leg <- spc_indices(lp, by = "region", legacy = TRUE)
  ix <- c("Atkinson", "Gini", "watts", "sen", "foster0", "foster1")
  a21 <- spc_anova(leg, ix, profile = 2021)
  ach <- spc_anova(leg, ix, profile = "change")
  # Section 3.2 of the article
  expect_equal(round(a21$anova$F[a21$anova$index == "Atkinson"], 2), 11.07)
  expect_equal(round(a21$anova$F[a21$anova$index == "Gini"], 3), 9.774)
  expect_equal(round(a21$anova$F[a21$anova$index == "watts"], 3), 9.711)
  expect_equal(round(a21$anova$F[a21$anova$index == "foster1"], 3), 8.812)
  expect_equal(round(ach$anova$F, 3)[ach$anova$index %in%
                                       c("Atkinson", "Gini", "watts", "sen",
                                         "foster1")],
               c(1.757, 1.494, 3.927, 4.035, 3.685))
  expect_equal(round(ach$anova$p[ach$anova$index == "Atkinson"], 3), 0.105)
  tk <- ach$tukey
  expect_equal(round(tk$diff[tk$index == "watts" & tk$pair == "SEN-BFA"], 2),
               67.94)
  expect_equal(round(tk$p_adj[tk$index == "watts" & tk$pair == "SEN-BFA"], 3),
               0.011)
  tk21 <- a21$tukey
  expect_equal(round(tk21$diff[tk21$index == "foster1" &
                                 tk21$pair == "NER-CIV"], 3), 0.262)
  expect_equal(c(a21$anova$df1[1], a21$anova$df2[1]), c(7, 95))
})

test_that("Games-Howell equals Tukey HSD when k = 2, n and variances equal", {
  # with two groups of equal size and equal sample variances, the
  # Welch-Satterthwaite df equal N - 2 and the two SEs coincide, so the
  # Games-Howell test and interval are exactly those of stats::TukeyHSD()
  set.seed(5)
  y1 <- rnorm(7, 10, 2)
  y2 <- y1 - mean(y1) + 12.5                 # same variance, shifted mean
  y <- c(y1, y2); g <- factor(rep(c("a", "b"), each = 7))
  gh <- games_howell(y, g)
  tk <- TukeyHSD(aov(y ~ g))$g
  expect_equal(gh$df, 12)
  expect_equal(gh$diff, unname(tk[, "diff"]))
  expect_equal(c(gh$lwr, gh$upr), unname(tk[, c("lwr", "upr")]))
  expect_equal(gh$p_adj, unname(tk[, "p adj"]))
  # and Welch's t test (equal variances: Student's t)
  expect_equal(gh$p_adj, t.test(y2, y1, var.equal = TRUE)$p.value,
               tolerance = 1e-6)
})
