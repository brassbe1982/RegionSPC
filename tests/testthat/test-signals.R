test_that("S2 and S3 follow Table 4 on a hand-built table", {
  tab <- mk_tab("fgt0", vals = list(c(0.2, 0.4, 0.6, 0.8),
                                    c(0.3, 0.3, 0.7, 0.7)))
  s <- spc_signals(tab, calibrated = FALSE)
  expect_s3_class(s, "spc_signals")
  expect_equal(nrow(s), 4)
  expect_equal(s$centre_2018, rep(0.5, 4))
  expect_equal(s$centre_2021, rep(0.5, 4))
  expect_equal(s$S2_2018, c(FALSE, FALSE, TRUE, TRUE))
  expect_equal(s$S2_2021, c(FALSE, FALSE, TRUE, TRUE))
  expect_equal(s$change, c(0.1, -0.1, 0.1, -0.1))
  expect_equal(s$S3, c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(s$growth, 100 * (c(0.3, 0.3, 0.7, 0.7) - c(0.2, 0.4, 0.6, 0.8)) /
                 c(0.2, 0.4, 0.6, 0.8))
  # S2 (latest) and S3 on a poverty index: priority 3
  expect_equal(s$priority, c(1L, 0L, 3L, 1L))
  expect_equal(s$type, rep("poverty", 4))
  # S1 summary: headcount columns
  expect_equal(s$headcount_2021, c(0.3, 0.3, 0.7, 0.7))
  expect_true(all(is.na(s$priority_cal)))
})

test_that("inequality indices get priority 2 for S2 and S3", {
  tab <- mk_tab("gini", vals = list(c(0.30, 0.40), c(0.31, 0.45)))
  s <- spc_signals(tab, calibrated = FALSE)
  expect_equal(s$type, c("inequality", "inequality"))
  expect_equal(s$priority, c(1L, 2L))
})

test_that("centre lines: weighted, median, baseline", {
  v1 <- c(0.1, 0.2, 0.6); v2 <- c(0.2, 0.2, 0.5)
  pop <- c(1, 1, 2)
  tab <- mk_tab("watts", vals = list(v1, v2), pop = pop,
                units = data.frame(country = "AAA", region = c("a", "b", "c")))
  sw <- spc_signals(tab, centre = "weighted", calibrated = FALSE)
  expect_equal(sw$centre_2018[1], sum(pop * v1) / sum(pop))
  expect_equal(sw$centre_2021[1], sum(pop * v2) / sum(pop))
  sm <- spc_signals(tab, centre = "median", calibrated = FALSE)
  expect_equal(sm$centre_2018[1], 0.2)
  expect_equal(sm$S2_2018, c(FALSE, FALSE, TRUE))
  sb <- spc_signals(tab, centre = "baseline", calibrated = FALSE)
  expect_equal(sb$centre_2021[1], mean(v1))
  expect_equal(sb$S2_2021, v2 > mean(v1))
  ct <- attr(sb, "centre_table")
  expect_equal(ct$centre, c(mean(v1), mean(v1)))
})

test_that("zero baseline gives NA growth with a flag, never Inf", {
  tab <- mk_tab("fgt0", vals = list(c(0, 0, 0.2, 0.4), c(0.1, 0, 0.1, 0.4)),
                ses = list(c(0, 0, 0.05, 0.05), c(0.05, 0, 0.05, 0.05)))
  s <- spc_signals(tab)
  expect_false(any(is.infinite(s$growth)))
  expect_true(is.na(s$growth[1]) && is.na(s$growth[2]))
  expect_equal(s$growth_flag, c("zero_baseline", "zero_baseline", "ok", "ok"))
  expect_true(s$S3[1])           # rose from zero
  expect_false(s$S3[2])
  expect_equal(s$growth[3], -50)
  expect_equal(s$growth[4], 0)
  expect_false(s$S3[4])
  sm <- spc_signals(tab, growth = "midpoint")
  expect_equal(sm$growth[1], 200)
  expect_true(is.na(sm$growth[2]))
  expect_equal(sm$growth_flag[2], "zero_both")
  expect_false(any(is.infinite(sm$growth)))
})

test_that("growth type defaults to the table's and midpoint matches growth_rate", {
  tab <- mk_tab("gini", vals = list(c(0.3, 0.4), c(0.33, 0.38)),
                growth = "midpoint")
  s <- spc_signals(tab, calibrated = FALSE)
  expect_equal(attr(s, "growth"), "midpoint")
  expect_equal(s$growth, growth_rate(c(0.3, 0.4), c(0.33, 0.38), "midpoint"))
})

test_that("calibrated S2* and S3* use the design-based SEs and BH", {
  v1 <- c(0.20, 0.30, 0.50, 0.70, 0.45)
  v2 <- c(0.25, 0.28, 0.65, 0.72, 0.46)
  s1 <- c(0.02, 0.05, 0.03, 0.10, 0.01)
  s2 <- c(0.02, 0.04, 0.03, 0.08, 0.01)
  tab <- mk_tab("sen", vals = list(v1, v2), ses = list(s1, s2))
  s <- spc_signals(tab, alpha = 0.05, fdr = TRUE)
  R <- 5
  a <- rep(1 / R, R)
  cl <- mean(v2)
  sd_d <- sqrt(s2^2 + sum(a^2 * s2^2) - 2 * a * s2^2)
  p <- pnorm((v2 - cl) / sd_d, lower.tail = FALSE)
  expect_equal(s$p_S2_2021, p)
  expect_equal(s$q_S2_2021, p.adjust(p, "BH"))
  expect_equal(s$S2cal_2021, p.adjust(p, "BH") < 0.05)
  expect_equal(s$ucl_2021, cl + qnorm(0.95) * sd_d)
  # change: independent profiles
  pc <- pnorm((v2 - v1) / sqrt(s1^2 + s2^2), lower.tail = FALSE)
  expect_equal(s$p_S3, pc)
  expect_equal(s$q_S3, p.adjust(pc, "BH"))
  expect_equal(s$S3cal, p.adjust(pc, "BH") < 0.05)
  expect_equal(attr(s, "centre_table")$centre_se[2], sqrt(sum(a^2 * s2^2)))
  # without FDR, raw p-values
  s0 <- spc_signals(tab, fdr = FALSE)
  expect_equal(s0$S3cal, pc < 0.05)
  expect_equal(s0$q_S3, pc)
  # S2* implies S2; calibrated priority
  expect_true(all(!s$S2cal_2021 | s$S2_2021))
  expect_true(all(s$priority_cal <= s$priority))
  # simple growth delta-method SE
  g <- function(a, b) 100 * (b - a) / a
  num <- sqrt(((g(v1 + 1e-6, v2) - g(v1, v2)) / 1e-6)^2 * s1^2 +
                ((g(v1, v2 + 1e-6) - g(v1, v2)) / 1e-6)^2 * s2^2)
  expect_equal(s$growth_se, num, tolerance = 1e-4)
})

test_that("tables without SEs skip calibration with a message", {
  tab <- mk_tab("fgt0", vals = list(c(0.2, 0.4), c(0.3, 0.5)))
  expect_message(s <- spc_signals(tab), "No standard errors")
  expect_false(attr(s, "calibrated"))
  expect_false("S2cal_2021" %in% names(s))
})

test_that("level must agree with the table, indices are checked", {
  tab <- mk_tab("fgt0", vals = list(c(0.2, 0.4), c(0.3, 0.5)))
  expect_error(spc_signals(tab, level = "country", calibrated = FALSE),
               "grouped by")
  expect_error(spc_signals(tab, indices = "gini", calibrated = FALSE),
               "not in")
  expect_error(spc_signals(data.frame()), "spc_index_table")
  nat <- mk_tab("fgt0", vals = list(c(0.2, 0.4), c(0.3, 0.5)),
                by = "country")
  s <- spc_signals(nat, calibrated = FALSE)
  expect_equal(attr(s, "level"), "country")
  expect_output(print(s), "2 countries")
})

test_that("one-profile tables give S2 only", {
  tab <- mk_tab("fgt0", vals = list(c(0.2, 0.4, 0.9)), years = 2021L)
  s <- spc_signals(tab, calibrated = FALSE)
  expect_equal(s$S2_2021, c(FALSE, FALSE, TRUE))
  expect_true(all(is.na(s$S3)))
  expect_equal(s$priority, c(0L, 0L, 1L))
})

test_that("spc_signals works on spc_indices output (synthetic)", {
  p <- p3_profile()
  tab <- spc_indices(p, indices = c("gini", "fgt0", "watts"))
  s <- spc_signals(tab)
  expect_true(attr(s, "calibrated"))
  expect_equal(nrow(s), 3 * nrow(as.data.frame(tab)))
  expect_false(any(is.infinite(s$growth)))
  expect_true(all(c("S2cal_2018", "S2cal_2021", "S3cal", "priority_cal") %in%
                    names(s)))
  expect_output(print(s), "spc_signals")
  sm <- summary(s)
  expect_equal(sm$S3, as.vector(tapply(s$S3, factor(s$index,
                                                     unique(s$index)), sum)))
  leg <- spc_indices(p, by = "region", legacy = TRUE)
  expect_message(sl <- spc_signals(leg))
  expect_true(attr(sl, "legacy"))
  expect_equal(attr(sl, "growth"), "midpoint")
  expect_equal(sort(unique(sl$index)),
               sort(c("Atkinson", "Gini", "watts", "sen", "foster0",
                      "foster1")))
  # S1 from foster1 (the legacy headcount column)
  expect_equal(attr(sl, "headcount_index"), "foster1")
})

test_that("legacy centre lines match the published averages", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  skip_on_cran()   # several seconds
  lp <- legacy_profile(legacy_households())
  leg <- spc_indices(lp, by = "region", legacy = TRUE)
  s <- suppressMessages(spc_signals(leg))
  ct <- attr(s, "centre_table")
  # Section 3.2 of the article: mean Atkinson 2021 = 0.0888,
  # mean Foster (alpha = 0) 2021 = 6.5657
  expect_equal(round(ct$centre[ct$index == "Atkinson" & ct$year == 2021], 4),
               0.0888)
  expect_equal(round(ct$centre[ct$index == "foster0" & ct$year == 2021], 4),
               6.5657)
  expect_equal(nrow(s), 6 * 103)
})

test_that("centre-line variance skips units with a missing value (audit)", {
  # unit r2 has no 2021 value: it does not enter the 2021 centre line, and
  # the centre-line variance must use the weights of the other units only
  # (previously a recycled-length product gave a wrong SE and a warning)
  v1 <- c(0.20, 0.30, 0.50, 0.70); v2 <- c(0.25, NA, 0.65, 0.72)
  s1 <- c(0.02, 0.05, 0.03, 0.10); s2 <- c(0.02, NA, 0.03, 0.08)
  tab <- mk_tab("sen", vals = list(v1, v2), ses = list(s1, s2))
  expect_no_warning(s <- spc_signals(tab))
  ok <- !is.na(v2)
  a <- rep(1 / 3, 3)
  ct <- attr(s, "centre_table")
  expect_equal(ct$centre[ct$year == 2021], mean(v2[ok]))
  expect_equal(ct$centre_se[ct$year == 2021], sqrt(sum(a^2 * s2[ok]^2)))
  cl <- mean(v2[ok])
  sd_d <- sqrt(s2[ok]^2 + sum(a^2 * s2[ok]^2) - 2 * a * s2[ok]^2)
  expect_equal(s$p_S2_2021[ok], pnorm((v2[ok] - cl) / sd_d,
                                      lower.tail = FALSE))
  expect_true(is.na(s$p_S2_2021[2]) && is.na(s$S2cal_2021[2]))
  # BH over the units with a p-value only
  expect_equal(s$q_S2_2021[ok], p.adjust(s$p_S2_2021[ok], "BH"))
})

test_that("a unit with a value but no SE gives NA calibrated flags, not an error", {
  v1 <- c(0.20, 0.30, 0.50, 0.70); v2 <- c(0.25, 0.28, 0.65, 0.72)
  s1 <- c(0.02, 0.05, 0.03, 0.10); s2 <- c(0.02, NA, 0.03, 0.08)
  tab <- mk_tab("sen", vals = list(v1, v2), ses = list(s1, s2))
  expect_no_error(s <- spc_signals(tab))
  # the 2021 centre line includes r2, whose SE is unknown
  ct <- attr(s, "centre_table")
  expect_true(is.na(ct$centre_se[ct$year == 2021]))
  expect_true(all(is.na(s$S2cal_2021)))
  expect_false(anyNA(s$S2cal_2018))
  # S3*: NA for r2 only
  expect_equal(is.na(s$S3cal), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(s$S2_2021, v2 > mean(v2))   # the rule flags are unaffected
})

test_that("a zero-SD difference is significant exactly when positive (audit)", {
  # median centre (treated as fixed) and a unit with a zero SE below it:
  # the old code gave it p = 0, i.e. an S2* flag below the centre line
  tab <- mk_tab("fgt0", vals = list(c(0, 0.3, 0.5), c(0, 0.3, 0.5)),
                ses = list(c(0, 0.02, 0.02), c(0, 0.02, 0.02)))
  s <- spc_signals(tab, centre = "median")
  expect_equal(s$p_S2_2021[1], 1)
  expect_false(s$S2cal_2021[1])
  expect_true(all(!s$S2cal_2021 | s$S2_2021))
  # all SEs zero: p is 0 above the centre line and 1 otherwise
  tz <- mk_tab("fgt0", vals = list(c(0.1, 0.3, 0.5), c(0.1, 0.4, 0.5)),
               ses = list(c(0, 0, 0), c(0, 0, 0)))
  sz <- spc_signals(tz)
  expect_equal(sz$p_S2_2021, as.numeric(!(c(0.1, 0.4, 0.5) > mean(c(0.1, 0.4, 0.5)))))
  expect_equal(sz$p_S3, c(1, 0, 1))
  expect_equal(sz$S3cal, sz$S3)
})

test_that("wide index tables give NA, never Inf or NaN, for undefined growth", {
  # r1 rises from a zero base (simple rate undefined); r3 is zero in both
  # profiles (both rates undefined)
  tab <- mk_tab("fgt0", vals = list(c(0, 0.3, 0), c(0.1, 0.3, 0)))
  w <- as.data.frame(spc_layout(tab, "wide"))
  expect_true(is.na(w$fgt0_change[1]) && is.na(w$fgt0_change[3]))
  expect_false(any(is.infinite(w$fgt0_change) | is.nan(w$fgt0_change)))
  expect_equal(w$fgt0_change[2], 0)
  tm <- mk_tab("fgt0", vals = list(c(0, 0.3, 0), c(0.1, 0.3, 0)),
               growth = "midpoint")
  wm <- as.data.frame(spc_layout(tm, "wide"))
  expect_equal(wm$fgt0_change[1:2], c(200, 0))
  expect_true(is.na(wm$fgt0_change[3]) && !is.nan(wm$fgt0_change[3]))
  # the signals agree: flags explain the NA, S3 is still evaluated
  s <- spc_signals(tab, calibrated = FALSE)
  expect_equal(s$growth_flag, c("zero_baseline", "ok", "zero_baseline"))
  expect_equal(s$S3, c(TRUE, FALSE, FALSE))
  # on real synthetic data
  p <- p3_profile()
  w2 <- as.data.frame(spc_indices(p, indices = c("fgt0", "fgt2"),
                                  se = "none"))
  ch <- unlist(w2[grep("_change$", names(w2))])
  expect_false(any(is.infinite(ch) | is.nan(ch)))
})
