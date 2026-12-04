# P12 review (REVIEW_P12.md): print methods keep within 70 columns and use
# singular nouns for one item; index, signal and unit tables are in natural
# order ("Region 9" before "Region 10"); intercepts get no percentage effect
# (that part is tested with the GJRM fit in test-mplpms.R).

widths_ok <- function(x, width = 70) {
  out <- capture.output(print(x))
  expect_true(all(nchar(out) <= width),
              info = paste(out[nchar(out) > width], collapse = "\n"))
  invisible(out)
}

small_bloc <- function() {
  simulate_bloc(n_countries = 3, regions_per_country = 4, ea_per_region = 4,
                hh_per_ea = 6, population_seed = 1, seed = 2,
                truth = FALSE)
}

test_that(".wrap_line() wraps long lines at spaces and leaves short ones", {
  l <- paste("  theta range: 0.5003 to 0.5591; tau range: 0.3335 to 0.3777;",
             "share at boundary 0")
  w <- RegionSPC:::.wrap_line(l)
  expect_gt(length(w), 1)
  expect_true(all(nchar(w) <= 70))
  expect_identical(strsplit(paste(w, collapse = " "), " +")[[1]],
                   strsplit(l, " +")[[1]])
  expect_match(w[2], "^      \\S")            # own indent (2) + 4
  short <- "  clusters: 306  strata: 173"
  expect_identical(RegionSPC:::.wrap_line(short), short)
  long_word <- strrep("x", 90)
  expect_identical(RegionSPC:::.wrap_line(long_word), long_word)
  expect_output(RegionSPC:::.catw("a", NULL, 1:2, "\n", "b\n"), "a12\nb")
})

test_that("counts take a singular noun for one item", {
  nn <- RegionSPC:::.nn
  expect_identical(nn(1, "region"), "1 region")
  expect_identical(nn(2, "region"), "2 regions")
  expect_identical(nn(1, "country", "countries"), "1 country")
  expect_identical(nn(3456, "household"), "3,456 households")
})

test_that("regularity and regional prints stay within 70 columns", {
  r <- structure(list(regular = TRUE, pd = TRUE, eigen_min = 218.1234,
                      eigen_max = 1.4567e10, max_grad = 7.4567e-10,
                      theta_range = c(0.50031234, 0.55912345),
                      tau_range = c(0.33351234, 0.37771234),
                      boundary_share = 0.0012345),
                 class = "mplpms_regular")
  out <- widths_ok(r)
  expect_true(any(grepl("tau range: 0.3335 to 0.3777", out, fixed = TRUE)))
  expect_true(any(grepl("share of households at the boundary: 0.00123",
                        out, fixed = TRUE)))
  reg <- structure(list(
    effects = data.frame(region_id = rep(paste0("r", 1:9), 5),
                         parameter = rep(c("mu1", "mu2", "sigma1", "sigma2",
                                           "theta"), each = 9)),
    parameters = data.frame(tau = c(0.3391234, 0.3721234),
                            sigma1 = c(0.4811234, 0.4881234),
                            sigma2 = c(0.6041234, 0.6051234)),
    percent = data.frame(parameter = "mu1", term = c("(Intercept)", "x1"),
                         estimate = c(13, 0.18), percent = c(NA, 19.7))),
    class = "mplpms_regional")
  out <- widths_ok(reg)
  expect_identical(out[1], "<mplpms_regional> 9 regions")
  expect_true(any(grepl("intercepts are NA", out)))
  # an extract saved before the fix (intercept percentages stored): no note
  reg$percent$percent[1] <- 4.4e7
  expect_false(any(grepl("intercepts are NA", capture.output(print(reg)))))
})

test_that("bundle, register, profile, index and signal prints: width and plurals", {
  local_reproducible_output(width = 70)
  s <- small_bloc()
  p <- as_profile(s, region_id = "region_id", strata = "strata")
  out <- widths_ok(p)
  expect_match(out[1], "3 countries, 12 regions$")
  out1 <- capture.output(print(p[p$region_id == 1, ]))
  expect_match(out1[1], "1 country, 1 region$")
  tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0"))
  out <- widths_ok(tab)
  expect_match(out[1], "2 indices x 12 groups x 2 years")
  sig <- spc_signals(tab)
  out <- widths_ok(sig)
  expect_match(out[1], "24 rows: 12 regions x 2 indices")
  t1 <- spc_indices(p, by = "region", indices = "fgt0")
  expect_match(capture.output(print(t1))[1], "1 index x 12 groups")
  # a register with exactly one region
  one <- mk_tab("fgt0", vals = list(c(0.5, 0.1), c(0.6, 0.05)))
  rg <- spc_register(spc_signals(one, calibrated = FALSE), top_n = 3)
  expect_equal(nrow(rg), 1)
  out <- widths_ok(rg)
  expect_match(out[1], "^<spc_register> 1 region flagged \\(top 3 per chart\\)")
  # bundle
  r <- unique(s[, c("country", "region", "region_id")])
  cc <- unique(r$country)
  spec <- bloc_spec(name = "Simulated union",
                    countries = data.frame(country = cc, name = cc,
                                           admin_level = 1),
                    regions = data.frame(country = r$country,
                                         code = r$region_id,
                                         region = r$region,
                                         region_id = r$region_id),
                    poverty_lines = unique(data.frame(
                      country = s$country, year = s$year,
                      poverty_line = s$zref)),
                    currency = "SIM")
  b <- run_monitoring(spec, p, steps = c("indices", "signals", "register"),
                      indices = c("gini", "fgt0"))
  out <- widths_ok(b)
  expect_true(any(grepl("^  units: 12 regions in 3 countries$", out)))
  expect_true(any(grepl("^  register: [0-9]+ regions \\(top 5 per chart\\)",
                        out)))
  b$register$calibrated <- as.data.frame(b$register$rule)[1, ]
  out <- widths_ok(b)
  expect_true("  calibrated register: 1 region" %in% out)
  expect_false(any(grepl("(^|[^0-9])1 (regions|countries)", out)))
  # natural order of the units of the bundle
  expect_identical(b$units$region,
                   paste("Region", 1:12))
})

test_that("index and signal tables are in natural order of the regions", {
  key <- RegionSPC:::.natural_key
  x <- c("Region 10", "Region 9", NA, "Region 1", "Region 2b", "Region 2a")
  expect_identical(x[order(key(x))],
                   c("Region 1", "Region 2a", "Region 2b", "Region 9",
                     "Region 10", NA))
  expect_identical(key(c("Atakora", "Dakar")), c("Atakora", "Dakar"))
  s <- small_bloc()
  p <- as_profile(s, region_id = "region_id", strata = "strata")
  tab <- spc_indices(p, by = "region", indices = "fgt0")
  w <- as.data.frame(tab)
  expect_identical(w$region, paste("Region", 1:12))
  lg <- spc_layout(tab, "long")
  expect_identical(unique(lg$region), paste("Region", 1:12))
  ci <- confint(tab)
  expect_identical(ci$region[ci$year == 2021], paste("Region", 1:12))
  sg <- as.data.frame(spc_signals(tab))
  expect_identical(sg$region, paste("Region", 1:12))
  # names without digits keep the usual alphabetical order (WAEMU names)
  ph <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
  wt <- as.data.frame(spc_indices(ph, by = "region", indices = "fgt0",
                                  se = "none"))
  expect_identical(wt$region, wt$region[order(wt$country, wt$region)])
  # numeric region codes (as_profile() on the raw file) in numeric order,
  # not "1", "10", "11", ..., "2"
  wc <- as.data.frame(spc_indices(as_profile(waemu_synthetic), by = "region",
                                  indices = "fgt0", se = "none"))
  for (cc in unique(wc$country)) {
    r <- as.integer(wc$region[wc$country == cc])
    expect_identical(r, sort(r))
  }
})
