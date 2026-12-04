test_that("run_monitoring() builds a complete corrected bundle", {
  b <- pipe_bundles()$corrected
  expect_s3_class(b, "spc_bundle")
  expect_identical(b$meta$mode, "corrected")
  expect_setequal(b$meta$steps, c("indices", "signals", "register", "anova",
                                  "mplpms", "link", "policy"))
  expect_length(b$meta$skipped, 0)
  expect_s3_class(b$indices$region, "spc_index_table")
  expect_s3_class(b$indices$country, "spc_index_table")
  expect_s3_class(b$signals$region, "spc_signals")
  expect_true(isTRUE(attr(b$signals$region, "calibrated")))
  expect_s3_class(b$register$rule, "spc_register")
  expect_s3_class(b$register$calibrated, "spc_register")
  expect_s3_class(b$tests$level, "spc_anova")
  expect_null(b$tests$level$fits)
  expect_s3_class(b$mplpms$regional, "mplpms_regional")
  expect_s3_class(b$link, "spc_link")
  expect_s3_class(b$policy$rules, "spc_policy_map")
  expect_s3_class(b$policy$units, "spc_policy_map")
  expect_s3_class(b$geometry, "sf")
  expect_equal(nrow(b$units), 15)
  expect_true(all(c("region_id", "country", "region", "n_2018", "n_2021")
                  %in% names(b$units)))
  expect_identical(b$spec$name, "Synthetic bloc")
  expect_equal(sum(b$meta$profile$households$n), nrow(pipe_sim()))
  expect_true(all(c("RegionSPC", "R", "bundle_format") %in%
                    names(b$meta$versions)))
  expect_equal(b$meta$settings$years, c(2018L, 2021L))
  # the register leaves fgt2 out, as Table 9 does
  e <- attr(b$register$rule, "entries")
  expect_false("fgt2" %in% e$index)
  # the flagged regions of the link are those of the register
  expect_setequal(paste(b$link$country, b$link$region),
                  paste(b$register$rule$country, b$register$rule$region))
})

test_that("legacy bundles use the published computation", {
  b <- pipe_bundles()$legacy
  expect_identical(b$meta$mode, "legacy")
  expect_true(isTRUE(attr(b$indices$region, "legacy")))
  expect_setequal(unique(attr(b$indices$region, "long")$index),
                  c("Atkinson", "Gini", "watts", "sen", "foster0",
                    "foster1"))
  expect_null(b$register$calibrated)
  expect_false(isTRUE(attr(b$signals$region, "calibrated")))
})

test_that("bundles hold aggregates only and stay small", {
  b <- pipe_bundles()$corrected
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  save_bundle(b, f)
  expect_lt(file.size(f), 2e5)
  # no household-level object: no element has as many rows as the profile
  n <- nrow(pipe_sim())
  rows <- function(x) {
    if (is.data.frame(x)) {
      out <- nrow(x)
      for (a in attributes(x)) if (is.data.frame(a)) out <- c(out, nrow(a))
      return(out)
    }
    if (is.list(x)) return(unlist(lapply(x, rows)))
    integer()
  }
  expect_true(all(rows(unclass(b)) < n))
  # no environment (fits, closures) is serialised
  envs <- function(x) {
    if (is.environment(x) || is.function(x)) return(1L)
    if (is.list(x)) return(sum(vapply(x, envs, 1L)))
    0L
  }
  expect_equal(envs(unclass(b)), 0L)
  r <- read_bundle(f)
  expect_s3_class(r, "spc_bundle")
  expect_equal(r$indices$region, b$indices$region)
  expect_error(read_bundle(tempfile()), "not found")
  g <- tempfile(fileext = ".rds")
  saveRDS(list(1), g)
  expect_error(read_bundle(g), "does not hold")
  unlink(g)
  expect_error(save_bundle(list(), f), "spc_bundle")
})

test_that("print, summary and plot methods work", {
  b <- pipe_bundles()$corrected
  expect_output(print(b), "corrected mode")
  expect_output(print(b), "register: 1?[0-9] regions")
  s <- summary(b)
  expect_s3_class(s, "summary.spc_bundle")
  expect_output(print(s), "Regional signals")
  expect_output(print(s), "Phase II")
  for (ty in c("map", "national", "chart", "funnel", "register", "mplpms")) {
    p <- suppressWarnings(plot(b, ty))
    expect_s3_class(p, "ggplot")
  }
  expect_s3_class(plot(b, "map", index = "gini", profile = "change"),
                  "ggplot")
  expect_s3_class(plot(pipe_bundles()$legacy, "chart"), "ggplot")
  nog <- b
  nog$geometry <- NULL
  expect_error(plot(nog, "map"), "no geometry")
  nom <- b
  nom$mplpms <- NULL
  expect_error(plot(nom, "mplpms"), "no Phase II")
})

test_that("steps, prerequisites and a missing Phase II are handled", {
  p <- pipe_profile()
  b <- run_monitoring(NULL, p, steps = "register")
  expect_setequal(b$meta$steps, c("indices", "signals", "register"))
  expect_null(b$tests)
  expect_null(b$geometry)
  expect_identical(b$spec$name, "bloc")
  b2 <- run_monitoring(NULL, p, steps = c("link", "policy"))
  expect_true(all(c("mplpms: no stored fit or extract given",
                    "link: no Phase II extract") %in% b2$meta$skipped))
  expect_null(b2$link)
  # without the link, the policy map is computed from the register
  expect_s3_class(b2$policy$units, "spc_policy_map")
  expect_output(print(b2), "skipped")
  expect_message(run_monitoring(NULL, p, steps = "indices", verbose = TRUE),
                 "Phase I indices")
  # a data frame is turned into a profile
  b3 <- run_monitoring(NULL, as.data.frame(pipe_sim()), steps = "indices",
                       indices = c("gini", "fgt0"))
  expect_setequal(unique(attr(b3$indices$region, "long")$index),
                  c("gini", "fgt0"))
  expect_error(run_monitoring(list(a = 1), p), "bloc_spec")
})

test_that("the Phase II extract accepts several forms", {
  p <- pipe_profile()
  rg <- pipe_regional()
  b1 <- run_monitoring(NULL, p, steps = c("mplpms", "link"),
                       mplpms_fit = rg)
  expect_s3_class(b1$mplpms$regional, "mplpms_regional")
  expect_s3_class(b1$link, "spc_link")
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  ex <- pipe_extract()
  ex$settings <- list(copula = "N", starts = data.frame(a = 1:3))
  ex$unused <- 1:10
  saveRDS(ex, f)
  b2 <- run_monitoring(NULL, p, steps = "mplpms", mplpms_fit = f)
  expect_identical(b2$mplpms$name, "synthetic_N")
  expect_null(b2$mplpms$unused)
  expect_null(b2$mplpms$settings$starts)
  expect_error(run_monitoring(NULL, p, steps = "mplpms",
                              mplpms_fit = list(a = 1)), "mplpms_fit")
  expect_error(run_monitoring(NULL, p, steps = "mplpms",
                              mplpms_fit = tempfile()), "not found")
})

test_that("a stored mplpms fit is turned into an extract", {
  skip_on_cran()
  skip_if_not_installed("GJRM")
  set.seed(1)
  sim <- mplpms_simulate(n = 500, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  fit <- suppressWarnings(mplpms(sim$data, formula = f))
  ex <- RegionSPC:::.as_mplpms_extract(fit)
  expect_s3_class(ex$regional, "mplpms_regional")
  expect_true(all(c("name", "settings", "regional") %in% names(ex)))
  expect_false(inherits(ex, "mplpms"))
  expect_true(is.null(ex$table) || is.data.frame(ex$table))
})

test_that("spc_bundle() validates its parts", {
  b <- pipe_bundles()$corrected
  x <- spc_bundle(indices = b$indices, signals = b$signals)
  expect_s3_class(x, "spc_bundle")
  expect_identical(x$meta$mode, "corrected")
  expect_setequal(x$meta$steps, c("indices", "signals"))
  expect_equal(nrow(x$units), 15)
  expect_identical(x$spec$name, "bloc")
  expect_error(spc_bundle(indices = b$signals), "spc_index_table")
  expect_error(spc_bundle(indices = b$indices$region), "list of")
  expect_error(spc_bundle(link = data.frame()), "spc_link")
  expect_error(spc_bundle(geometry = data.frame()), "sf")
  expect_error(spc_bundle(spec = list()), "bloc_spec")
  y <- spc_bundle(tests = list(level = spc_anova(b$indices$region, "gini",
                                                 profile = 2021)))
  expect_null(y$tests$level$fits)
  l <- spc_bundle(indices = pipe_bundles()$legacy$indices)
  expect_identical(l$meta$mode, "legacy")
})

test_that("compare_legacy() diffs every component", {
  bb <- pipe_bundles()
  er <- compare_legacy(bb$legacy, bb$corrected)
  expect_s3_class(er, "spc_errata")
  expect_output(print(er), "legacy vs corrected")
  expect_identical(er$dropped, "foster0")
  # 5 matched indices x 15 regions x (2 years + growth), and 3 countries
  ii <- er$indices
  expect_equal(nrow(ii[ii$level == "region", ]), 5 * 15 * 3)
  expect_equal(nrow(ii[ii$level == "country", ]), 5 * 3 * 3)
  expect_setequal(unique(ii$index), c("atkinson", "gini", "watts", "sen",
                                      "fgt0"))
  expect_true(all(ii$legacy_index[ii$index == "fgt0"] == "foster1"))
  # values agree with the bundles
  sl <- as.data.frame(bb$legacy$signals$region)
  sc <- as.data.frame(bb$corrected$signals$region)
  r <- ii[ii$level == "region" & ii$index == "fgt0" & ii$year == "2021" &
            ii$region == "Region 7", ]
  expect_equal(r$legacy, sl$value_2021[sl$index == "foster1" &
                                          sl$region == "Region 7"])
  expect_equal(r$corrected, sc$value_2021[sc$index == "fgt0" &
                                             sc$region == "Region 7"])
  expect_equal(r$diff, r$corrected - r$legacy)
  g <- ii[ii$year == "growth", ]
  expect_equal(g$sign_change, sign(g$legacy) * sign(g$corrected) < 0)
  # signals
  s <- er$signals
  expect_equal(nrow(s[s$level == "region", ]), 5 * 15)
  expect_true(all(c("S2_2021_legacy", "S2_2021_corrected", "S3_legacy",
                    "S3_corrected", "priority_legacy", "priority_corrected",
                    "changed") %in% names(s)))
  ch <- with(s, S2_2018_legacy != S2_2018_corrected |
               S2_2021_legacy != S2_2021_corrected |
               S3_legacy != S3_corrected |
               priority_legacy != priority_corrected)
  expect_equal(s$changed, ch)
  # register
  rg <- er$register
  expect_setequal(paste(rg$country, rg$region)[rg$in_legacy],
                  paste(bb$legacy$register$rule$country,
                        bb$legacy$register$rule$region))
  expect_true(all(rg$status[rg$in_legacy & rg$in_corrected] == "kept"))
  expect_true(all(rg$status[rg$in_legacy & !rg$in_corrected] == "dropped"))
  expect_true("in_calibrated" %in% names(rg))
  # tests
  expect_true(all(c("F_legacy", "p_legacy", "F_corrected", "p_corrected",
                    "changed") %in% names(er$anova)))
  expect_equal(nrow(er$anova), 10)
  # Phase II and link
  expect_equal(er$mplpms$mode, c("legacy", "corrected"))
  expect_true(all(c("reading_legacy", "reading_corrected") %in%
                    names(er$link)))
  expect_equal(er$summary$component, c("indices", "growth_rates", "signals",
                                       "register", "anova"))
  expect_warning(compare_legacy(bb$corrected, bb$corrected), "legacy mode")
  expect_error(compare_legacy(bb$legacy, list()), "spc_bundle")
})

test_that("run_monitoring() uses the WAEMU geometry by default", {
  skip_on_cran()
  w <- read_ehcvm_welfare_df(waemu_synthetic)
  p <- harmonise_profiles(w)
  b <- run_monitoring(bloc_waemu(), p, steps = c("indices", "signals"),
                      indices = c("gini", "fgt0"))
  expect_s3_class(b$geometry, "sf")
  expect_identical(b$spec$name, "WAEMU")
  expect_true("Burkina Faso" %in% b$spec$countries$name)
  expect_s3_class(suppressWarnings(plot(b, "map")), "ggplot")
})
