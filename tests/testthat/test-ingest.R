test_that("both BFA welfare files read and harmonise to the same schema", {
  f18 <- raw_file("ehcvm_welfare_bfa2018.csv")
  f21 <- raw_file("ehcvm_welfare_2b_bfa2021.csv")
  skip_if_not(file.exists(f18) && file.exists(f21), "raw BFA files not available")
  a <- read_ehcvm_welfare(f18)
  b <- read_ehcvm_welfare(f21)
  core <- ehcvm_core_columns()
  expect_identical(names(a)[seq_along(core)], core)
  expect_identical(names(b)[seq_along(core)], core)
  expect_identical(vapply(a[core], class, ""), vapply(b[core], class, ""))
  expect_equal(nrow(a), 7010)
  expect_equal(nrow(b), 3227)    # sub-sample: schema checks only
  expect_equal(unique(a$country), "BFA")
  expect_equal(unique(b$country), "BFA")   # "bfa" upper-cased
  expect_equal(attr(b, "renamed"), c(halfa = "halfab", hhweight2021 = "hhweight"))
  expect_true(all(c("hhweight_panel", "hethnie", "halfa2", "dtet", "zaemil",
                    "p0", "p1", "p2") %in% attr(b, "extra_columns")))
  expect_length(attr(a, "extra_columns"), 0)
  expect_false(anyNA(b$halfab))
  expect_false(anyNA(b$hhweight))
  # the _2b_ file carries zref 247,806 for 2021; the full file 247,861.5
  expect_warning(p <- harmonise_profiles(a, b), "BFA 2021")
  expect_s3_class(p, "spc_profile")
  expect_equal(sort(unique(p$year)), c(2018L, 2021L))
  expect_equal(length(unique(p$region)), 13)
  expect_true(all(p$region_id %in% bloc_waemu()$regions$region_id))
  expect_true(all(is.na(p$hethnie[p$year == 2018])))
  expect_equal(unique(p$poverty_line[p$year == 2021]), 247806)
  expect_no_warning(p2 <- harmonise_profiles(a, b, use_spec_lines = TRUE))
  expect_equal(unique(p2$poverty_line[p2$year == 2021]),
               poverty_line(bloc_waemu(), "BFA", 2021))
})

test_that("harmonised strata use survey region codes, not merged regions", {
  tg <- subset(waemu_synthetic, country == "TGO" & year == 2018)
  mar <- tg$region == 1
  tg$region[mar & tg$grappe %% 2 == 0] <- 6      # Lome commune -> Maritime
  p <- harmonise_profiles(read_ehcvm_welfare_df(tg))
  expect_true(all(p$region[p$region_code == 6] == "Maritime"))
  st <- unique(p$strata[p$region == "Maritime"])
  expect_true(any(grepl("^TGO:2018:6:", st)) && any(grepl("^TGO:2018:1:", st)))
  expect_equal(length(unique(p$strata)),
               nrow(unique(p[, c("region_code", "milieu")])))
  fx <- readRDS(test_path("fixtures", "legacy_fixture.rds"))
  fx$region <- ifelse(fx$NAME_2 == "Centre", 3, 1)
  lp <- legacy_profile(fx)
  expect_equal(lp$strata, paste(lp$country, lp$year, fx$region, fx$milieu,
                                sep = ":"))
})

test_that("ingest harmonises a 2021-style file written to tempdir", {
  f <- file.path(tempdir(), "ehcvm_welfare_toy21.csv")
  on.exit(unlink(f))
  toy <- subset(waemu_synthetic, year == 2021)
  names(toy)[names(toy) == "hhweight"] <- "hhweight2021"
  toy$country <- tolower(toy$country)
  toy$halfa <- 1
  toy$zae <- NULL
  utils::write.csv(toy, f, row.names = FALSE)
  w <- read_ehcvm_welfare(f)
  expect_true(all(c("halfab", "hhweight", "zae") %in% names(w)))
  expect_true(all(is.na(w$zae)))
  expect_true(all(w$country %in% c("BFA", "CIV", "TGO")))
  w18 <- read_ehcvm_welfare_df(subset(waemu_synthetic, year == 2018))
  p <- harmonise_profiles(w18, w)
  expect_equal(nrow(p), nrow(waemu_synthetic))
  expect_error(harmonise_profiles(transform(w18, region = 99)), "crosswalk")
})

test_that("as_profile validates and prints", {
  p <- as_profile(waemu_synthetic)
  expect_s3_class(p, "spc_profile")
  expect_true(all(grepl("^(BFA|CIV|TGO):", p$cluster)))
  expect_equal(length(unique(p$strata)),
               nrow(unique(p[, c("country", "year", "region", "milieu")])))
  expect_output(print(p), "spc_profile")
  bad <- waemu_synthetic; bad$hhsize[1] <- 0
  expect_error(as_profile(bad), "household size")
  expect_error(as_profile(waemu_synthetic, weight = "nope"), "not found")
  expect_s3_class(p[1:10, ], "spc_profile")
})

test_that("legacy_profile maps the legacy columns", {
  fx <- readRDS(test_path("fixtures", "legacy_fixture.rds"))
  p <- legacy_profile(fx)
  expect_equal(p$region, fx$NAME_2)
  expect_equal(p$country, fx$GID_0)
  expect_equal(p$region_id, as.integer(fx$region_2))
  expect_equal(p$total, fx$dtot)
})
