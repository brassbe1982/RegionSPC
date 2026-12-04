test_that("WAEMU specification has 103 regions and the legacy merges", {
  spec <- bloc_waemu()
  expect_s3_class(spec, "bloc_spec")
  expect_equal(nrow(spec$countries), 8)
  expect_equal(length(unique(spec$regions$region_id)), 103)
  expect_equal(sort(unique(spec$regions$region_id)), 1:103)
  cw <- spec$regions
  id <- function(cc, code) cw$region_id[cw$country == cc & cw$code == code]
  expect_equal(id("MLI", 11), id("MLI", 7))    # Menaka -> Gao
  expect_equal(id("MLI", 10), id("MLI", 6))    # Taoudenit -> Timbuktu
  expect_equal(id("TGO", 6), id("TGO", 1))     # Lome -> Maritime
  expect_equal(cw$region[cw$country == "MLI" & cw$code == 11], "Gao")
  expect_equal(nrow(spec$poverty_lines), 16)
  expect_equal(poverty_line(spec, "BFA", 2021), 247861.5, tolerance = 1e-6)
  expect_equal(poverty_line(spec, "civ", 2018), 345520.3, tolerance = 1e-6)
  expect_equal(spec$legacy$poverty_lines$poverty_line, c(194628.8, 247806))
  expect_output(print(spec), "103 monitoring regions")
})

test_that("bloc_spec validates its input", {
  ok <- list(name = "T",
             countries = data.frame(country = "AAA", name = "A", admin_level = 1),
             regions = data.frame(country = "AAA", code = 1:2,
                                  region = c("N", "S"), region_id = 1:2),
             poverty_lines = data.frame(country = "AAA", year = 2020,
                                        poverty_line = 10))
  expect_s3_class(do.call(bloc_spec, ok), "bloc_spec")
  bad <- ok; bad$regions$region_id <- c(1L, 1L)
  expect_error(do.call(bloc_spec, bad), "region_id")
  bad <- ok; bad$poverty_lines$poverty_line <- -1
  expect_error(do.call(bloc_spec, bad), "positive")
  bad <- ok; bad$regions$country <- "ZZZ"
  expect_error(do.call(bloc_spec, bad), "countries")
  bad <- ok; bad$countries$admin_level <- NULL
  expect_error(do.call(bloc_spec, bad), "admin_level")
})

test_that("YAML round trip preserves the specification", {
  skip_if_not_installed("yaml")
  f <- file.path(tempdir(), "spec_test.yml")
  on.exit(unlink(f))
  spec <- bloc_waemu()
  write_bloc_spec(spec, f)
  s2 <- read_bloc_spec(f)
  expect_equal(s2$regions$region_id, spec$regions$region_id)
  expect_equal(s2$regions$region, spec$regions$region)
  expect_equal(s2$poverty_lines, spec$poverty_lines)
  expect_equal(s2$legacy$poverty_lines$poverty_line, c(194628.8, 247806))
  expect_equal(s2$countries$name, spec$countries$name)
})
