test_that("legacy mode equals ineq on a real-data subsample", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  skip_if_not_installed("ineq")
  hh <- legacy_households()
  set.seed(42)
  sub <- do.call(rbind, lapply(c("Centre", "Abidjan", "Savanes"), function(r)
    do.call(rbind, lapply(c(2018, 2021), function(y) {
      d <- hh[hh$NAME_2 == r & hh$year == y, ]
      d[sample(nrow(d), 60), ]
    }))))
  tab <- as.data.frame(spc_indices(legacy_profile(sub), by = "region",
                                   legacy = TRUE))
  k <- c("2018" = 194628.8, "2021" = 247806)
  pc <- function(a, b) ((b - a) / ((b + a) / 2)) * 100
  for (r in unique(sub$NAME_2)) {
    f <- function(y) {
      x <- sub$dtot[sub$NAME_2 == r & sub$year == y] /
        sub$hhsize[sub$NAME_2 == r & sub$year == y]
      z <- k[[as.character(y)]]
      c(Atkinson = ineq::Atkinson(x, parameter = 0.5),
        Gini = ineq::Gini(x, corr = FALSE), watts = ineq::Watts(x, z),
        sen = ineq::Sen(x, z), foster0 = ineq::Foster(x, z, parameter = 0),
        foster1 = ineq::Foster(x, z, parameter = 1))
    }
    a <- f(2018); b <- f(2021)
    got <- tab[tab$region == r, ]
    for (i in names(a)) {
      expect_equal(got[[paste0(i, "_2018")]], unname(a[i]), tolerance = 1e-10)
      expect_equal(got[[paste0(i, "_2021")]], unname(b[i]), tolerance = 1e-10)
      expect_equal(got[[paste0(i, "_change")]], unname(pc(a[i], b[i])),
                   tolerance = 1e-10)
    }
  }
})

test_that("legacy mode reproduces the shipped fixture (CRAN-safe)", {
  fx <- readRDS(test_path("fixtures", "legacy_fixture.rds"))
  tg <- utils::read.csv(test_path("fixtures", "legacy_fixture_targets.csv"),
                        check.names = FALSE)
  p <- legacy_profile(fx)
  tab <- as.data.frame(spc_indices(p, by = "region", legacy = TRUE))
  cols <- legacy_index_cols(names(tg))
  expect_length(cols, 18)
  expect_setequal(names(tab)[3:20], cols)
  i <- match(tg$NAME_2, tab$region)
  for (cl in cols) expect_equal(tab[[cl]][i], tg[[cl]], tolerance = 1e-10,
                                label = cl)
})

test_that("native legacy formulas equal ineq", {
  skip_if_not_installed("ineq")
  set.seed(1)
  x <- exp(rnorm(300, 12, 0.8)); k <- 194628.8
  expect_equal(atkinson_index(x, epsilon = 0.5), ineq::Atkinson(x, parameter = 0.5),
               tolerance = 1e-12)
  expect_equal(gini_index(x), ineq::Gini(x, corr = FALSE), tolerance = 1e-12)
  expect_equal(watts_index(x, k), ineq::Watts(x, k), tolerance = 1e-12)
  expect_equal(sen_index(x, k), ineq::Sen(x, k), tolerance = 1e-12)
  # ineq::Foster(parameter = p) has exponent p - 1 (audit finding A2)
  expect_equal(fgt_index(x, k, alpha = 0), ineq::Foster(x, k, parameter = 1),
               tolerance = 1e-12)
  expect_equal(fgt_index(x, k, alpha = 1), ineq::Foster(x, k, parameter = 2),
               tolerance = 1e-12)
  fx <- readRDS(test_path("fixtures", "legacy_fixture.rds"))
  p <- legacy_profile(fx)
  L <- attr(spc_indices(p, by = "region", legacy = TRUE), "long")
  s <- p$region == "Centre" & p$year == 2018
  x <- p$total[s] / p$hhsize[s]
  expect_equal(L$value[L$region == "Centre" & L$year == 2018 & L$index == "foster0"],
               ineq::Foster(x, 194628.8, parameter = 0), tolerance = 1e-12)
})

test_that("legacy mode reproduces every published regional and national index", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  p <- legacy_profile(legacy_households())
  reg <- utils::read.csv(derived_file("legacy_regionPvtyDat.csv"),
                         check.names = FALSE, encoding = "UTF-8")
  nat <- utils::read.csv(derived_file("legacy_nationPvtyDat.csv"),
                         check.names = FALSE, encoding = "UTF-8")
  tr <- as.data.frame(spc_indices(p, by = "region", legacy = TRUE))
  tn <- as.data.frame(spc_indices(p, by = "country", legacy = TRUE))
  cols <- legacy_index_cols(names(reg))
  expect_length(cols, 18)
  expect_equal(nrow(tr), 103)
  expect_equal(nrow(tn), 8)
  expect_identical(names(tr)[3:20], cols)
  i <- match(reg$NAME_2, tr$region)
  j <- match(nat$GID_0, tn$country)
  expect_false(anyNA(i))
  expect_false(anyNA(j))
  for (cl in cols) {
    expect_lt(max(abs(tr[[cl]][i] - reg[[cl]])), 1e-8, label = paste("region", cl))
    expect_lt(max(abs(tn[[cl]][j] - nat[[cl]])), 1e-8, label = paste("nation", cl))
  }
})
