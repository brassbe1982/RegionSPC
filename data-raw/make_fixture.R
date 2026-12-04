# Builds the small legacy-replication fixture shipped with the tests:
# 2 regions x 2 years, 40 households each, with the column layout of the
# legacy household table. All household values are SIMULATED (no EHCVM
# microdata are shipped); only the two regions' names and indices and the
# national poverty lines (country-level figures) are real. The targets are
# computed by the legacy formulas, calling ineq directly as the legacy
# script did (Atkinson, Gini, Watts, Sen, Foster; Burkina Faso lines;
# midpoint growth). Abidjan 2018 has no poor household at the Burkina Faso
# line (an edge case of the published table). Run from the package root:
#   Rscript data-raw/make_fixture.R
library(ineq)
set.seed(20261204)
zl <- c("2018" = 194628.8, "2021" = 247806)            # legacy (BFA) lines
own <- list(BFA = c("2018" = 194628.78125, "2021" = 247861.546875),
            CIV = c("2018" = 345520.25, "2021" = 369516.4375))
reg <- data.frame(NAME_2 = c("Centre", "Abidjan"), GID_0 = c("BFA", "CIV"),
                  region_2 = c("48", "1"), stringsAsFactors = FALSE)
sim <- function(r, y, n = 40) {
  k <- zl[[as.character(y)]]
  lr <- switch(paste(reg$NAME_2[r], y),
    "Centre 2018" = stats::rnorm(n, 0.45, 0.70),
    "Centre 2021" = stats::rnorm(n, 0.55, 0.60),
    "Abidjan 2018" = stats::runif(n, 0.15, 2.60),    # nobody below the line
    "Abidjan 2021" = stats::rnorm(n, 1.20, 0.65))
  hs <- sample(1:12, n, replace = TRUE, prob = c(8, 10, 12, 12, 11, 10, 9, 8, 7, 6, 4, 3))
  dtot <- round(k * exp(lr) * hs, 1)
  fsh <- stats::runif(n, 0.3, 0.7)
  data.frame(NAME_2 = reg$NAME_2[r], GID_0 = reg$GID_0[r],
             region_2 = reg$region_2[r], year = as.numeric(y),
             hhweight = round(stats::runif(n, 40, 700), 4),
             grappe = as.numeric(100 * r + sample(1:8, n, replace = TRUE)),
             milieu = as.numeric(sample(1:2, n, replace = TRUE)),
             vague = as.numeric(sample(1:2, n, replace = TRUE)),
             hhsize = as.numeric(hs), dali = round(dtot * fsh, 1),
             dnal = dtot - round(dtot * fsh, 1), dtot = dtot,
             zref = own[[reg$GID_0[r]]][[as.character(y)]],
             stringsAsFactors = FALSE)
}
fx <- do.call(rbind, lapply(1:2, function(r) rbind(sim(r, 2018), sim(r, 2021))))
rownames(fx) <- NULL
stopifnot(all(fx$dtot[fx$NAME_2 == "Abidjan" & fx$year == 2018] /
                fx$hhsize[fx$NAME_2 == "Abidjan" & fx$year == 2018] > zl[["2018"]]))

# targets: the legacy script, verbatim logic
CapSpendg <- fx$dtot / fx$hhsize
pc <- function(x, y) ((y - x) / ((y + x) / 2)) * 100
tg <- do.call(rbind, lapply(c("Abidjan", "Centre"), function(r) {
  f <- function(y) {
    x <- CapSpendg[fx$NAME_2 == r & fx$year == y]; k <- zl[[as.character(y)]]
    c(Atkinson = Atkinson(x, parameter = 0.5, na.rm = TRUE),
      Gini = Gini(x, corr = FALSE, na.rm = TRUE),
      watts = Watts(x, k), sen = Sen(x, k),
      foster0 = Foster(x, k, parameter = 0),
      foster1 = Foster(x, k, parameter = 1))
  }
  a <- f(2018); b <- f(2021)
  v <- c(stats::setNames(a, paste0(names(a), "_2018")),
         stats::setNames(b, paste0(names(b), "_2021")),
         stats::setNames(pc(a, b), paste0(names(a), "_change")))
  data.frame(NAME_2 = r, t(v), check.names = FALSE)
}))
dir.create("tests/testthat/fixtures", showWarnings = FALSE)
saveRDS(fx, "tests/testthat/fixtures/legacy_fixture.rds")
utils::write.csv(tg, "tests/testthat/fixtures/legacy_fixture_targets.csv",
                 row.names = FALSE)
print(tg)
