# Precomputed results for the vignettes (P10).
#
# The vignettes never fit a copula regression at build time. This script
# runs the slow steps once, on simulated data only, and stores small rds
# files in vignettes/precomputed/. It also copies the stored WAEMU results
# bundles (aggregates only, no microdata) into inst/extdata/ and the
# aggregate WAEMU limitation results into vignettes/precomputed/.
#
# Run from the package root:
#   Rscript data-raw/vignette_precompute.R
# with REGIONSPC_ROOT set to the project folder holding
# 05_Data-and-results/ (optional; only for the WAEMU aggregates).

pkgload::load_all(".", quiet = TRUE)
out <- file.path("vignettes", "precomputed")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path("inst", "extdata"), showWarnings = FALSE,
           recursive = TRUE)
save_small <- function(x, name) {
  f <- file.path(out, paste0(name, ".rds"))
  saveRDS(x, f, compress = "xz")
  message(name, ": ", round(file.size(f) / 1024, 1), " KB")
}
tm <- list()
timed <- function(name, expr) {
  t0 <- proc.time()[["elapsed"]]
  v <- force(expr)
  tm[[name]] <<- proc.time()[["elapsed"]] - t0
  v
}

# ---------------------------------------------------------------------------
# Phase II on simulated data
set.seed(2025)
sim <- mplpms_simulate(n = 1500, n_regions = 9, ncol = 3, tau = 0.35)
f <- mplpms_formula(sim$data, mean_covariates = c("year", "x1", "x2"),
                    disp_covariates = "year", country_re = TRUE,
                    xt = sim$adjacency)
fit <- timed("fit_N", mplpms(sim$data, formula = f))
set.seed(1)
tab_mean <- mplpms_table(list(gauss = fit), n.sim = 200)
set.seed(1)
tab_gjrm <- mplpms_table(list(gauss = fit), n.sim = 200,
                         interval = "gjrm_summary")
reg <- mplpms_regional(fit, geometry = sim$geometry)
pr <- mplpms_probs(fit, "bloc_mean")
pr$households <- NULL
pr_pl <- mplpms_probs(fit, "poverty_line", by = "country")
pr_pl$households <- NULL
cmp <- timed("compare", mplpms_compare(sim$data, copulas = c("N", "C0", "F"),
                                       formula = f, n.sim = 100,
                                       keep_fits = FALSE))
pit <- mplpms_pit(fit, covariates = "x2")
save_small(list(
  sim_geometry = sim$geometry, truth = sim$truth,
  fit_print = utils::capture.output(print(fit)),
  regularity = fit$regularity, aic = AIC(fit), bic = BIC(fit),
  time_min = fit$time, formula_print = utils::capture.output(print(f)),
  table_mean = tab_mean, table_gjrm = tab_gjrm,
  regional = reg, probs = pr, probs_pl = pr_pl,
  compare = cmp$table, pit = pit[, intersect(c("region_id", "u1", "u2",
                                               "z1", "z2", "x2", "weight"),
                                             names(pit))],
  timings = tm), "phase2")

# ---------------------------------------------------------------------------
# Limitations on simulated data (GJRM / mgcv steps)
lim <- list()
p <- as_profile(waemu_synthetic)
lim$margin_select <- timed("margin_select", margin_select_subgroup(
  p, by = "gender", margins = c("LN", "GA", "DAGUM"),
  covariates = c("year", "hhsize"), n_max = 600))
set.seed(6)
sim6 <- mplpms_simulate(n = 1500, n_regions = 12, ncol = 4)
lim$adjacency <- timed("adjacency", adjacency_sensitivity(
  sim6$data, types = c("rook", "queen", "knn"), reference = "rook",
  geometry = sim6$geometry, covariates = c("year", "x1", "x2"),
  k = 3))$comparison
set.seed(4)
sim4 <- mplpms_simulate(n = 1500, n_regions = 6, ncol = 3)
ds <- timed("shift", dependence_shift(sim4$data,
                                      mean_covariates = c("year", "x1"),
                                      disp_covariates = "year",
                                      region_smooth = "re", recode = "none"))
lim$shift <- ds$regions
set.seed(7)
sim7 <- mplpms_simulate(n = 1200, n_regions = 6, ncol = 3)
d7 <- sim7$data
d7$cluster <- paste(d7$region_id, sample(1:8, nrow(d7), TRUE))
d7$strata <- d7$region_id
f7 <- mplpms_formula(d7, mean_covariates = "x1",
                     disp_covariates = character(), country_re = FALSE,
                     region_smooth = "re")
lim$design <- timed("design", design_bootstrap(d7, formula = f7, B = 8,
                                               cores = 1,
                                               recode = "none"))$summary
lim$timings <- tm[setdiff(names(tm), c("fit_N", "compare"))]
save_small(lim, "limitations")

# ---------------------------------------------------------------------------
# Stored WAEMU results: bundles (aggregates only) and limitation tables
root <- Sys.getenv("REGIONSPC_ROOT", "../..")
res <- file.path(root, "05_Data-and-results")
if (dir.exists(res)) {
  for (m in c("corrected", "legacy")) {
    b <- read_bundle(file.path(res, "bundles",
                               paste0("waemu_bundle_", m, ".rds")))
    # aggregates only: drop anything at household level, if present
    for (k in c("probs_mean", "probs_mean_year", "probs_pl"))
      if (!is.null(b$mplpms[[k]])) b$mplpms[[k]]$households <- NULL
    save_bundle(b, file.path("inst", "extdata",
                             paste0("waemu_bundle_", m, ".rds")))
  }
  rd <- function(f) utils::read.csv(file.path(res, "results", f),
                                    stringsAsFactors = FALSE)
  save_small(list(
    margin_best = rd("p5_margin_select_best.csv"),
    local_copula_country = rd("p5_local_copula_country.csv"),
    adjacency = rd("p5_adjacency_comparison.csv"),
    design = rd("p5_design_bootstrap_summary.csv"),
    shift = rd("p5_dependence_shift_tests.csv"),
    flags = rd("p5_calibrated_vs_rule_flags.csv")), "waemu_limitations")
}
print(tm)
