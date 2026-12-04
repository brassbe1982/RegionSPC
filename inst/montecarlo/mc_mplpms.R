# Monte Carlo study (c): recovery of the MPLPMS parameters (means, scales,
# Kendall's tau) and of the regional effects
#
#   Rscript mc_mplpms.R reps=50 cores=2 [out=<dir>] [seed=20261204]
#
# Requires GJRM. Each replicate fits two Gaussian-copula log-normal MPLPMS
# with an MRF regional smoother in both mean equations (about 10-30 s each):
#   A "covariates": mplpms_simulate(n = 3000, 25 regions on a 5 x 5 grid,
#      tau = 0.35), the simulator of the package tests (covariates x1, x2,
#      a year effect, smooth regional fields, independent households, and
#      non-informative log-normal sampling weights of log-SD 0.6, i.e. a
#      Kish weighting effect of about 1.43). mplpms() normalises the weights
#      and the likelihood treats them as frequency weights, so the
#      model-based intervals undercover here even without clustering
#      (model SE / empirical SD about 0.7-0.87): it is the weighting, not
#      the clustering, that is measured in A;
#   B "bloc_design": simulate_bloc() on a grid of 3 countries x 8 regions,
#      2 profiles, 6 enumeration areas of 10 households per region and
#      profile (2,880 households), MRF regional effects (SD 0.25) plus
#      country effects (SD 0.15), urban/rural strata, design weights and an
#      intra-cluster correlation of 0.1 that the model ignores; responses are
#      per-capita food and non-food consumption.
# The MRF effects are compared with the true regional effects (country plus
# region, centred): correlation, RMSE and pointwise 95% coverage.
# The tau interval comes from posterior simulation (n.sim = 200), whose
# draws depend on the random number stream; rerunning a replicate
# reproduces every estimate exactly and the tau bounds to about 3e-3.
#
# Outputs (in out/): mc_mplpms.csv (parameters), mc_mplpms_effects.csv
# (regional effects), mc_mplpms_info.csv; raw results in out/raw/.

local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else
    getwd()
  source(file.path(here, "mc_common.R"), local = globalenv())
})
opt <- mc_args(list(reps = 4, cores = 2, seed = 20261204,
                    out = file.path(mc_script_dir(), "results")))
mc_load()
if (!requireNamespace("GJRM", quietly = TRUE))
  stop("mc_mplpms.R needs the GJRM package.", call. = FALSE)
dirs <- mc_out_dirs(opt$out)
t_start <- Sys.time()

bloc_design <- list(n_countries = 3L, regions_per_country = 8L,
                    years = c(2018L, 2021L), ea_per_region = 6L,
                    hh_per_ea = 10L, icc = 0.1, region_effect = "mrf",
                    region_sd = 0.25, country_sd = 0.15, tau = 0.35,
                    truth = FALSE, population_seed = 11L)

fit_summary <- function(fit, truth_par, truth_eff, scenario, b) {
  tb <- mplpms_table(list(fit), n.sim = 200)
  rg <- mplpms_regional(fit)
  pc <- rg$percent
  z <- stats::qnorm(0.975)
  par <- data.frame(parameter = c("tau", "sigma1", "sigma2"),
                    est = c(tb$tau, tb$sigma1, tb$sigma2),
                    lower = c(tb$tau_lower, NA, NA),
                    upper = c(tb$tau_upper, NA, NA),
                    stringsAsFactors = FALSE)
  terms <- names(truth_par)[!names(truth_par) %in% par$parameter]
  for (tm in terms) {
    eq <- sub(":.*$", "", tm)
    term <- sub("^[^:]*:", "", tm)
    r <- pc[pc$parameter == eq & pc$term == term, ]
    par <- rbind(par, data.frame(parameter = tm, est = r$estimate,
                                 lower = r$estimate - z * r$se,
                                 upper = r$estimate + z * r$se))
  }
  par$true <- unname(truth_par[par$parameter])
  par$scenario <- scenario
  par$rep <- b
  par$time_min <- fit$time
  par$regular <- isTRUE(fit$regularity$regular)
  eff <- rg$effects
  er <- lapply(c("mu1", "mu2"), function(p) {
    e <- eff[eff$parameter == p, ]
    tr <- truth_eff[[p]][match(e$region_id, as.character(truth_eff$region_id))]
    tr <- tr - mean(tr)
    data.frame(scenario = scenario, rep = b, parameter = p,
               regions = nrow(e), cor = stats::cor(e$estimate, tr),
               rmse = sqrt(mean((e$estimate - mean(e$estimate) - tr)^2)),
               sd_true = stats::sd(tr),
               coverage = mean(tr >= e$lower & tr <= e$upper),
               stringsAsFactors = FALSE)
  })
  list(par = par, eff = do.call(rbind, er))
}

one_rep <- function(b) {
  seed <- opt$seed + 1000L * b
  res <- list()
  # A: covariate simulator of the package tests
  set.seed(seed)
  sa <- mplpms_simulate(n = 3000, n_regions = 25, ncol = 5, tau = 0.35)
  fa <- suppressMessages(mplpms_formula(
    sa$data, mean_covariates = c("year", "x1", "x2"),
    disp_covariates = "year", country_re = FALSE, xt = sa$adjacency))
  fit_a <- mplpms(sa$data, formula = fa)
  tpa <- c(tau = 0.35, sigma1 = 0.5, sigma2 = 0.6,
           "mu1:(Intercept)" = 13, "mu1:as.factor(year)2021" = 0.1,
           "mu1:x1" = 0.2, "mu1:x2yes" = 0.3,
           "mu2:(Intercept)" = 12.5, "mu2:as.factor(year)2021" = 0.1,
           "mu2:x1" = 0.1, "mu2:x2yes" = 0.4)
  res$a <- fit_summary(fit_a, tpa, sa$truth$effects, "A_covariates", b)
  # B: survey design from simulate_bloc
  sb <- do.call(simulate_bloc, utils::modifyList(bloc_design,
                                                 list(seed = seed + 1L)))
  tr <- attr(sb, "truth")
  pb <- as_profile(sb, region_id = "region_id", strata = "strata")
  pb$urban <- as.integer(pb$milieu == 1)
  fb <- suppressMessages(mplpms_formula(
    pb, mean_covariates = c("year", "urban"), disp_covariates = "year",
    response = c("food_pc", "nonfood_pc"), country_re = FALSE,
    xt = tr$adjacency))
  fit_b <- mplpms(pb, formula = fb)
  m <- tr$mplpms
  tpb <- c(tau = m$tau, sigma1 = m$sigma[1], sigma2 = m$sigma[2],
           "mu1:(Intercept)" = m$intercept[1],
           "mu1:as.factor(year)2021" = unname(m$year_effects[2]),
           "mu1:urban" = m$urban_effect,
           "mu2:(Intercept)" = m$intercept[2],
           "mu2:as.factor(year)2021" = unname(m$year_effects[2]),
           "mu2:urban" = m$urban_effect)
  res$b <- fit_summary(fit_b, tpb, m$effects, "B_bloc_design", b)
  list(par = rbind(res$a$par, res$b$par), eff = rbind(res$a$eff, res$b$eff))
}

message("running ", opt$reps, " replicates on ", opt$cores, " core(s) ...")
res <- mc_run(seq_len(opt$reps), function(b) tryCatch(one_rep(b),
  error = function(e) list(error = conditionMessage(e), rep = b)),
  cores = opt$cores)
failed <- vapply(res, function(r) !is.null(r$error), logical(1))
if (any(failed))
  message(sum(failed), " replicate(s) failed: ",
          paste(unique(vapply(res[failed], `[[`, "", "error")),
                collapse = "; "))
par <- do.call(rbind, lapply(res[!failed], `[[`, "par"))
eff <- do.call(rbind, lapply(res[!failed], `[[`, "eff"))
saveRDS(list(par = par, eff = eff), file.path(dirs$raw, "mc_mplpms_raw.rds"))

ps <- do.call(rbind, lapply(split(par, list(par$scenario, par$parameter),
                                  drop = TRUE), function(d) {
  ci <- is.finite(d$lower)
  data.frame(scenario = d$scenario[1], parameter = d$parameter[1],
             true = d$true[1], mean_est = mean(d$est),
             bias = mean(d$est - d$true),
             rel_bias_pct = 100 * mean(d$est - d$true) / d$true[1],
             rmse = sqrt(mean((d$est - d$true)^2)), emp_sd = stats::sd(d$est),
             coverage = if (any(ci)) mean(d$true[ci] >= d$lower[ci] &
                                            d$true[ci] <= d$upper[ci]) else
                                              NA_real_,
             reps = nrow(d), regular_share = mean(d$regular),
             mean_fit_min = mean(d$time_min), stringsAsFactors = FALSE)
}))
ps <- ps[order(ps$scenario, ps$parameter), ]
rownames(ps) <- NULL
mc_write(ps, file.path(dirs$out, "mc_mplpms.csv"))

es <- do.call(rbind, lapply(split(eff, list(eff$scenario, eff$parameter),
                                  drop = TRUE), function(d)
  data.frame(scenario = d$scenario[1], parameter = d$parameter[1],
             regions = d$regions[1], sd_true = mean(d$sd_true),
             mean_cor = mean(d$cor), min_cor = min(d$cor),
             mean_rmse = mean(d$rmse), coverage = mean(d$coverage),
             reps = nrow(d), stringsAsFactors = FALSE)))
rownames(es) <- NULL
mc_write(es, file.path(dirs$out, "mc_mplpms_effects.csv"))

elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
mc_write(data.frame(study = "mplpms", reps = opt$reps,
                    reps_ok = sum(!failed), cores = opt$cores,
                    seed = opt$seed, minutes = round(elapsed, 2),
                    n_A = 3000, regions_A = 25,
                    n_B = 3L * 8L * 6L * 10L * 2L, regions_B = 24,
                    icc_B = bloc_design$icc),
         file.path(dirs$out, "mc_mplpms_info.csv"))
message(sprintf("done in %.1f min", elapsed))
