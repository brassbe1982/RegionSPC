# Monte Carlo study (a): bias, RMSE and coverage of the Phase I indices and
# of their design-based (linearised) standard errors
#
#   Rscript mc_indices.R reps=1000 cores=2 [out=<dir>] [seed=20261204]
#
# Population: a grid bloc of 2 countries x 3 regions (simulate_bloc(),
# independent regional effects of SD 0.3 and country effects of SD 0.15,
# so headcounts range over the regions), log-normal food and non-food
# consumption with a Gaussian copula (tau = 0.35), urban and rural strata.
# Samples: a stratified two-stage design with 12 households per
# enumeration area and 10, 20, 40 or 80 areas per region (n = 120, 240,
# 480, 960 households per region), with intra-cluster correlation 0 or 0.2
# of log consumption. The population values come from simulate_truth()
# (quadrature on a 600 x 600 grid with Richardson extrapolation).
#
# Indices (spc_indices(), person level, design weights x household size):
# Gini, Atkinson (epsilon = 0.5 and 1), Theil (GE(1)), Watts, Sen and
# FGT(0, 1, 2). 95% intervals are estimate +/- q SE, with q the t quantile
# on the design degrees of freedom of the region (enumeration areas minus
# strata: 8, 18, 38 and 78 for 10 to 80 areas in 2 strata), the default of
# confint.spc_index_table() and spc_signals(); `coverage_normal` uses
# q = 1.96 (the normal intervals used before the P5/P6 audit).
#
# Outputs (in out/): mc_indices.csv (by ICC, sample size and index,
# averaged over the 6 regions), mc_indices_by_region.csv,
# mc_indices_info.csv; raw estimates in out/raw/.

local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else
    getwd()
  source(file.path(here, "mc_common.R"), local = globalenv())
})
opt <- mc_args(list(reps = 50, cores = 2, seed = 20261204,
                    out = file.path(mc_script_dir(), "results")))
mc_load()
dirs <- mc_out_dirs(opt$out)
t_start <- Sys.time()

ea_sizes <- c(10L, 20L, 40L, 80L)
hh_per_ea <- 12L
iccs <- c(0, 0.2)
idx_main <- c("gini", "atkinson", "ge1", "watts", "sen", "fgt0", "fgt1",
              "fgt2")
labels <- c(gini = "gini", atkinson = "atkinson_0.5", ge1 = "theil",
            watts = "watts", sen = "sen", fgt0 = "fgt0", fgt1 = "fgt1",
            fgt2 = "fgt2", atkinson1 = "atkinson_1")
design <- list(n_countries = 2L, regions_per_country = 3L, years = 2018L,
               region_effect = "re", region_sd = 0.3, country_sd = 0.15,
               hh_per_ea = hh_per_ea, truth = FALSE, population_seed = 7L)

# population values: the marginal distributions do not depend on the ICC
message("computing population values ...")
s0 <- do.call(simulate_bloc, utils::modifyList(design, list(
  ea_per_region = 2L, hh_per_ea = 1L, seed = 1L)))
tv <- simulate_truth(s0, indices = idx_main, n = 600)
tv1 <- simulate_truth(s0, indices = "atkinson", epsilon = 1, n = 600)
tv1$index <- "atkinson1"
truth <- rbind(tv, tv1)
truth$index <- unname(labels[truth$index])
truth <- truth[, c("region_id", "region", "country", "index", "value")]
names(truth)[names(truth) == "value"] <- "true"

one_rep <- function(b) {
  out <- list()
  for (icc in iccs) for (ea in ea_sizes) {
    sim <- do.call(simulate_bloc, utils::modifyList(design, list(
      icc = icc, ea_per_region = ea, seed = opt$seed + 100000L * b + ea +
        1000L * (icc > 0))))
    p <- as_profile(sim, region_id = "region_id", strata = "strata")
    l <- attr(spc_indices(p, indices = idx_main, layout = "long"), "long")
    l1 <- attr(spc_indices(p, indices = "atkinson", epsilon = 1,
                           layout = "long"), "long")
    l1$index <- "atkinson1"
    l <- rbind(l, l1)
    out[[length(out) + 1]] <- data.frame(
      rep = b, icc = icc, ea_per_region = ea, n = mean(l$n[l$index == "gini"]),
      region = l$region, index = unname(labels[l$index]), est = l$value,
      se = l$se, df = l$df, stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

message("running ", opt$reps, " replicates on ", opt$cores, " core(s) ...")
raw <- do.call(rbind, mc_run(seq_len(opt$reps), one_rep, cores = opt$cores))
raw <- merge(raw, truth, by = c("region", "index"))
saveRDS(raw, file.path(dirs$raw, "mc_indices_raw.rds"))

z <- stats::qnorm(0.975)
raw$err <- raw$est - raw$true
raw$cover <- abs(raw$err) <= stats::qt(0.975, raw$df) * raw$se
raw$cover_normal <- abs(raw$err) <= z * raw$se
by_region <- do.call(rbind, lapply(
  split(raw, list(raw$icc, raw$ea_per_region, raw$index, raw$region),
        drop = TRUE), function(d)
  data.frame(icc = d$icc[1], ea_per_region = d$ea_per_region[1],
             n = d$ea_per_region[1] * hh_per_ea, index = d$index[1],
             region = d$region[1], true = d$true[1],
             mean_est = mean(d$est), bias = mean(d$err),
             rel_bias_pct = 100 * mean(d$err) / d$true[1],
             rmse = sqrt(mean(d$err^2)), emp_sd = stats::sd(d$est),
             mean_se = mean(d$se, na.rm = TRUE),
             se_ratio = mean(d$se, na.rm = TRUE) / stats::sd(d$est),
             df = mean(d$df), coverage = mean(d$cover, na.rm = TRUE),
             coverage_normal = mean(d$cover_normal, na.rm = TRUE),
             reps = nrow(d),
             stringsAsFactors = FALSE)))
rownames(by_region) <- NULL
ord <- function(d) d[order(d$icc, match(d$index, labels), d$n), ]
by_region <- ord(by_region)
mc_write(by_region, file.path(dirs$out, "mc_indices_by_region.csv"))

summ <- do.call(rbind, lapply(
  split(by_region, list(by_region$icc, by_region$n, by_region$index),
        drop = TRUE), function(d)
  data.frame(icc = d$icc[1], n = d$n[1], index = d$index[1],
             mean_true = mean(d$true), bias = mean(d$bias),
             abs_rel_bias_pct = mean(abs(d$rel_bias_pct)),
             rmse = mean(d$rmse), rel_rmse_pct = mean(100 * d$rmse / d$true),
             emp_sd = mean(d$emp_sd), mean_se = mean(d$mean_se),
             se_ratio = mean(d$se_ratio), df = mean(d$df),
             coverage = mean(d$coverage),
             coverage_min = min(d$coverage),
             coverage_mc_se = mc_se_prop(mean(d$coverage), sum(d$reps)),
             coverage_normal = mean(d$coverage_normal),
             regions = nrow(d), reps = d$reps[1], stringsAsFactors = FALSE)))
rownames(summ) <- NULL
summ <- ord(summ)
mc_write(summ, file.path(dirs$out, "mc_indices.csv"))

elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
mc_write(data.frame(study = "indices", reps = opt$reps, cores = opt$cores,
                    seed = opt$seed, minutes = round(elapsed, 2),
                    regions = nrow(s0[!duplicated(s0$region_id), ]),
                    hh_per_ea = hh_per_ea,
                    ea_per_region = paste(ea_sizes, collapse = " "),
                    icc = paste(iccs, collapse = " "),
                    truth_grid = 600),
         file.path(dirs$out, "mc_indices_info.csv"))
message(sprintf("done in %.1f min", elapsed))
