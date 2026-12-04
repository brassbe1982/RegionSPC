# Monte Carlo study (b): false alarms and detection power of the signal rules
#
#   Rscript mc_signals.R reps=500 cores=2 [out=<dir>] [seed=20261204]
#
# Population: the 103 WAEMU regions in 8 countries (bloc_geometry()), each
# observed in 6 survey profiles (2018, 2021, ..., 2033). Every profile is a
# stratified two-stage sample (urban/rural strata, 36 enumeration areas of
# 12 households per region, intra-cluster correlation 0.2 of log
# consumption) from simulate_bloc(). Profiles 1-2 are the Phase I baseline,
# profiles 3-6 are monitored (Phase II). Ten fixed regions (one or more per
# country) receive a persistent shift from profile 3 on:
#   mean_-0.1 / -0.2 / -0.3: log consumption falls by 0.1-0.3 (poverty up);
#   ineq_+0.15 / +0.3: mean-preserving rise of the log SD by 15% / 30%;
#   dep_+0.35: Kendall's tau of food and non-food rises from 0.35 to 0.70.
# Settings: "homogeneous" (all regions identical in control: every flag in
# an unshifted region is a false alarm) and "heterogeneous" (MRF regional
# effects, country effects and varying urban shares: levels differ, so the
# level rules S2, S2* and funnels are also scored against the true level).
#
# Rules, evaluated on the same simulated data (paired comparison), for
# every monitored profile t:
#   S2, S3, S2&S3       deterministic rules of the article (Table 4):
#                       I_t > centre line, I_t > I_{t-1}, both;
#   S2p, S3p            one-sided 5% tests without multiplicity adjustment;
#   S2*, S3*, S2*&S3*   calibrated flags with Benjamini-Hochberg FDR 5%
#                       (spc_signals(calibrated = TRUE, fdr = TRUE));
#                       S2p/S3p/S2*/S3* use the package default reference,
#                       a t distribution on the design degrees of freedom
#                       (36 areas in 2 strata: 34 per region and profile);
#   funnel95, funnel998 spc_limits_funnel(): above the 1.96 / 3.09 limit;
#   shewhart, ewma, cusum  spc_limits_sequential() with baseline 1-2 and the
#                       package defaults (L = 3; lambda = 0.2, L = 3;
#                       k = 0.5, h = 5), one-sided.
# Indices: fgt0 (headcount), watts (poverty), gini (inequality).
#
# Outputs (in out/): mc_signals.csv (one row per setting x scenario x index
# x rule), mc_signals_headline.csv (homogeneous bloc: far, fwer, arl0 and
# the first-profile power `power_t1_<scenario>` of each shift),
# mc_signals_info.csv; raw per-replicate aggregates in out/raw/ (not part
# of the package build).
#
# Definitions (null = unshifted regions; heterogeneous setting, level
# rules: also excluding regions whose true level is above the true centre
# line): far = flags per null region-profile; fwer = share of profiles
# with at least one null flag; fdr = mean false discovery proportion per
# profile; arl0 / arl1 = censored-geometric run length, the region-profiles
# at risk (up to and including the first signal, or the horizon H when
# none) divided by the number of first signals; power_t1 = share of shifted
# regions flagged in the first monitored profile; power_mean = mean over
# the H monitored profiles; detect_within_H = share flagged at least once.

local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else
    getwd()
  source(file.path(here, "mc_common.R"), local = globalenv())
})
opt <- mc_args(list(reps = 20, cores = 2, seed = 20261204,
                    out = file.path(mc_script_dir(), "results"),
                    summary_only = 0))
mc_load()
dirs <- mc_out_dirs(opt$out)
t_start <- Sys.time()

# design -------------------------------------------------------------------
geom <- bloc_geometry()
years <- seq(2018L, by = 3L, length.out = 6L)
base_years <- years[1:2]
mon_years <- years[-(1:2)]
H <- length(mon_years)
indices <- c("fgt0", "watts", "gini")
pop_seed <- 4242L
set.seed(opt$seed)
ids <- geom$region_id
ctry <- as.character(geom$country)
shifted <- c(vapply(split(ids, ctry), function(v) v[sample.int(length(v), 1)],
                    integer(1)))
shifted <- sort(c(shifted, sample(setdiff(ids, shifted), 2)))
design <- list(geometry = geom, years = years, ea_per_region = 36L,
               hh_per_ea = 12L, icc = 0.2, truth = FALSE,
               population_seed = pop_seed)
settings <- list(
  homogeneous = list(region_sd = 0, country_sd = 0, urban_share = 0.35,
                     scenarios = c("none", "mean_-0.1", "mean_-0.2",
                                   "mean_-0.3", "ineq_+0.15", "ineq_+0.3",
                                   "dep_+0.35")),
  heterogeneous = list(region_sd = 0.2, country_sd = 0.15,
                       urban_share = c(0.2, 0.5),
                       scenarios = c("none", "mean_-0.2", "ineq_+0.3")))
shift_df <- function(sc) {
  if (sc == "none") return(NULL)
  ty <- c(mean = "mean", ineq = "inequality", dep = "dependence")[
    sub("_.*$", "", sc)]
  data.frame(region_id = shifted, type = unname(ty),
             size = as.numeric(sub("^[a-z]+_", "", sc)), from = years[3])
}
sim_args <- function(st, sc, seed, ...) utils::modifyList(design, c(list(
  region_sd = st$region_sd, country_sd = st$country_sd,
  urban_share = st$urban_share, shifts = shift_df(sc), seed = seed),
  list(...)))

# population values (truth) once per setting and scenario: the true level
# of every region in the first monitored profile and the true centre line
truth <- list()
if (!opt$summary_only) message("computing population values ...")
for (sn in names(settings)[!opt$summary_only]) {
  st <- settings[[sn]]
  for (sc in st$scenarios) {
    s0 <- do.call(simulate_bloc, sim_args(st, sc, 1L, ea_per_region = 2L,
                                          hh_per_ea = 1L))
    tv <- simulate_truth(s0, indices = indices, n = 100)
    tv <- tv[tv$year == years[3], ]
    tv$centre <- stats::ave(tv$value, tv$index)
    truth[[paste(sn, sc)]] <- tv
  }
}

rules <- c("S2", "S3", "S2&S3", "S2p", "S3p", "S2*", "S3*", "S2*&S3*",
           "funnel95", "funnel998", "shewhart", "ewma", "cusum")
level_rules <- c("S2", "S2p", "S2*", "funnel95", "funnel998")

# flags of all rules: list by rule of a logical matrix units x monitored t
eval_rules <- function(tab, ukeys) {
  R <- length(ukeys)
  out <- list()
  for (i in indices) {
    fl <- lapply(rules, function(r) matrix(NA, R, H))
    names(fl) <- rules
    for (k in seq_len(H)) {
      t1 <- mon_years[k]
      t0 <- years[match(t1, years) - 1L]
      tb <- tab
      attr(tb, "years") <- c(t0, t1)
      sg <- spc_signals(tb, indices = i, calibrated = TRUE, fdr = TRUE,
                        alpha = 0.05)
      m <- match(ukeys, paste(sg$country, sg$region, sep = " / "))
      s2 <- sg[[paste0("S2_", t1)]][m]
      s3 <- sg$S3[m]
      s2p <- (sg[[paste0("p_S2_", t1)]] < 0.05)[m]
      s3p <- (sg$p_S3 < 0.05)[m]
      s2c <- sg[[paste0("S2cal_", t1)]][m]
      s3c <- sg$S3cal[m]
      fl[["S2"]][, k] <- s2
      fl[["S3"]][, k] <- s3
      fl[["S2&S3"]][, k] <- s2 & s3
      fl[["S2p"]][, k] <- s2p
      fl[["S3p"]][, k] <- s3p
      fl[["S2*"]][, k] <- s2c
      fl[["S3*"]][, k] <- s3c
      fl[["S2*&S3*"]][, k] <- s2c & s3c
      fn <- spc_limits_funnel(tab, i, profile = t1, z = c(1.96, 3.09))
      mf <- match(ukeys, paste(fn$country, fn$region, sep = " / "))
      fl[["funnel95"]][, k] <- (fn$value > fn$upper_1.96)[mf]
      fl[["funnel998"]][, k] <- (fn$value > fn$upper_3.09)[mf]
    }
    for (meth in c("shewhart", "ewma", "cusum")) {
      sq <- spc_limits_sequential(tab, i, method = meth,
                                  baseline_profiles = base_years)
      for (k in seq_len(H)) {
        s <- sq[sq$year == mon_years[k], ]
        fl[[meth]][, k] <- s$signal[match(ukeys, s$unit)]
      }
    }
    out[[i]] <- fl
  }
  out
}

# aggregate the flags of one scenario: per rule, index and group of units
aggregate_flags <- function(flags, groups_by_rule) {
  res <- list()
  for (i in names(flags)) for (r in rules) {
    f <- flags[[i]][[r]]
    f[is.na(f)] <- FALSE
    grp <- groups_by_rule(i, r)
    first <- apply(f, 1, function(v) if (any(v)) which(v)[1] else NA_integer_)
    for (g in unique(grp)) {
      u <- grp == g
      fu <- f[u, , drop = FALSE]
      fr <- first[u]
      res[[length(res) + 1]] <- data.frame(
        index = i, rule = r, group = g, units = sum(u),
        flags_t1 = sum(fu[, 1]), flags_all = sum(fu),
        events = sum(!is.na(fr)), events_t1 = sum(fr %in% 1L),
        time_at_risk = sum(ifelse(is.na(fr), H, fr)),
        stringsAsFactors = FALSE)
    }
    # bloc-wide: any false flag and false discovery proportion, per profile
    nul <- grp == "null"
    nf <- colSums(f[nul, , drop = FALSE])
    nall <- colSums(f)
    res[[length(res) + 1]] <- data.frame(
      index = i, rule = r, group = "bloc", units = H,
      flags_t1 = sum(nf > 0), flags_all = sum(nf / pmax(nall, 1)),
      events = NA_real_, events_t1 = NA_real_, time_at_risk = NA_real_,
      stringsAsFactors = FALSE)
  }
  do.call(rbind, res)
}

one_rep <- function(b) {
  seed <- opt$seed + 1000L * b
  out <- list()
  for (sn in names(settings)) {
    st <- settings[[sn]]
    s0 <- do.call(simulate_bloc, sim_args(st, "none", seed))
    p0 <- as_profile(s0, region_id = "region_id", strata = "strata")
    tab0 <- spc_indices(p0, indices = indices)
    long0 <- attr(tab0, "long")
    key0 <- paste(long0$country, long0$region, long0$year, long0$index)
    ukeys <- unique(paste(geom$country, geom$region, sep = " / "))
    rid <- geom$region_id
    for (sc in st$scenarios) {
      tab <- tab0
      if (sc != "none") {
        # the regions that are not shifted draw identical households (common
        # random numbers), and the index of a region depends only on its own
        # households, so only the shifted regions are recomputed
        s1 <- do.call(simulate_bloc, sim_args(st, sc, seed))
        s1 <- s1[s1$region_id %in% shifted, ]
        p1 <- as_profile(s1, region_id = "region_id", strata = "strata")
        l1 <- attr(spc_indices(p1, indices = indices, layout = "long"),
                   "long")
        long <- long0
        m <- match(paste(l1$country, l1$region, l1$year, l1$index), key0)
        cols <- intersect(c("value", "se", "n", "pop", "df"), names(l1))
        long[m, cols] <- l1[, cols]
        attr(tab, "long") <- long
      }
      flags <- eval_rules(tab, ukeys)
      tv <- truth[[paste(sn, sc)]]
      is_sh <- rid %in% shifted
      grp_fun <- function(i, r) {
        g <- ifelse(is_sh, "shifted", "null")
        if (sn == "heterogeneous" && r %in% level_rules) {
          ti <- tv[tv$index == i, ]
          above <- (ti$value > ti$centre)[match(rid, ti$region_id)]
          g[!is_sh & above] <- "level_above"
        }
        g
      }
      a <- aggregate_flags(flags, grp_fun)
      a$setting <- sn
      a$scenario <- sc
      a$rep <- b
      out[[length(out) + 1]] <- a
    }
  }
  do.call(rbind, out)
}

if (opt$summary_only) {
  # summarise the stored replicates again (no simulation)
  raw <- readRDS(file.path(dirs$raw, "mc_signals_raw.rds"))
  opt$reps <- length(unique(raw$rep))
} else {
  message("running ", opt$reps, " replicates on ", opt$cores, " core(s) ...")
  res <- mc_run(seq_len(opt$reps), one_rep, cores = opt$cores)
  raw <- do.call(rbind, res)
  saveRDS(raw, file.path(dirs$raw, "mc_signals_raw.rds"))
}

# summary ------------------------------------------------------------------
key <- c("setting", "scenario", "index", "rule", "group")
agg <- stats::aggregate(raw[, c("units", "flags_t1", "flags_all", "events",
                                "events_t1", "time_at_risk")],
                        raw[, key], function(v) sum(v))
get <- function(g, col) {
  s <- agg[agg$group == g, ]
  s[[col]][match(paste(base$setting, base$scenario, base$index, base$rule),
                 paste(s$setting, s$scenario, s$index, s$rule))]
}
base <- unique(agg[, c("setting", "scenario", "index", "rule")])
base <- base[order(match(base$setting, names(settings)),
                   match(base$scenario, unique(unlist(lapply(settings,
                                                     `[[`, "scenarios")))),
                   match(base$index, indices), match(base$rule, rules)), ]
R <- opt$reps
sm <- base
nu <- get("null", "units")
sm$units_null <- nu / R
sm$far <- get("null", "flags_all") / (nu * H)
sm$far_se <- mc_se_prop(sm$far, nu * H)
sm$far_t1 <- get("null", "flags_t1") / nu
sm$fwer <- get("bloc", "flags_t1") / (R * H)
sm$fdr <- get("bloc", "flags_all") / (R * H)
# ARL: monitored region-profiles per first signal (censored geometric
# estimate over the horizon); NA when no region signalled
sm$arl0 <- get("null", "time_at_risk") / get("null", "events")
sm$arl0[!is.finite(sm$arl0)] <- NA
sm$arl0_events <- get("null", "events")
ns <- get("shifted", "units")
sm$units_shifted <- ns / R
sm$power_t1 <- get("shifted", "flags_t1") / ns
sm$power_t1_se <- mc_se_prop(sm$power_t1, ns)
sm$power_mean <- get("shifted", "flags_all") / (ns * H)
sm$detect_within_H <- get("shifted", "events") / ns
sm$arl1 <- get("shifted", "time_at_risk") / get("shifted", "events")
na_ <- get("level_above", "units")
sm$level_above_units <- na_ / R
sm$level_above_rate <- get("level_above", "flags_all") / (na_ * H)
sm$horizon <- H
sm$reps <- R
sm$power_t1[sm$scenario == "none"] <- NA
sm$power_mean[sm$scenario == "none"] <- NA
sm$detect_within_H[sm$scenario == "none"] <- NA
sm$arl1[sm$scenario == "none" | !is.finite(sm$arl1)] <- NA
sm$power_t1_se[sm$scenario == "none"] <- NA
rownames(sm) <- NULL
mc_write(sm, file.path(dirs$out, "mc_signals.csv"))

# headline: homogeneous bloc, false alarms (no shift) and power (shifts) by
# rule, for the headcount and the Gini
hd <- sm[sm$setting == "homogeneous", ]
far0 <- hd[hd$scenario == "none", c("index", "rule", "far", "fwer", "arl0")]
pw <- hd[hd$scenario != "none", c("index", "rule", "scenario", "power_t1")]
pw_w <- stats::reshape(pw, idvar = c("index", "rule"), timevar = "scenario",
                       direction = "wide")
# power in the first monitored profile, one column per shift scenario
# (power_t1_<scenario>; not the horizon-mean `power_mean` of mc_signals.csv)
names(pw_w) <- sub("^power_t1\\.", "power_t1_", names(pw_w))
headline <- merge(far0, pw_w, by = c("index", "rule"), sort = FALSE)
headline <- headline[order(match(headline$index, indices),
                           match(headline$rule, rules)), ]
mc_write(headline, file.path(dirs$out, "mc_signals_headline.csv"))

elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
info <- data.frame(study = "signals", reps = R, cores = opt$cores,
                   seed = opt$seed, minutes = round(elapsed, 2),
                   regions = length(ids), countries = length(unique(ctry)),
                   profiles = length(years), monitored = H,
                   ea_per_region = design$ea_per_region,
                   hh_per_ea = design$hh_per_ea, icc = design$icc,
                   shifted_regions = paste(shifted, collapse = " "),
                   indices = paste(indices, collapse = " "))
mc_write(info, file.path(dirs$out, "mc_signals_info.csv"))
message(sprintf("done in %.1f min", elapsed))
