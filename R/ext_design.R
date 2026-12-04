# Layer 9, Section 5.2.6 of the companion article: the survey design
# (clusters within strata) in the uncertainty of the MPLPMS estimates.

# lapply in parallel: future.apply when installed, else a PSOCK cluster
.par_lapply <- function(X, FUN, cores = 1) {
  if (cores <= 1 || length(X) < 2) return(lapply(X, FUN))
  if (requireNamespace("future.apply", quietly = TRUE) &&
      requireNamespace("future", quietly = TRUE)) {
    oplan <- future::plan(future::multisession, workers = cores)
    on.exit(future::plan(oplan), add = TRUE)
    return(future.apply::future_lapply(X, FUN, future.seed = TRUE))
  }
  cl <- parallel::makePSOCKcluster(cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterSetRNGStream(cl)
  parallel::parLapply(cl, X, FUN)
}

# names "equation: term" of the parametric coefficients of a gjrm fit
.param_index <- function(f) {
  off <- .eq_offsets(f)
  pa <- .eq_params(f)
  out <- list()
  for (k in seq_along(pa)) {
    g <- .eq_gam(f, k)
    np <- if (is.null(g)) 1L else g$nsdf
    if (!np) next
    nm <- if (is.null(g)) "(Intercept)" else
      names(g$coefficients)[seq_len(np)]
    out[[k]] <- data.frame(equation = pa[k], term = nm,
                           index = off[k] + seq_len(np),
                           stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

#' Cluster bootstrap of the MPLPMS over enumeration areas
#'
#' Measures how much the survey design, enumeration areas (clusters)
#' sampled within strata, widens the confidence intervals of the MPLPMS
#' (Section 5.2.6 of the companion article: the model-based intervals
#' treat households as independent and are therefore lower bounds). The
#' model is refitted on `B` Rao-Wu rescaling bootstrap replicates: in each
#' stratum with \eqn{n_h \ge 2}{n_h >= 2} clusters, \eqn{n_h - 1} clusters
#' are drawn with replacement and their weights rescaled (the replicate
#' weights of [spc_indices()] with `se = "bootstrap"`). For every
#' parametric coefficient of the five equations and for the average
#' Kendall's tau the result compares the bootstrap standard error with the
#' model-based one: `deft` = SE(boot) / SE(model) is the factor by which
#' the intervals widen, and `deff` = deft^2 the design effect relative to
#' the model-based variance (the misspecification effect of Skinner 1989:
#' it combines clustering, stratification and the variation of the
#' weights, which the weighted likelihood treats as frequency weights; the
#' effective sample size is about n / deff).
#'
#' **Strata of the bootstrap.** On the full sample the replicates resample
#' clusters within the design strata (`strata`). On a subsample (`n`) the
#' clusters were drawn within the groups of [subsample_profile()] (country
#' x year x region), and many design strata keep a single cluster; a
#' single-cluster stratum contributes no bootstrap variance, so resampling
#' within the design strata would understate the variance (for a
#' 10,000-household WAEMU subsample, 15% of the clusters sit in such
#' strata). The replicates of a subsample therefore resample within the
#' subsampling groups, and the subsample weights carry the inverse
#' second-phase fractions. A warning is given when more than 5% of the
#' clusters remain in single-cluster strata.
#'
#' Replicate fits run in parallel through `future.apply` (multisession)
#' when installed, otherwise a `parallel` PSOCK cluster; `cores` defaults
#' to at most 2. Worker processes load the installed copy of RegionSPC.
#' Fits are feasible on a stratified cluster subsample (`n`, see
#' [subsample_profile()]; whole clusters are kept, so the subsample keeps
#' the design) with a reduced formula; pass `iterlimsp` through `...` to
#' cap the smoothing-parameter iterations.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object with
#'   `cluster` and `strata` columns.
#' @param formula Optional [mplpms_formula()]; by default a reduced
#'   specification built from `mean_covariates` and `disp_covariates`.
#' @param B Number of bootstrap replicates.
#' @param cores Number of worker processes (default `min(2, cores)`).
#' @param n Optional subsample size.
#' @param mean_covariates,disp_covariates Covariates of the default formula.
#' @param region_smooth Regional smoother of the default formula (`"none"`
#'   keeps only the country random effect, the fastest choice when only the
#'   parametric coefficients are of interest).
#' @param scale_region,age_smooth Default formula: keep the regional
#'   smoother in the scale equations (default `FALSE`, a lighter model);
#'   enter age as a smooth.
#' @param adjacency Neighbour structure for `"mrf"`.
#' @param copula,margins Copula and margins.
#' @param strata,cluster Design columns.
#' @param level Interval level.
#' @param seed Seed of the subsample and of the replicate weights (drawn in
#'   the main process, so the results do not depend on `cores`; the random
#'   number stream of the session is restored).
#' @param ... Further arguments for [mplpms()] (e.g. `iterlimsp`).
#' @return An object of class `spc_design_bootstrap`: a list with `table`
#'   (per coefficient: `equation`, `term`, `estimate`, `se_model`,
#'   `se_boot`, `deft`, `deff`, model and percentile bootstrap intervals),
#'   `summary` (median and range of deft and deff by equation), `replicates`
#'   (the B x p matrix of estimates), `B_ok` (replicates that converged) and
#'   `settings` (including `boot_strata`, the strata of the replicates, and
#'   `lonely_share`, the share of clusters in single-cluster strata).
#' @seealso [mplpms()], [subsample_profile()], [spc_indices()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(7)
#'   sim <- mplpms_simulate(n = 1200, n_regions = 6, ncol = 3)
#'   d <- sim$data
#'   d$cluster <- paste(d$region_id, sample(1:8, nrow(d), TRUE))
#'   d$strata <- d$region_id
#'   f <- mplpms_formula(d, mean_covariates = "x1", disp_covariates = character(),
#'                       country_re = FALSE, region_smooth = "re")
#'   db <- design_bootstrap(d, formula = f, B = 4, cores = 1, recode = "none")
#'   db$summary
#' }
#' }
design_bootstrap <- function(profile, formula = NULL, B = 50,
                             cores = min(2L, parallel::detectCores()),
                             n = NULL, mean_covariates = .mplpms_light_mean,
                             disp_covariates = .mplpms_light_disp,
                             region_smooth = c("mrf", "re", "none"),
                             adjacency = NULL,
                             scale_region = FALSE, age_smooth = TRUE,
                             copula = "N", margins = c("LN", "LN"),
                             strata = "strata", cluster = "cluster",
                             level = 0.95, seed = 1, ...) {
  .need_gjrm()
  region_smooth <- match.arg(region_smooth)
  cores <- max(1L, as.integer(cores))
  if (!all(c(strata, cluster) %in% names(profile)))
    stop("Columns '", strata, "' and '", cluster, "' are needed.",
         call. = FALSE)
  if (!is.null(n)) profile <- subsample_profile(profile, n, seed = seed)
  ss <- attr(profile, "subsample")
  dots <- list(...)
  rec <- .mplpms_recode_profile(profile, dots$recode %||% "auto")
  dots$recode <- "none"
  d <- rec$data
  # strata of the replicates: the subsampling groups on a subsample (see
  # Details), else the design strata
  by_ss <- if (!is.null(ss)) intersect(ss$by, names(d)) else character()
  boot_strata <- if (length(by_ss)) {
    do.call(paste, c(lapply(by_ss, function(v) as.character(d[[v]])),
                     sep = "\r"))
  } else d[[strata]]
  psu_st <- unique(data.frame(s = boot_strata,
                              p = .psu_id(d[[cluster]], boot_strata)))
  nh <- table(psu_st$s)
  lonely_share <- sum(nh == 1) / nrow(psu_st)
  if (lonely_share > 0.05)
    warning(round(100 * lonely_share), "% of the clusters are alone in ",
            "their stratum and add no bootstrap variance: the design ",
            "effects are understated.", call. = FALSE)
  if (is.null(formula)) {
    if (region_smooth == "mrf" && is.null(adjacency))
      adjacency <- mplpms_adjacency()
    formula <- suppressMessages(mplpms_formula(
      d, mean_covariates = mean_covariates,
      disp_covariates = disp_covariates, region_smooth = region_smooth,
      age_smooth = age_smooth, xt = if (region_smooth == "mrf") adjacency))
    if (!scale_region) formula <- .drop_terms(formula, c("sigma1", "sigma2"))
  }
  base <- do.call(mplpms, c(list(d, formula = formula, copula = copula,
                                 margins = margins), dots))
  f <- base$fit
  pidx <- .param_index(f)
  se_m <- sqrt(diag(f$Vb))[pidx$index]
  est <- f$coefficients[pidx$index]
  tau0 <- .tau_mean(f)
  z <- stats::qnorm(1 - (1 - level) / 2)
  tt <- tryCatch(mplpms_table(list(base), n.sim = 200, level = level),
                 error = function(e) NULL)
  tau_se_m <- if (!is.null(tt) && all(c("tau_lower", "tau_upper") %in%
                                       names(tt)))
    (tt$tau_upper[1] - tt$tau_lower[1]) / (2 * z) else NA_real_
  rw <- .with_seed(seed, .rao_wu_multipliers(d[[cluster]], boot_strata, B))
  idx <- pidx$index
  fitfun <- mplpms
  worker <- function(b) {
    db <- d
    db$weight <- d$weight * rw$mult[rw$psu, b]
    db <- db[db$weight > 0, , drop = FALSE]
    out <- tryCatch({
      fb <- do.call(fitfun, c(list(db, formula = formula, copula = copula,
                                   margins = margins), dots))$fit
      th <- as.numeric(fb$theta)
      u <- unique(th)
      tu <- as.numeric(GJRM::theta2tau(fb$BivD, fb$VC$nCa, u,
                                       tau.res = TRUE)$tau)
      if (length(tu) == 1 && length(u) > 1) tu <- rep(tu, length(u))
      c(fb$coefficients[idx], tau = mean(tu[match(th, u)]))
    }, error = function(e) rep(NA_real_, length(idx) + 1))
    out
  }
  environment(worker) <- list2env(
    list(d = d, rw = rw, idx = idx, fitfun = fitfun, formula = formula,
         copula = copula, margins = margins, dots = dots),
    parent = globalenv())
  reps <- .par_lapply(seq_len(B), worker, cores = cores)
  R <- do.call(rbind, lapply(reps, unname))
  ok <- stats::complete.cases(R)
  Rok <- R[ok, , drop = FALSE]
  if (sum(ok) < 2) stop("Fewer than two bootstrap replicates converged.",
                        call. = FALSE)
  se_b <- apply(Rok, 2, stats::sd)
  qs <- apply(Rok, 2, stats::quantile, probs = c((1 - level) / 2,
                                                 1 - (1 - level) / 2),
              names = FALSE)
  tab <- data.frame(equation = c(pidx$equation, "dependence"),
                    term = c(pidx$term, "mean Kendall's tau"),
                    estimate = c(as.numeric(est), tau0),
                    se_model = c(as.numeric(se_m), tau_se_m),
                    se_boot = se_b, stringsAsFactors = FALSE)
  tab$deft <- tab$se_boot / tab$se_model
  tab$deff <- tab$deft^2
  tab$model_lower <- tab$estimate - z * tab$se_model
  tab$model_upper <- tab$estimate + z * tab$se_model
  tab$boot_lower <- qs[1, ]
  tab$boot_upper <- qs[2, ]
  rownames(tab) <- NULL
  sm <- do.call(rbind, lapply(split(tab, factor(tab$equation,
                                                unique(tab$equation))),
                              function(t) {
    data.frame(equation = t$equation[1], coefficients = nrow(t),
               median_deft = stats::median(t$deft, na.rm = TRUE),
               median_deff = stats::median(t$deff, na.rm = TRUE),
               min_deff = suppressWarnings(min(t$deff, na.rm = TRUE)),
               max_deff = suppressWarnings(max(t$deff, na.rm = TRUE)),
               stringsAsFactors = FALSE)
  }))
  rownames(sm) <- NULL
  colnames(R) <- c(paste(pidx$equation, pidx$term, sep = ": "), "tau")
  structure(list(table = tab, summary = sm, replicates = R, B_ok = sum(ok),
                 settings = list(B = B, cores = cores, n = nrow(d),
                                 clusters = length(unique(rw$psu)),
                                 strata = length(unique(boot_strata)),
                                 boot_strata = if (length(by_ss))
                                   paste("subsample groups:",
                                         paste(by_ss, collapse = " x ")) else
                                     strata,
                                 lonely_share = lonely_share,
                                 copula = copula, level = level,
                                 subsample = attr(profile, "subsample"),
                                 time_base = base$time)),
            class = "spc_design_bootstrap")
}

#' @export
print.spc_design_bootstrap <- function(x, ...) {
  s <- x$settings
  .catw("<spc_design_bootstrap> ", x$B_ok, " of ", s$B,
        " Rao-Wu replicates\n",
        "  n = ", format(s$n, big.mark = ","), "; ",
        .nn(s$clusters, "cluster"), " in ", .nn(s$strata, "stratum", "strata"),
        "\n")
  sm <- x$summary
  sm[, 3:6] <- lapply(sm[, 3:6], signif, 3)
  print(sm, row.names = FALSE)
  invisible(x)
}
