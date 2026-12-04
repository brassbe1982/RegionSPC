#' Simulate a regional bloc of household consumption surveys
#'
#' Generates a synthetic bloc (countries, regions, enumeration areas,
#' households) observed in two or more survey profiles, with a stratified
#' two-stage cluster design, log-normal food and non-food consumption joined
#' by a copula, regional effects that are spatially smooth (a Markov random
#' field on the region adjacency) or independent, and **known shifts**
#' injected in selected regions. The population values of the indices are
#' returned with the data, so that estimators, standard errors and signal
#' rules can be checked against the truth (the Monte Carlo studies in
#' `inst/montecarlo/` use it).
#'
#' **Population model.** For a household in stratum \eqn{h} (urban or rural)
#' of region \eqn{r}, country \eqn{k}, profile \eqn{t}, the per-capita
#' consumption of food (\eqn{j = 1}) and non-food (\eqn{j = 2}) is
#' \deqn{\log y_{j} = \mu_j + a_k + u_{rj} + \delta_{U} 1(h = urban) +
#' \gamma t + \log P_t + \sigma_j (\sqrt{icc}\,\xi_{cj} + \sqrt{1 - icc}\,
#' \epsilon_{ij}),}{log y_j = mu_j + a_k + u_rj + delta_U 1(urban) + gamma t
#' + log P_t + sigma_j (sqrt(icc) xi_cj + sqrt(1 - icc) e_ij),}
#' where \eqn{a_k} is a country effect, \eqn{u_{rj}} the regional effect,
#' \eqn{P_t = (1 + inflation)^{(year - year_1)}} the price level,
#' \eqn{\xi_c} a standard bivariate normal enumeration-area (cluster)
#' effect with correlation \eqn{\rho = \sin(\pi\tau/2)} and
#' \eqn{(\epsilon_{i1}, \epsilon_{i2})} standard normal margins joined by the
#' copula (`"N"` Gaussian, `"C0"` Clayton, `"F"` Frank) with Kendall's tau
#' \eqn{\tau}. `icc` is thus the intra-cluster correlation of each log
#' response; with the Gaussian copula each region-stratum pair is exactly
#' bivariate log-normal with standard deviations \eqn{\sigma_j} and
#' Kendall's tau \eqn{\tau}. Household totals are the per-capita values
#' times the household size, which is drawn independently (1 + Poisson), so
#' person- and household-level distributions of per-capita consumption
#' coincide.
#'
#' **Regional effects.** `"mrf"`: a proper (Leroux) Gaussian Markov random
#' field on the queen adjacency of `geometry`, precision
#' \eqn{\lambda (D - W) + (1 - \lambda) I}, rescaled to an average marginal
#' standard deviation `region_sd`; `"re"`: independent normal effects;
#' `"none"`. The non-food effect is `region_cor` times the food effect plus
#' an independent field. Effects are centred over regions; country effects
#' over countries.
#'
#' **Design.** Each region has two strata (urban, rural; `urban_share` of
#' its households are urban). In each profile, `ea_per_region` enumeration
#' areas are drawn (allocated proportionally, at least two per stratum when
#' `ea_per_region` is 4 or more; with 2 or 3 one stratum has a single area,
#' which adds no variance to the linearised standard errors, and with 1 the
#' region gets one area in each stratum) and `hh_per_ea` households in
#' each. A region observed in \eqn{e} areas of two strata has \eqn{e - 2}
#' design degrees of freedom (see [confint.spc_index_table()]). The design weight is \eqn{H_{rh} / (n_{rh}
#' m)} times a non-informative log-normal adjustment of coefficient of
#' variation `weight_cv`, where \eqn{H_{rh}} is the number of households in
#' the stratum. Strata are country x year x region x milieu (the default of
#' [as_profile()]).
#'
#' **Shifts.** `shifts` is a data frame with columns `region_id`, `type`,
#' `size` and optionally `from` (first year affected; default the last year;
#' a shift persists in later profiles):
#' * `"mean"`: `size` is added to both log means (a negative size is a fall
#'   in consumption, which raises poverty and leaves the scale-invariant
#'   inequality indices unchanged);
#' * `"inequality"`: both \eqn{\sigma_j} are multiplied by \eqn{1 + size},
#'   with the log means lowered by \eqn{(\sigma_{new}^2 - \sigma^2)/2}
#'   (a mean-preserving spread);
#' * `"dependence"`: `size` is added to Kendall's tau (household copula and
#'   cluster effects).
#'
#' **Poverty lines** by country and year: `poverty_lines` (columns
#' `country`, `year`, `poverty_line`) or, by default, `line_ratio` times
#' \eqn{\exp(\mu_1 + a_k) + \exp(\mu_2 + a_k)} (the sum of the medians in a
#' rural stratum of an average region), indexed to the price level
#' \eqn{P_t}.
#'
#' **Seeds.** `population_seed` fixes the population (country and regional
#' effects, urban shares, stratum sizes) and `seed` the sample, so that a
#' Monte Carlo study draws repeated samples from one population; the shift
#' scenarios of one `seed` use the same random numbers (common random
#' numbers). The random number generator state is restored after the
#' population is drawn with `population_seed`.
#'
#' @param geometry Optional `sf` layer with columns `region_id`, `region`
#'   and `country` (e.g. [bloc_geometry()] for the 103 WAEMU regions). By
#'   default a grid of `n_countries` x `regions_per_country` square regions.
#' @param n_countries,regions_per_country Size of the default grid bloc
#'   (`regions_per_country` may be a vector, one value per country).
#' @param years Survey years of the profiles (one or more).
#' @param ea_per_region Enumeration areas sampled per region and profile
#'   (a scalar, or one value per region in the order of `geometry`).
#' @param hh_per_ea Households sampled per enumeration area.
#' @param icc Intra-cluster correlation of the log responses.
#' @param mu Base log means of per-capita food and non-food consumption.
#' @param sigma Standard deviations of the log responses within a stratum.
#' @param tau Kendall's tau of the household copula.
#' @param copula `"N"` (Gaussian), `"C0"` (Clayton, \eqn{\tau > 0}) or `"F"`
#'   (Frank).
#' @param region_effect `"mrf"`, `"re"` or `"none"`.
#' @param region_sd Standard deviation of the regional effects.
#' @param region_cor Correlation of the food and non-food regional effects.
#' @param mrf_lambda Spatial dependence of the Leroux field (0 to 1).
#' @param country_sd Standard deviation of the country effects.
#' @param urban_share Range of the urban share of households in a region
#'   (drawn uniformly; a single value gives a constant share).
#' @param urban_effect Log-mean premium of the urban stratum.
#' @param trend Real growth of the log means per profile.
#' @param inflation Annual inflation of prices and poverty lines.
#' @param hhsize_mean Mean household size.
#' @param weight_cv Coefficient of variation of the non-informative weight
#'   adjustments.
#' @param region_households Mean number of households in a region.
#' @param shifts Data frame of injected shifts (see Details), or `NULL`.
#' @param poverty_lines Optional data frame of poverty lines (`country`,
#'   `year`, `poverty_line`).
#' @param line_ratio Level of the default poverty lines (see Details).
#' @param truth Compute the population index values with
#'   [simulate_truth()] (with `n_truth`).
#' @param n_truth Grid size passed to [simulate_truth()].
#' @param population_seed,seed Random seeds of the population and of the
#'   sample (see Details).
#' @param profile Return an [as_profile()] object instead of the raw data
#'   frame.
#' @return A data frame with one row per household and the EHCVM-style
#'   columns that [as_profile()] reads by default: `country`, `region`,
#'   `region_id`, `year`, `vague`, `strata`, `milieu` (1 urban, 2 rural),
#'   `grappe` (enumeration area), `hhid`, `hhweight`, `hhsize`, `dali`,
#'   `dnal`, `dtot` (household food, non-food and total consumption),
#'   `food_pc`, `nonfood_pc` (per capita) and `zref` (poverty line). Use
#'   `as_profile(x, region_id = "region_id", strata = "strata")`, or
#'   `profile = TRUE`. Attribute `truth`, a list with
#'   * `indices`: the population index values by region and year (a data
#'     frame from [simulate_truth()]; `NULL` when `truth = FALSE`);
#'   * `regional`: the population parameters by region and year (log means
#'     by stratum, `sigma1`, `sigma2`, `tau`, `poverty_line`, `shifted`);
#'   * `regions`: country and regional effects, urban shares and stratum
#'     sizes;
#'   * `shifts` (the injected shifts, with `from`) and `shifted` (the ids of
#'     the shifted regions);
#'   * `poverty_lines`;
#'   * `mplpms`: the parameters of the MPLPMS of per-capita consumption
#'     (`tau`, `sigma`, `effects` = country plus regional effects, centred,
#'     `urban_effect`, `year_effects`);
#'   * `params`: the call's arguments; `geometry` and `adjacency` (its queen
#'     contiguity from [region_adjacency()], usable as the `xt` of
#'     [mplpms_formula()]).
#' @seealso [simulate_truth()], [mplpms_simulate()] (a covariate-driven
#'   simulator for the MPLPMS alone)
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
#'                      ea_per_region = 6, hh_per_ea = 8,
#'                      shifts = data.frame(region_id = 2, type = "mean",
#'                                          size = -0.3),
#'                      population_seed = 1, seed = 2, n_truth = 60)
#' head(sim)
#' tr <- attr(sim, "truth")
#' tr$shifted
#' subset(tr$indices, index == "fgt0")
#' p <- as_profile(sim, region_id = "region_id", strata = "strata")
#' spc_indices(p, indices = c("gini", "fgt0"))
simulate_bloc <- function(geometry = NULL, n_countries = 3L,
                          regions_per_country = 4L,
                          years = c(2018L, 2021L), ea_per_region = 12L,
                          hh_per_ea = 12L, icc = 0.2,
                          mu = c(food = 12.2, nonfood = 11.9),
                          sigma = c(food = 0.55, nonfood = 0.65), tau = 0.35,
                          copula = c("N", "C0", "F"),
                          region_effect = c("mrf", "re", "none"),
                          region_sd = 0.2, region_cor = 0.6,
                          mrf_lambda = 0.9, country_sd = 0.15,
                          urban_share = c(0.2, 0.5), urban_effect = 0.3,
                          trend = 0, inflation = 0.02, hhsize_mean = 5,
                          weight_cv = 0.3, region_households = 5e4,
                          shifts = NULL, poverty_lines = NULL,
                          line_ratio = 0.75, truth = TRUE, n_truth = 100L,
                          population_seed = NULL, seed = NULL,
                          profile = FALSE) {
  copula <- match.arg(copula)
  region_effect <- match.arg(region_effect)
  years <- sort(unique(as.integer(years)))
  stopifnot(length(years) >= 1, length(mu) == 2, length(sigma) == 2,
            all(sigma > 0), icc >= 0, icc < 1, abs(tau) < 1,
            hh_per_ea >= 1, region_sd >= 0, country_sd >= 0,
            mrf_lambda >= 0, mrf_lambda <= 1, abs(region_cor) <= 1)
  if (copula == "C0" && tau <= 0)
    stop("The Clayton copula needs tau > 0.", call. = FALSE)
  args <- as.list(environment())
  args$geometry <- NULL
  args$shifts <- NULL
  args$poverty_lines <- NULL

  # population ---------------------------------------------------------------
  pop <- .with_seed(population_seed, .bloc_population(
    geometry, n_countries, regions_per_country, region_effect, region_sd,
    region_cor, mrf_lambda, country_sd, urban_share, region_households))
  geom <- pop$geometry
  reg <- pop$regions
  R <- nrow(reg)
  ctry <- unique(reg$country)
  P <- (1 + inflation)^(years - years[1])
  names(P) <- years

  # poverty lines by country x year
  if (is.null(poverty_lines)) {
    ak <- reg$country_effect[match(ctry, reg$country)]
    base <- line_ratio * (exp(mu[1] + ak) + exp(mu[2] + ak))
    poverty_lines <- expand.grid(country = ctry, year = years,
                                 stringsAsFactors = FALSE)
    poverty_lines$poverty_line <- round(
      base[match(poverty_lines$country, ctry)] *
        P[as.character(poverty_lines$year)], 1)
  } else {
    poverty_lines <- as.data.frame(poverty_lines, stringsAsFactors = FALSE)
    if (!all(c("country", "year", "poverty_line") %in% names(poverty_lines)))
      stop("'poverty_lines' needs columns country, year and poverty_line.",
           call. = FALSE)
    key <- paste(poverty_lines$country, poverty_lines$year)
    miss <- setdiff(paste(rep(ctry, length(years)),
                          rep(years, each = length(ctry))), key)
    if (length(miss))
      stop("No poverty line for: ", paste(miss, collapse = ", "),
           call. = FALSE)
  }
  poverty_lines <- poverty_lines[order(poverty_lines$country,
                                       poverty_lines$year),
                                 c("country", "year", "poverty_line")]
  rownames(poverty_lines) <- NULL

  # region x year parameters, with the shifts ------------------------------
  shifts <- .check_shifts(shifts, reg$region_id, years)
  par <- expand.grid(r = seq_len(R), t = seq_along(years))
  par$region_id <- reg$region_id[par$r]
  par$country <- reg$country[par$r]
  par$region <- reg$region[par$r]
  par$year <- years[par$t]
  lp <- log(P[par$t]) + trend * (par$t - 1)
  par$m1 <- mu[1] + reg$country_effect[par$r] + reg$effect_food[par$r] + lp
  par$m2 <- mu[2] + reg$country_effect[par$r] + reg$effect_nonfood[par$r] +
    lp
  par$sigma1 <- sigma[1]
  par$sigma2 <- sigma[2]
  par$tau <- tau
  par$shifted <- FALSE
  par$shift <- ""
  for (i in seq_len(nrow(shifts))) {
    s <- shifts[i, ]
    hit <- par$region_id == s$region_id & par$year >= s$from
    if (!any(hit)) next
    par$shifted[hit] <- TRUE
    par$shift[hit] <- paste0(par$shift[hit], ifelse(par$shift[hit] == "",
                                                    "", "+"),
                             s$type, ":", s$size)
    if (s$type == "mean") {
      par$m1[hit] <- par$m1[hit] + s$size
      par$m2[hit] <- par$m2[hit] + s$size
    } else if (s$type == "inequality") {
      for (j in 1:2) {
        sg <- paste0("sigma", j); mm <- paste0("m", j)
        snew <- par[[sg]][hit] * (1 + s$size)
        par[[mm]][hit] <- par[[mm]][hit] - (snew^2 - par[[sg]][hit]^2) / 2
        par[[sg]][hit] <- snew
      }
    } else {
      lo <- if (copula == "C0") 0.01 else -0.95
      par$tau[hit] <- pmin(0.95, pmax(lo, par$tau[hit] + s$size))
    }
  }
  par$urban_share <- reg$urban_share[par$r]
  par$m1_urban <- par$m1 + urban_effect
  par$m2_urban <- par$m2 + urban_effect
  par$poverty_line <- poverty_lines$poverty_line[
    match(paste(par$country, par$year),
          paste(poverty_lines$country, poverty_lines$year))]

  # sample --------------------------------------------------------------------
  ea <- rep_len(as.integer(ea_per_region), R)
  d <- .with_seed(seed, .bloc_sample(par, reg, ea, as.integer(hh_per_ea),
                                     icc, copula, hhsize_mean, weight_cv),
                  restore = FALSE)

  regional <- par[, c("country", "region_id", "region", "year",
                      "urban_share", "m1_urban", "m1", "m2_urban", "m2",
                      "sigma1", "sigma2", "tau", "poverty_line", "shifted",
                      "shift")]
  names(regional)[names(regional) == "m1"] <- "m1_rural"
  names(regional)[names(regional) == "m2"] <- "m2_rural"
  regional$copula <- copula
  regional$icc <- icc
  regional$households <- reg$households[par$r]
  rownames(regional) <- NULL
  eff <- reg$country_effect + cbind(reg$effect_food, reg$effect_nonfood)
  eff <- sweep(eff, 2, colMeans(eff))
  tr <- list(
    indices = NULL, regional = regional, regions = reg,
    shifts = shifts, shifted = sort(unique(shifts$region_id)),
    poverty_lines = poverty_lines,
    mplpms = list(tau = tau, rho = sin(pi * tau / 2), sigma = unname(sigma),
                  copula = copula, icc = icc,
                  effects = data.frame(region_id = reg$region_id,
                                       mu1 = eff[, 1], mu2 = eff[, 2]),
                  urban_effect = urban_effect,
                  year_effects = stats::setNames(
                    log(P) + trend * (seq_along(years) - 1), years)),
    params = args, geometry = geom, adjacency = pop$adjacency)
  # the intercept of the mean equations (rural households, first year) once
  # the country and regional effects are centred
  tr$mplpms$intercept <- unname(mu) + colMeans(
    reg$country_effect + cbind(reg$effect_food, reg$effect_nonfood))
  attr(d, "truth") <- tr
  if (truth) tr$indices <- simulate_truth(d, n = n_truth)
  attr(d, "truth") <- tr
  if (profile) {
    p <- as_profile(d, region_id = "region_id", strata = "strata",
                    bloc = "simulated")
    attr(p, "truth") <- tr
    return(p)
  }
  d
}

#' Population values of the indices of a simulated bloc
#'
#' Computes the population (superpopulation) values of the Phase I indices
#' of every region (or country) and profile of a bloc simulated by
#' [simulate_bloc()], by deterministic quadrature: a product grid of
#' `n` x `n` mid-point quantiles of the copula (through its conditional
#' inverse, the Rosenblatt transform) in each stratum, mixed over the urban
#' and rural strata with the population shares. With the Gaussian copula the
#' cluster effect is absorbed exactly (each stratum is bivariate
#' log-normal); with another copula and `icc > 0` the cluster effect is
#' integrated on an additional `n_ea` x `n_ea` grid. Population values
#' depend only on the parameters, so identical region-profiles are computed
#' once. The mid-point error is of order 1/n (it comes mainly from the
#' truncated upper tail) and is removed to first order by Richardson
#' extrapolation, \eqn{2 T(n) - T(n/2)} (`extrapolate = TRUE`; not applied
#' to the headcount, a step function on the grid whose error is below
#' \eqn{1/n}): with
#' `n = 600`, the Gini, Atkinson, Watts and FGT values agree with 48 million
#' random draws to within 5e-5, and the Theil index to within 2e-4.
#'
#' Per-capita consumption is independent of the household size, so the
#' person-level values estimated by [spc_indices()] (`unit = "person"`) and
#' the household-level values coincide.
#'
#' @param x A data frame from [simulate_bloc()] (or its `truth` attribute).
#' @param by `"region"` or `"country"` (a mixture of the regions with their
#'   numbers of households).
#' @param indices Indices, as in [spc_indices()]; default all.
#' @param epsilon Atkinson inequality aversion.
#' @param n Grid size per dimension.
#' @param n_ea Grid size of the cluster effect for non-Gaussian copulas.
#' @param extrapolate Richardson extrapolation from the grids `n` and `n/2`.
#' @return A data frame with `country`, `region_id`, `region` (for
#'   `by = "region"`), `year`, `index` and `value`.
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 2,
#'                      ea_per_region = 4, hh_per_ea = 5, truth = FALSE,
#'                      population_seed = 1, seed = 1)
#' tv <- simulate_truth(sim, indices = c("gini", "fgt0"), n = 80)
#' head(tv)
#' simulate_truth(sim, by = "country", indices = "gini", n = 60)
simulate_truth <- function(x, by = c("region", "country"), indices = NULL,
                           epsilon = 0.5, n = 200L, n_ea = 7L,
                           extrapolate = TRUE) {
  by <- match.arg(by)
  tr <- if (is.list(x) && !is.data.frame(x) && !is.null(x$regional)) x else
    attr(x, "truth")
  if (is.null(tr$regional))
    stop("'x' must come from simulate_bloc().", call. = FALSE)
  indices <- indices %||% .all_indices
  bad <- setdiff(indices, .all_indices)
  if (length(bad)) stop("Unknown index: ", paste(bad, collapse = ", "),
                        call. = FALSE)
  rg <- tr$regional
  n <- max(as.integer(n), 4L)
  cop <- rg$copula[1]
  icc <- rg$icc[1]
  cache <- new.env(parent = emptyenv())
  scores <- function(tau, nn) {
    k <- paste(nn, format(tau, digits = 15))
    if (is.null(cache[[k]]))
      cache[[k]] <- .copula_grid(tau, cop, nn, icc, as.integer(n_ea))
    cache[[k]]
  }
  # one quadrature "cell" per distinct parameter set (relative to the line)
  cellkey <- function(d) paste(
    signif(d$m1_urban - log(d$poverty_line), 12),
    signif(d$m1_rural - log(d$poverty_line), 12),
    signif(d$m2_urban - log(d$poverty_line), 12),
    signif(d$m2_rural - log(d$poverty_line), 12),
    signif(d$sigma1, 12), signif(d$sigma2, 12), signif(d$tau, 12),
    signif(d$urban_share, 12))
  draws <- function(d, nn, wscale = 1) {
    # rows of d: cells; returns x, z, w, g (row of d)
    out <- lapply(seq_len(nrow(d)), function(i) {
      Z <- scores(d$tau[i], nn)
      sh <- d$urban_share[i]
      xu <- exp(d$m1_urban[i] + d$sigma1[i] * Z[, 1]) +
        exp(d$m2_urban[i] + d$sigma2[i] * Z[, 2])
      xr <- exp(d$m1_rural[i] + d$sigma1[i] * Z[, 1]) +
        exp(d$m2_rural[i] + d$sigma2[i] * Z[, 2])
      np <- nrow(Z)
      wv <- if (length(wscale) > 1) wscale[i] else wscale
      list(x = c(xu, xr), z = rep(d$poverty_line[i], 2 * np),
           w = c(rep(sh, np), rep(1 - sh, np)) / np * wv,
           g = rep(i, 2 * np))
    })
    list(x = unlist(lapply(out, `[[`, "x")), z = unlist(lapply(out, `[[`, "z")),
         w = unlist(lapply(out, `[[`, "w")), g = unlist(lapply(out, `[[`, "g")))
  }
  if (by == "region") {
    key <- cellkey(rg)
    uk <- unique(key)
    cells <- rg[match(uk, key), , drop = FALSE]
    compute <- function(nn) {
      dr <- draws(cells, nn)
      est <- .idx_engine(dr$x, dr$z, dr$w, dr$g, nrow(cells), indices,
                         epsilon)$est
      est[match(key, uk), , drop = FALSE]
    }
    base <- rg[, c("country", "region_id", "region", "year")]
  } else {
    gk <- paste(rg$country, rg$year)
    ug <- unique(gk)
    compute <- function(nn) {
      dr <- draws(rg, nn, wscale = rg$households)
      gi <- match(gk, ug)[dr$g]
      .idx_engine(dr$x, dr$z, dr$w, gi, length(ug), indices, epsilon)$est
    }
    base <- rg[match(ug, gk), c("country", "year")]
  }
  val <- compute(n)
  if (extrapolate) {
    # the headcount is a step function on the grid (error below 1/n, not
    # of order 1/n): extrapolating it would double its error
    ex <- colnames(val) != "fgt0"
    if (any(ex)) {
      v2 <- compute(n %/% 2L)
      val[, ex] <- pmax(2 * val[, ex] - v2[, ex], 0)
    }
  }
  out <- do.call(rbind, lapply(seq_along(indices), function(k)
    data.frame(base, index = indices[k], value = val[, k],
               stringsAsFactors = FALSE)))
  rownames(out) <- NULL
  out
}

# ---------------------------------------------------------------------------
# helpers

# evaluate expr with a seed, restoring the generator state afterwards
# (restore = TRUE) or leaving the stream as set (restore = FALSE)
.with_seed <- function(seed, expr, restore = TRUE) {
  if (is.null(seed)) return(expr)
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = genv) else NULL
  if (restore) on.exit({
    if (had) assign(".Random.seed", old, envir = genv) else
      if (exists(".Random.seed", envir = genv, inherits = FALSE))
        rm(".Random.seed", envir = genv)
  }, add = TRUE)
  set.seed(seed)
  expr
}

.check_shifts <- function(shifts, ids, years) {
  empty <- data.frame(region_id = ids[0], type = character(),
                      size = numeric(), from = integer(),
                      stringsAsFactors = FALSE)
  if (is.null(shifts) || !NROW(shifts)) return(empty)
  shifts <- as.data.frame(shifts, stringsAsFactors = FALSE)
  if (!all(c("region_id", "type", "size") %in% names(shifts)))
    stop("'shifts' needs columns region_id, type and size.", call. = FALSE)
  if (!"from" %in% names(shifts)) shifts$from <- max(years)
  shifts$from[is.na(shifts$from)] <- max(years)
  shifts$type <- as.character(shifts$type)
  bad <- setdiff(shifts$type, c("mean", "inequality", "dependence"))
  if (length(bad))
    stop("Unknown shift type(s): ", paste(bad, collapse = ", "),
         " (use mean, inequality or dependence).", call. = FALSE)
  miss <- setdiff(shifts$region_id, ids)
  if (length(miss))
    stop("Shifted region(s) not in the bloc: ", paste(miss, collapse = ", "),
         call. = FALSE)
  if (any(shifts$type == "inequality" & shifts$size <= -1))
    stop("An inequality shift must have size > -1.", call. = FALSE)
  shifts$region_id <- ids[match(as.character(shifts$region_id),
                                 as.character(ids))]
  shifts$from <- as.integer(shifts$from)
  shifts[, c("region_id", "type", "size", "from")]
}

.grid_geometry <- function(n_countries, regions_per_country) {
  rpc <- rep_len(as.integer(regions_per_country), n_countries)
  R <- sum(rpc)
  ncol <- ceiling(sqrt(R))
  i <- seq_len(R) - 1L
  col <- i %% ncol
  row <- i %/% ncol
  sq <- function(x0, y0) sf::st_polygon(list(rbind(
    c(x0, y0), c(x0 + 1, y0), c(x0 + 1, y0 + 1), c(x0, y0 + 1), c(x0, y0))))
  cc <- sprintf("C%02d", rep(seq_len(n_countries), rpc))
  sf::st_sf(region_id = seq_len(R),
            region = paste0("Region ", seq_len(R)), country = cc,
            geometry = sf::st_sfc(mapply(sq, col, row, SIMPLIFY = FALSE)))
}

.bloc_population <- function(geometry, n_countries, regions_per_country,
                             region_effect, region_sd, region_cor,
                             mrf_lambda, country_sd, urban_share,
                             region_households) {
  geom <- geometry %||% .grid_geometry(n_countries, regions_per_country)
  if (!inherits(geom, "sf") ||
      !all(c("region_id", "region", "country") %in% names(geom)))
    stop("'geometry' must be an sf layer with columns region_id, region ",
         "and country.", call. = FALSE)
  R <- nrow(geom)
  ctry <- unique(as.character(geom$country))
  ak <- stats::rnorm(length(ctry), 0, country_sd)
  if (length(ctry) > 1) ak <- ak - mean(ak) else ak <- 0
  adj <- if (R > 1) region_adjacency(geom, "queen") else NULL
  draw <- function() stats::rnorm(R, 0, region_sd)
  if (region_effect == "mrf" && R > 1) {
    W <- matrix(0, R, R)
    for (i in seq_len(R)) {
      v <- adj$nb[[i]]
      v <- v[v > 0]
      W[i, v] <- 1
    }
    W <- pmax(W, t(W))
    Q <- mrf_lambda * (diag(rowSums(W)) - W) + (1 - mrf_lambda) * diag(R)
    diag(Q) <- diag(Q) + 1e-8
    U <- chol(Q)
    sc <- sqrt(mean(diag(chol2inv(U))))
    draw <- function() as.numeric(backsolve(U, stats::rnorm(R))) / sc *
      region_sd
  }
  if (region_effect == "none" || region_sd == 0) {
    e1 <- e2 <- rep(0, R)
  } else {
    e1 <- draw()
    e2 <- region_cor * e1 + sqrt(1 - region_cor^2) * draw()
    e1 <- e1 - mean(e1)
    e2 <- e2 - mean(e2)
  }
  us <- if (length(urban_share) > 1)
    stats::runif(R, min(urban_share), max(urban_share)) else
      rep(urban_share, R)
  hh <- round(region_households * stats::rlnorm(R, -0.125, 0.5))
  reg <- data.frame(region_id = geom$region_id,
                    region = as.character(geom$region),
                    country = as.character(geom$country),
                    country_effect = ak[match(as.character(geom$country),
                                              ctry)],
                    effect_food = e1, effect_nonfood = e2,
                    urban_share = us, households = pmax(hh, 100),
                    stringsAsFactors = FALSE)
  list(geometry = geom, regions = reg, adjacency = adj)
}

# Kendall's tau -> copula parameter
.tau2par <- function(tau, copula) {
  switch(copula,
    N = sin(pi * tau / 2),
    C0 = 2 * tau / (1 - tau),
    F = {
      if (abs(tau) < 1e-10) 0 else {
        f <- function(th) {
          deb <- stats::integrate(function(t) t / expm1(t), 0, th)$value / th
          1 - 4 / th * (1 - deb) - tau
        }
        stats::uniroot(f, if (tau > 0) c(1e-6, 200) else c(-200, -1e-6),
                       tol = 1e-12)$root
      }
    })
}

# second uniform of a copula pair from the first (u) and an independent
# uniform (w): the conditional inverse (Rosenblatt) of the copula
.cop_cond_inv <- function(u, w, th, copula) {
  if (copula == "C0") {
    ((w^(-th / (1 + th)) - 1) * u^(-th) + 1)^(-1 / th)
  } else if (copula == "F") {
    ifelse(abs(th) < 1e-10, w,
           -log1p(w * expm1(-th) / (w + (1 - w) * exp(-th * u))) / th)
  } else stop("internal: copula")
}

# standard-normal scores of a copula pair on a mid-point grid
.copula_grid <- function(tau, copula, n, icc = 0, n_ea = 7L) {
  q <- (seq_len(n) - 0.5) / n
  u <- rep(q, each = n)
  w <- rep(q, times = n)
  if (copula == "N") {
    rho <- sin(pi * tau / 2)
    z1 <- stats::qnorm(u)
    z2 <- rho * z1 + sqrt(1 - rho^2) * stats::qnorm(w)
    return(cbind(z1, z2))
  }
  th <- .tau2par(tau, copula)
  v <- .cop_cond_inv(u, w, th, copula)
  v <- pmin(pmax(v, 1e-15), 1 - 1e-15)
  Z <- cbind(stats::qnorm(u), stats::qnorm(v))
  if (icc > 0) {
    rho <- sin(pi * tau / 2)
    qe <- (seq_len(n_ea) - 0.5) / n_ea
    e1 <- stats::qnorm(rep(qe, each = n_ea))
    e2 <- rho * e1 + sqrt(1 - rho^2) * stats::qnorm(rep(qe, times = n_ea))
    k <- length(e1)
    Z <- cbind(sqrt(1 - icc) * rep(Z[, 1], times = k) +
                 sqrt(icc) * rep(e1, each = nrow(Z)),
               sqrt(1 - icc) * rep(Z[, 2], times = k) +
                 sqrt(icc) * rep(e2, each = nrow(Z)))
  }
  Z
}

# draw the sample of every region x year (rows of par)
.bloc_sample <- function(par, reg, ea, m, icc, copula, hhsize_mean,
                         weight_cv) {
  R <- nrow(reg)
  # enumeration areas
  nr <- ea[par$r]
  nu <- pmax(2L, round(nr * par$urban_share))
  nu <- pmin(nu, pmax(nr - 2L, 1L))
  nru <- pmax(nr - nu, 1L)
  cell <- rep(seq_len(nrow(par)), nu + nru)
  urban <- unlist(lapply(seq_len(nrow(par)), function(i)
    c(rep(TRUE, nu[i]), rep(FALSE, nru[i]))))
  nE <- length(cell)
  rho_c <- sin(pi * par$tau[cell] / 2)
  x1 <- stats::rnorm(nE)
  x2 <- rho_c * x1 + sqrt(1 - rho_c^2) * stats::rnorm(nE)
  kap <- exp(weight_cv * stats::rnorm(nE) - weight_cv^2 / 2)
  nh <- ifelse(urban, nu[cell], nru[cell])
  H <- reg$households[par$r[cell]] *
    ifelse(urban, par$urban_share[cell], 1 - par$urban_share[cell])
  wE <- H / (nh * m) * kap
  # households
  e <- rep(seq_len(nE), each = m)
  n <- length(e)
  ce <- cell[e]
  tau_h <- par$tau[ce]
  a <- stats::rnorm(n)
  b <- stats::rnorm(n)
  if (copula == "N") {
    rho <- sin(pi * tau_h / 2)
    z1 <- a
    z2 <- rho * a + sqrt(1 - rho^2) * b
  } else {
    u <- stats::pnorm(a)
    w <- stats::pnorm(b)
    th <- vapply(tau_h[!duplicated(tau_h)], .tau2par, numeric(1),
                 copula = copula)
    v <- .cop_cond_inv(u, w, th[match(tau_h, tau_h[!duplicated(tau_h)])],
                       copula)
    v <- pmin(pmax(v, 1e-15), 1 - 1e-15)
    z1 <- a
    z2 <- stats::qnorm(v)
  }
  ur <- urban[e]
  l1 <- ifelse(ur, par$m1_urban[ce], par$m1[ce]) + par$sigma1[ce] *
    (sqrt(icc) * x1[e] + sqrt(1 - icc) * z1)
  l2 <- ifelse(ur, par$m2_urban[ce], par$m2[ce]) + par$sigma2[ce] *
    (sqrt(icc) * x2[e] + sqrt(1 - icc) * z2)
  hs <- 1L + stats::rpois(n, max(hhsize_mean - 1, 0))
  fpc <- exp(l1)
  npc <- exp(l2)
  # enumeration-area codes, unique within country x year
  cy <- paste(par$country, par$year)[cell]
  eacode <- stats::ave(seq_len(nE), cy, FUN = seq_along)
  mil <- ifelse(ur, 1L, 2L)
  d <- data.frame(country = par$country[ce], region = par$region[ce],
                  region_id = par$region_id[ce], year = par$year[ce],
                  vague = 1L,
                  strata = paste(par$country[ce], par$year[ce],
                                 par$region[ce], mil, sep = ":"),
                  milieu = mil, grappe = eacode[e],
                  hhid = eacode[e] * 1000L + stats::ave(e, e, FUN = seq_along),
                  hhweight = wE[e], hhsize = hs, dali = fpc * hs,
                  dnal = npc * hs, dtot = (fpc + npc) * hs, food_pc = fpc,
                  nonfood_pc = npc, zref = par$poverty_line[ce],
                  stringsAsFactors = FALSE)
  d
}
