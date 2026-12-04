# Layer 10: linking the unconditional (Phase I) and conditional (Phase II)
# schemes region by region (Table 8 of the companion article).

.link_poverty_indices <- c("watts", "sen", "fgt0", "fgt1", "fgt2", "sst",
                      "foster0", "foster1")

# map region_id <-> (country, region) from the regional object or `map`
.link_map <- function(regional, map) {
  if (!is.null(map)) {
    m <- as.data.frame(map)
    .check_cols(m, c("region_id", "country", "region"), "map")
    m <- unique(m[, c("region_id", "country", "region")])
    m$region_id <- as.character(m$region_id)
    return(m[!duplicated(m$region_id), ])
  }
  e <- regional$effects
  if (!is.null(e$region_name)) {
    m <- unique(data.frame(region_id = as.character(e$region_id),
                           region = e$region_name, stringsAsFactors = FALSE))
    g <- regional$geometry
    if (!is.null(g) && "country" %in% names(g))
      m$country <- as.character(g$country)[match(m$region_id,
                                                 as.character(g$region_id))]
    return(m)
  }
  stop("Give 'map' (region_id, country, region) to match the regional ",
       "effects to the Phase I units.", call. = FALSE)
}

#' Link Phase I signals and Phase II regional estimates (Table 8)
#'
#' For each flagged region, sets the unconditional estimates of Phase I
#' (index values, growth, S2/S3 signals and priority) beside the
#' conditional estimates of Phase II (the regional MRF effects of the
#' MPLPMS in the mean, scale and dependence equations, and the regional
#' average Kendall's tau): the region-by-region tabulation that Section 5.3
#' of the companion article requires to turn the joint readings of Table 8
#' into tested findings.
#'
#' The `reading` column classifies each region by whether its Phase I
#' deviation persists after conditioning on household characteristics
#' (Section 2.4 and Table 8 of the companion article: "significant regional
#' effects in the conditional means and variances", figures 22 to 25):
#' * `"structural"`: an adverse regional effect is significant, i.e. the
#'   interval of the effect on log food or log non-food spending is below 0
#'   (the region spends less than households with the same characteristics
#'   elsewhere) or, with `basis = "mean_scale"` (default), the interval of
#'   a scale effect (log sigma of food or non-food) is above 0 (consumption
#'   is more dispersed than for comparable households elsewhere, which puts
#'   more of them below a line that lies under the median, and raises
#'   inequality): a location-specific component;
#' * `"higher-than-expected"`: no adverse effect, and a mean effect is
#'   significantly positive;
#' * `"compositional"`: no significant adverse or positive effect; the Phase
#'   I signal is consistent with the composition of the regional population.
#'
#' `reading_effects` lists the significant effects behind the reading (e.g.
#' `"mu2-; sigma1+"`). `basis = "mean"` classifies on the mean effects only
#' (the rule before the P5/P6 audit). The intervals are the model-based
#' ones of `regional`; they ignore the survey design and are 1.5 to 2 times
#' too narrow for the WAEMU data (see [design_bootstrap()]), so borderline
#' readings should be confirmed.
#'
#' The column `tau_quartile` (1 to 4) places the regional tau among all
#' regions, `sigma_quartile` the larger of the two scale effects;
#' `persistent_poverty` is S2 on a poverty index in both profiles;
#' `growth_rank_<index>` ranks the units of `signals` by the growth rate of
#' the index (`rank_by = "growth"`, the rate of Table 4,
#' \eqn{100 (I_2 - I_1)/I_1}{100 (I2 - I1)/I1}, as used for "highest
#' growth" in Table 10; 1 = largest rise; units with a zero base value,
#' whose rate is undefined, are not ranked) or by the absolute change
#' \eqn{I_2 - I_1}{I2 - I1} (`rank_by = "change"`).
#'
#' @param signals A regional [spc_signals()] object.
#' @param regional An `mplpms_regional` object ([mplpms_regional()]), e.g.
#'   the `regional` element of a stored fit extract.
#' @param register Optional [spc_register()]: its regions are the flagged
#'   set, and its `rule` and `priority` are added.
#' @param units Optional data frame of units (`country`, `region`) used
#'   instead of the register; by default the units with priority >= 2.
#' @param indices Phase I indices shown (default the poverty indices
#'   present plus the Gini index).
#' @param map Optional data frame with `region_id`, `country` and `region`
#'   (e.g. `unique(profile[, c("region_id", "country", "region")])`) to
#'   match regional effects to the Phase I units; by default the region
#'   names stored in `regional`.
#' @param basis Effects behind the `reading`: `"mean_scale"` (default; mean
#'   and scale effects, as Table 8) or `"mean"` (mean effects only).
#' @param rank_by Ranking of `growth_rank_<index>`: `"growth"` (default;
#'   growth rate) or `"change"` (absolute change).
#' @return An object of class `spc_link`: a data frame with one row per
#'   flagged region (identifiers, `priority`, `rule`, Phase I columns
#'   `<index>_<year>`, `<index>_growth`, `<index>_S3`, `growth_rank_<index>`,
#'   `persistent_poverty`, `rising_poverty`; Phase II columns
#'   `<param>_effect`, `<param>_se`, `<param>_lower`, `<param>_upper` for
#'   every equation, `mu1_pct`, `mu2_pct` (percentage effects), `tau`,
#'   `tau_quartile`, `sigma_quartile`, `reading` and `reading_effects`).
#'   Attributes `years`, `indices`, `basis`, `rank_by`.
#' @seealso [spc_signals()], [spc_register()], [mplpms_regional()],
#'   [policy_map()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
#' reg <- spc_register(sig, top_n = 3)
#' # a regional MPLPMS result for the same regions (here made up; in
#' # practice mplpms_regional(fit))
#' u <- unique(as.data.frame(sig)[, c("country", "region")])
#' u$region_id <- seq_len(nrow(u))
#' eff <- do.call(rbind, lapply(c("mu1", "mu2", "sigma1", "sigma2", "theta"),
#'   function(pa) data.frame(parameter = pa, region_id = as.character(u$region_id),
#'                           estimate = rnorm(nrow(u), 0, 0.1), se = 0.03)))
#' eff$lower <- eff$estimate - 1.96 * eff$se
#' eff$upper <- eff$estimate + 1.96 * eff$se
#' rg <- structure(list(effects = eff,
#'                      parameters = data.frame(region_id = as.character(u$region_id),
#'                                              tau = runif(nrow(u), 0.2, 0.5))),
#'                 class = "mplpms_regional")
#' lk <- spc_link(sig, rg, register = reg, map = u)
#' lk[, c("country", "region", "priority", "watts_growth", "mu1_pct", "reading")]
spc_link <- function(signals, regional, register = NULL, units = NULL,
                     indices = NULL, map = NULL,
                     basis = c("mean_scale", "mean"),
                     rank_by = c("growth", "change")) {
  basis <- match.arg(basis)
  rank_by <- match.arg(rank_by)
  if (!inherits(signals, "spc_signals"))
    stop("'signals' must be an spc_signals object.", call. = FALSE)
  if (!inherits(regional, "mplpms_regional"))
    stop("'regional' must come from mplpms_regional().", call. = FALSE)
  a <- attributes(signals)
  yrs <- as.character(a$years)
  s <- as.data.frame(signals)
  if (!all(c("country", "region") %in% names(s)))
    stop("'signals' must be a regional table (country and region).",
         call. = FALSE)
  pov <- intersect(unique(s$index), .link_poverty_indices)
  indices <- indices %||% c(pov, intersect("gini", unique(s$index)))
  key <- function(d) paste(d$country, d$region, sep = "\r")
  s$.key <- key(s)
  # flagged set
  if (!is.null(register)) {
    u <- as.data.frame(register)[, c("country", "region", "rule",
                                     "priority")]
  } else if (!is.null(units)) {
    u <- as.data.frame(units)[, c("country", "region")]
  } else {
    pr <- stats::aggregate(priority ~ country + region, data = s, FUN = max)
    u <- pr[pr$priority >= 2, c("country", "region", "priority")]
  }
  u$.key <- key(u)
  out <- u
  # Phase I columns
  for (ix in indices) {
    si <- s[s$index == ix, , drop = FALSE]
    j <- match(out$.key, si$.key)
    for (y in yrs) out[[paste0(ix, "_", y)]] <- si[[paste0("value_", y)]][j]
    out[[paste0(ix, "_growth")]] <- si$growth[j]
    out[[paste0(ix, "_S3")]] <- si$S3[j]
    rk <- rank(-si[[rank_by]], na.last = "keep", ties.method = "min")
    out[[paste0("growth_rank_", ix)]] <- rk[j]
  }
  sp <- s[s$index %in% pov, , drop = FALSE]
  s2a <- sp[[paste0("S2_", yrs[1])]] %in% TRUE &
    sp[[paste0("S2_", yrs[length(yrs)])]] %in% TRUE
  out$persistent_poverty <- out$.key %in% sp$.key[s2a]
  out$rising_poverty <- out$.key %in% sp$.key[sp$S3 %in% TRUE]
  if (is.null(out$priority)) {
    pr <- tapply(s$priority, s$.key, max)
    out$priority <- as.numeric(pr[out$.key])
  }
  # Phase II columns
  m <- .link_map(regional, map)
  m$.key <- paste(m$country %||% NA, m$region, sep = "\r")
  if (is.null(m$country) || all(is.na(m$country))) {
    if (anyDuplicated(m$region))
      stop("Region names are not unique; give 'map' with countries.",
           call. = FALSE)
    out$region_id <- m$region_id[match(out$region, m$region)]
  } else {
    out$region_id <- m$region_id[match(out$.key, m$.key)]
  }
  if (anyNA(out$region_id))
    warning(sum(is.na(out$region_id)), " flagged region(s) without a ",
            "Phase II estimate: ",
            paste(utils::head(out$region[is.na(out$region_id)], 5),
                  collapse = ", "), call. = FALSE)
  e <- regional$effects
  e$region_id <- as.character(e$region_id)
  for (pa in unique(e$parameter)) {
    ep <- e[e$parameter == pa, , drop = FALSE]
    j <- match(out$region_id, ep$region_id)
    out[[paste0(pa, "_effect")]] <- ep$estimate[j]
    out[[paste0(pa, "_se")]] <- ep$se[j]
    out[[paste0(pa, "_lower")]] <- ep$lower[j]
    out[[paste0(pa, "_upper")]] <- ep$upper[j]
  }
  for (pa in intersect(c("mu1", "mu2"), unique(e$parameter)))
    out[[paste0(pa, "_pct")]] <- 100 * (exp(out[[paste0(pa, "_effect")]]) - 1)
  quart <- function(x, all) {
    q <- stats::quantile(all, c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE)
    ifelse(is.na(x), NA_integer_, 1L + (x > q[1]) + (x > q[2]) + (x > q[3]))
  }
  pp <- regional$parameters
  if (!is.null(pp) && "tau" %in% names(pp)) {
    pp <- pp[!duplicated(as.character(pp$region_id)), , drop = FALSE]
    tau_all <- pp$tau
    out$tau <- pp$tau[match(out$region_id, as.character(pp$region_id))]
    out$tau_quartile <- quart(out$tau, tau_all)
  }
  sg <- intersect(c("sigma1", "sigma2"), unique(e$parameter))
  if (length(sg)) {
    smax <- do.call(pmax, lapply(sg, function(p)
      e$estimate[e$parameter == p][match(unique(e$region_id),
                                         e$region_id[e$parameter == p])]))
    out$sigma_quartile <- quart(do.call(pmax, lapply(sg, function(p)
      out[[paste0(p, "_effect")]])), smax)
  }
  # significant effects: adverse (a lower mean, or with basis "mean_scale" a
  # larger scale) and favourable (a higher mean)
  sig_at <- function(pa, side) {
    v <- out[[paste0(pa, if (side == "-") "_upper" else "_lower")]]
    if (is.null(v)) return(rep(FALSE, nrow(out)))
    if (side == "-") (v < 0) %in% TRUE else (v > 0) %in% TRUE
  }
  adverse <- list(`mu1-` = sig_at("mu1", "-"), `mu2-` = sig_at("mu2", "-"))
  if (basis == "mean_scale")
    adverse <- c(adverse, list(`sigma1+` = sig_at("sigma1", "+"),
                               `sigma2+` = sig_at("sigma2", "+")))
  favour <- list(`mu1+` = sig_at("mu1", "+"), `mu2+` = sig_at("mu2", "+"))
  neg <- Reduce(`|`, adverse)
  posi <- Reduce(`|`, favour)
  lab <- function(l) {
    m <- do.call(cbind, l)
    apply(m, 1, function(r) paste(names(l)[r], collapse = "; "))
  }
  out$reading <- ifelse(is.na(out$region_id), NA_character_,
                        ifelse(neg, "structural",
                               ifelse(posi, "higher-than-expected",
                                      "compositional")))
  out$reading_effects <- ifelse(is.na(out$region_id), NA_character_,
                                ifelse(neg, lab(adverse),
                                       ifelse(posi, lab(favour), "")))
  out$.key <- NULL
  first <- c("country", "region", "region_id", "priority", "rule")
  out <- out[, c(intersect(first, names(out)),
                 setdiff(names(out), first)), drop = FALSE]
  out <- out[order(-out$priority), , drop = FALSE]
  rownames(out) <- NULL
  structure(out, class = c("spc_link", "data.frame"), years = yrs,
            indices = indices, basis = basis, rank_by = rank_by)
}

#' @export
print.spc_link <- function(x, ...) {
  if (is.null(attr(x, "years"))) return(NextMethod())
  d <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  .catw("<spc_link> ", nrow(d), " flagged ",
        if (nrow(d) == 1) "region" else "regions", "\n",
        "  Phase II reading: ",
        paste(names(table(d$reading)), table(d$reading), sep = " ",
              collapse = "; "), "\n")
  show <- intersect(c("country", "region", "priority", "mu1_pct", "mu2_pct",
                      "tau", "reading"), names(d))
  dd <- d[, show, drop = FALSE]
  num <- vapply(dd, is.numeric, logical(1))
  dd[num] <- lapply(dd[num], signif, 3)
  print(utils::head(dd, 15), row.names = FALSE)
  invisible(x)
}
