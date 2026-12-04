# Layer 9 helper: design-preserving subsamples of a profile.

#' Stratified cluster subsample of a profile
#'
#' Draws whole clusters (enumeration areas) within groups (see `by`),
#' so that the subsample keeps the clustering of
#' the survey design and the share of each group. Used by the layer 9
#' functions ([dependence_shift()], [endog_check()],
#' [adjacency_sensitivity()], [design_bootstrap()],
#' [margin_select_subgroup()]) to keep new copula fits feasible: a full
#' corrected WAEMU fit takes hours, a fit on 15,000 to 20,000 households
#' minutes.
#'
#' The sampling fraction is `n / nrow(profile)`, applied to the clusters of
#' every group (at least one cluster per group), so the number of
#' households drawn is close to, not exactly, `n`. Because the number of
#' clusters drawn in a group is rounded (and at least one), the realised
#' fraction \eqn{k_g / N_g}{k_g / N_g} varies between groups (from 0.069 to
#' 0.100 for a 10,000-household WAEMU subsample, from 0.029 to 0.056 for
#' 5,000). With `rescale = TRUE` (default) the survey weights are
#' therefore multiplied by the inverse second-phase fraction
#' \eqn{N_g / k_g}{N_g / k_g} of their group (two-phase weights), so that
#' the weighted subsample represents the population as the full sample
#' does; unchanged weights over-represent the groups whose fraction was
#' rounded up, also after normalisation to mean 1.
#'
#' The subsample is a stratified cluster sample within the groups `by`. The
#' design strata of the profile, which are finer (region x milieu in the
#' EHCVM), are no longer sampled in fixed proportions and many keep a single
#' cluster (169 of 283 strata in a 5,000-household WAEMU subsample), so
#' variance estimation on a subsample should treat the groups `by` as the
#' strata, as [design_bootstrap()] does.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object or data
#'   frame with a cluster column.
#' @param n Target number of households.
#' @param by Grouping columns within which clusters are drawn (absent
#'   columns are ignored); by default country, year and region, so that
#'   every region of the profile stays in the subsample.
#' @param cluster Cluster column (`"cluster"`; `"grappe"` in raw files).
#' @param seed Optional random seed (the random number stream of the
#'   session is restored afterwards).
#' @param weight Weight column rescaled when `rescale = TRUE` (ignored when
#'   absent).
#' @param rescale Multiply the weights by the inverse second-phase sampling
#'   fraction of their group (see Details).
#' @return The subsample (same class as `profile`), with attribute
#'   `subsample`: target `n`, households drawn `n`, `fraction`, `clusters`
#'   drawn, the grouping columns `by`, `seed`, `rescaled` and
#'   `weight_factor` (range of the weight multipliers).
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' s <- subsample_profile(p, n = 800, seed = 1)
#' nrow(s)
#' attr(s, "subsample")
#' # whole clusters are kept
#' all(table(s$cluster) == table(p$cluster)[names(table(s$cluster))])
#' # the weighted subsample represents the same population
#' c(sum(p$weight), sum(s$weight))
subsample_profile <- function(profile, n, by = c("country", "year", "region_id"),
                              cluster = "cluster", seed = NULL,
                              weight = "weight", rescale = TRUE) {
  stopifnot(is.data.frame(profile), length(n) == 1, n > 0)
  if (!cluster %in% names(profile))
    stop("Cluster column '", cluster, "' not found.", call. = FALSE)
  by <- intersect(by, names(profile))
  by <- by[vapply(by, function(v) !anyNA(profile[[v]]), logical(1))]
  if (n >= nrow(profile)) return(profile)
  frac <- n / nrow(profile)
  g <- if (length(by)) interaction(profile[by], drop = TRUE) else
    factor(rep("all", nrow(profile)))
  cl <- paste(g, profile[[cluster]], sep = "\r")
  ucl <- unique(data.frame(g = g, cl = cl, stringsAsFactors = FALSE))
  by_g <- split(ucl$cl, ucl$g)
  # the same draws as before the weights were rescaled (same seed, same
  # order of groups and clusters)
  pick <- .with_seed(seed, unlist(lapply(by_g, function(v) {
    k <- max(1L, round(length(v) * frac))
    v[sample.int(length(v), k)]
  }), use.names = FALSE))
  keep <- cl %in% pick
  out <- profile[keep, , drop = FALSE]
  # two-phase weights: clusters available / clusters drawn in each group
  n_g <- lengths(by_g)
  k_g <- pmax(1L, round(n_g * frac))
  fac <- unname((n_g / k_g)[as.character(g[keep])])
  rescaled <- rescale && weight %in% names(out)
  if (rescaled) out[[weight]] <- out[[weight]] * fac
  attr(out, "subsample") <- list(n_target = n, n = nrow(out), fraction = frac,
                                 clusters = length(pick), by = by,
                                 seed = seed, rescaled = rescaled,
                                 weight_factor = range(fac))
  out
}

# Remove the regional smoother (and optionally the country random effect)
# from some equations of an mplpms_formula: a lighter model for the layer 9
# refits (the scale equations rarely need the 103-region smoother, which
# multiplies the cost of every smoothing-parameter iteration).
.drop_terms <- function(fm, eqs, region = "region_id", country = NULL) {
  env <- environment(fm[[1]])
  st <- attr(fm, "settings")
  pat <- c(paste0("^s[(]", region, "[,)]"),
           if (!is.null(country)) paste0("^s[(]", country, "[,)]"))
  for (e in eqs) {
    f <- fm[[e]]
    tl <- attr(stats::terms(f), "term.labels")
    keep <- tl[!Reduce(`|`, lapply(pat, grepl, x = tl))]
    lhs <- if (length(f) == 3) paste(deparse(f[[2]]), collapse = "") else ""
    rhs <- if (length(keep)) paste(keep, collapse = " + ") else "1"
    fm[[e]] <- stats::as.formula(paste(lhs, "~", rhs), env = env)
  }
  attr(fm, "settings") <- st
  fm
}
