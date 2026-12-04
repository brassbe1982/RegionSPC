# Layer 8: Phase II multivariate partially linear copula profile monitoring
# system (MPLPMS), built on GJRM::gjrm().

.mplpms_mean_default <- c("year", "wave", "Residency", "hgender2", "hage",
                          "hmstat4", "hreligion2", "heduc2", "LiteracyStat",
                          "hdiploma2", "hhandig2", "hSectEconAct",
                          "hOccupStat7D3", "hOccupStat12M", "hhsize")
.mplpms_disp_default <- c("year", "wave", "Residency")
.mplpms_params <- c("mu1", "mu2", "sigma1", "sigma2", "theta")

.need_gjrm <- function() {
  if (!requireNamespace("GJRM", quietly = TRUE) ||
      !requireNamespace("mgcv", quietly = TRUE))
    stop("Packages 'GJRM' and 'mgcv' are needed for the MPLPMS; install ",
         "them with install.packages(c(\"GJRM\", \"mgcv\")).", call. = FALSE)
  invisible(TRUE)
}

#' Adjacency for the MPLPMS spatial smoother, with an island fix
#'
#' Wraps [region_adjacency()] and links regions that have no neighbour
#' (islands) to their nearest region, so that every region of the Markov
#' random field (MRF) smoother is penalised towards its neighbours: with
#' `islands = "nearest"` each island is linked to the region whose
#' representative point is closest. Distances are great-circle distances
#' between points on the surface of each region. On the bundled open-licence
#' WAEMU layer ([bloc_geometry()]) queen contiguity leaves no island (the
#' Bolama archipelago, region 63 in Guinea-Bissau, touches Quinara), so the
#' rule adds no link there; it applies to other layers and adjacency types
#' (e.g. a layer without Quinara, or a coarser simplification).
#'
#' @param x An `sf` layer from [bloc_geometry()].
#' @param type Adjacency type passed to [region_adjacency()].
#' @param islands `"nearest"` (default) links each island to its nearest
#'   region (both ways); `"none"` leaves islands unlinked (mgcv then leaves
#'   their effect unpenalised).
#' @param ... Further arguments for [region_adjacency()] (`id`, `d`, `k`,
#'   `polys`).
#' @return An `spc_adjacency` object (see [region_adjacency()]) whose
#'   `xt = list(nb = ...)` element can be passed to [mplpms_formula()] or
#'   [mplpms()]. The element `island_links` records the added links.
#' @seealso [region_adjacency()], [mplpms()]
#' @export
#' @examples
#' a <- mplpms_adjacency()
#' nrow(a$island_links)            # no island on the WAEMU layer
#' a$xt$nb[["63"]]                 # Bolama's neighbour: Quinara (60)
#' # without Quinara, Bolama becomes an island and is linked to its nearest
#' # region
#' g <- bloc_geometry()
#' mplpms_adjacency(g[g$region_id != 60, ])$island_links
mplpms_adjacency <- function(x = bloc_geometry(), type = "queen",
                             islands = c("nearest", "none"), ...) {
  islands <- match.arg(islands)
  a <- region_adjacency(x, type = type, ...)
  a$island_links <- data.frame(island = character(), linked_to = character(),
                               distance_km = numeric())
  if (islands == "none" || !length(a$islands) || type == "polys") return(a)
  ids <- a$ids
  pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(x)))
  nbl <- a$xt$nb
  links <- list()
  for (isl in a$islands) {
    i <- match(isl, ids)
    d <- as.numeric(sf::st_distance(pts[i], pts)) / 1000
    d[i] <- Inf
    j <- which.min(d)
    nbl[[i]] <- sort(unique(c(nbl[[i]], j)))
    nbl[[j]] <- sort(unique(c(nbl[[j]], i)))
    links[[isl]] <- data.frame(island = isl, linked_to = ids[j],
                               distance_km = d[j])
  }
  nbl <- lapply(nbl, as.integer)
  names(nbl) <- ids
  a$xt <- list(nb = nbl)
  nb <- lapply(nbl, function(v) if (length(v)) v else 0L)
  names(nb) <- NULL
  attributes(nb) <- attributes(a$nb)
  a$nb <- nb
  a$islands <- ids[lengths(nbl) == 0]
  a$island_links <- do.call(rbind, links)
  rownames(a$island_links) <- NULL
  a
}

# Default MRF adjacency: queen contiguity of the bundled bloc layer,
# restricted to the regions present in the profile. The links among the
# regions kept are those of the full layer (contiguity is recomputed on the
# subset, which gives the induced subgraph); a region left without a
# neighbour is linked to its nearest kept region by the island rule of
# mplpms_adjacency().
.mplpms_default_adjacency <- function(profile = NULL, region = "region_id") {
  g <- bloc_geometry()
  if (is.null(profile) || !region %in% names(profile))
    return(mplpms_adjacency(g))
  ids <- as.character(g$region_id)
  have <- unique(as.character(profile[[region]]))
  have <- have[!is.na(have)]
  bad <- setdiff(have, ids)
  if (length(bad))
    stop("Region(s) not in the bundled WAEMU layer: ",
         paste(utils::head(bad, 10), collapse = ", "),
         ". Pass an adjacency built from your own geometry (see ",
         "mplpms_adjacency()).", call. = FALSE)
  if (length(have) == length(ids)) return(mplpms_adjacency(g))
  if (length(have) < 2)
    stop("The MRF smoother needs at least two regions.", call. = FALSE)
  a <- mplpms_adjacency(g[ids %in% have, ])
  isl <- a$island_links
  message("The profile covers ", length(have), " of the ", length(ids),
          " regions: the default adjacency is restricted to them (",
          sum(lengths(a$xt$nb)) / 2, " links)",
          if (!is.null(isl) && nrow(isl))
            paste0("; ", nrow(isl), " region(s) left without a neighbour ",
                   "linked to the nearest region (",
                   paste(isl$island, "->", isl$linked_to, collapse = ", "),
                   ")"),
          ".")
  a
}

# turn an adjacency specification into an mgcv `xt` list
.as_xt <- function(adjacency) {
  if (is.null(adjacency)) return(NULL)
  if (inherits(adjacency, "spc_adjacency")) return(adjacency$xt)
  if (is.list(adjacency) && any(c("nb", "polys", "penalty") %in%
                                names(adjacency))) return(adjacency)
  if (is.list(adjacency) && length(adjacency) && is.matrix(adjacency[[1]]))
    return(list(polys = adjacency))
  if (is.list(adjacency) && length(adjacency) && !is.null(names(adjacency)))
    return(list(nb = adjacency))
  stop("'adjacency' must be an spc_adjacency object, an mgcv xt list ",
       "(nb, polys or penalty), a polygon list or a named neighbour list.",
       call. = FALSE)
}

.xt_names <- function(xt) {
  if (!is.null(xt$nb)) return(names(xt$nb))
  if (!is.null(xt$polys)) return(unique(names(xt$polys)))
  if (!is.null(xt$penalty)) return(colnames(xt$penalty))
  NULL
}

#' Model formulas of the MPLPMS
#'
#' Builds the five equations of the MPLPMS (Table 6 of the companion
#' article): the means of log food and log non-food consumption (log-normal
#' margins), the two scale parameters and the copula dependence parameter.
#' Every equation contains the year and wave effects, residency, a country
#' random effect and a spatial smoother over regions; the two mean
#' equations add the household-head covariates and a smooth of age. The
#' defaults reproduce the published specification, i.e. the estimation code
#' of Appendix A of the article. Table 6 of the article also lists a
#' Gaussian random effect for the head's country of origin in the two mean
#' equations, but the published fit (Appendix A, Table 7) has none; to add
#' it, append `'s(hnation2, bs = "re")'` to the default `mean_covariates`.
#'
#' Covariates are given by column name. `year` and `wave` (or any name in
#' `factors`) enter as `as.factor()`, `age` as `s(age)` when
#' `age_smooth = TRUE`; a string that already contains `(` is used verbatim
#' (e.g. `"s(hhsize, k = 5)"`). When `profile` is given, covariates absent
#' from it, and factors with a single level, are dropped with a message, so
#' the same call works for the generic profile of any bloc
#' ([as_profile()]); the country random effect is dropped when there is a
#' single country.
#'
#' @param profile Optional [as_profile()] data (or any data frame) used to
#'   check the covariates.
#' @param mean_covariates Covariates of the two mean equations.
#' @param disp_covariates Covariates of the two scale equations.
#' @param dep_covariates Covariates of the dependence equation.
#' @param response Names of the two responses (default the profile columns
#'   `food` and `nonfood`).
#' @param region Column identifying regions (a factor whose levels are the
#'   names of the neighbour list).
#' @param country Column identifying countries.
#' @param region_smooth `"mrf"` (Markov random field, default), `"re"`
#'   (independent region random effects) or `"none"`.
#' @param country_re Include `s(country, bs = "re")`.
#' @param age_smooth Enter `age` as a thin-plate smooth.
#' @param age Name of the age covariate.
#' @param factors Covariates entered with `as.factor()`.
#' @param xt mgcv `xt` for the MRF smoother: an `spc_adjacency` object
#'   (e.g. from [mplpms_adjacency()]), a list with element `nb`, `polys` or
#'   `penalty`, or `NULL` (then `region_smooth = "mrf"` uses
#'   [mplpms_adjacency()] of the WAEMU layer).
#' @return An object of class `mplpms_formula`: a list of five formulas
#'   (`mu1`, `mu2`, `sigma1`, `sigma2`, `theta`) whose environment holds
#'   `xt`, with attribute `settings`.
#' @seealso [mplpms()]
#' @export
#' @examples
#' f <- mplpms_formula()
#' f
#' # a reduced specification for a generic bloc profile
#' p <- as_profile(waemu_synthetic)
#' mplpms_formula(p, mean_covariates = c("year", "milieu", "hhsize"),
#'                disp_covariates = "year", region_smooth = "re")
mplpms_formula <- function(profile = NULL,
                           mean_covariates = .mplpms_mean_default,
                           disp_covariates = .mplpms_disp_default,
                           dep_covariates = disp_covariates,
                           response = c("food", "nonfood"),
                           region = "region_id", country = "country",
                           region_smooth = c("mrf", "re", "none"),
                           country_re = TRUE, age_smooth = TRUE,
                           age = "hage", factors = c("year", "wave"),
                           xt = NULL) {
  region_smooth <- match.arg(region_smooth)
  stopifnot(length(response) == 2)
  dropped <- character()
  keep <- function(v) {
    if (is.null(profile) || !length(v)) return(v)
    ok <- vapply(v, function(z) {
      if (grepl("(", z, fixed = TRUE)) {
        vars <- all.vars(str2lang(z))
        return(all(vars %in% names(profile)))
      }
      if (!z %in% names(profile)) return(FALSE)
      x <- profile[[z]]
      length(unique(x[!is.na(x)])) > 1
    }, logical(1))
    dropped <<- unique(c(dropped, v[!ok]))
    v[ok]
  }
  mean_covariates <- keep(mean_covariates)
  disp_covariates <- keep(disp_covariates)
  dep_covariates <- keep(dep_covariates)
  if (!is.null(profile)) {
    miss <- setdiff(response, names(profile))
    if (length(miss)) stop("Response column(s) not found: ",
                           paste(miss, collapse = ", "), call. = FALSE)
    if (country_re && (!country %in% names(profile) ||
                       length(unique(profile[[country]])) < 2)) {
      country_re <- FALSE
      dropped <- c(dropped, paste0("s(", country, ")"))
    }
    if (region_smooth != "none" && !region %in% names(profile))
      stop("Region column '", region, "' not found.", call. = FALSE)
  }
  if (length(dropped))
    message("mplpms_formula(): dropped ", paste(dropped, collapse = ", "),
            " (absent from the profile or constant).")
  if (region_smooth == "mrf") {
    if (is.null(xt)) xt <- .mplpms_default_adjacency(profile, region)
    xt <- .as_xt(xt)
  } else xt <- NULL

  term <- function(v) {
    if (grepl("(", v, fixed = TRUE)) return(v)
    if (v %in% factors) return(paste0("as.factor(", v, ")"))
    if (age_smooth && v == age) return(paste0("s(", v, ")"))
    v
  }
  re <- c(if (country_re) paste0("s(", country, ", bs = \"re\")"),
          switch(region_smooth,
                 mrf = paste0("s(", region, ", bs = \"mrf\", xt = xt)"),
                 re = paste0("s(", region, ", bs = \"re\")"),
                 none = NULL))
  # shared terms first, then the random effects, then the rest (the order
  # of the published formulas)
  build <- function(covs, lhs) {
    lead <- covs[covs %in% disp_covariates]
    rest <- covs[!covs %in% disp_covariates]
    rhs <- c(vapply(lead, term, ""), re, vapply(rest, term, ""))
    if (!length(rhs)) rhs <- "1"
    paste(lhs, "~", paste(rhs, collapse = " + "))
  }
  env <- new.env(parent = if (requireNamespace("mgcv", quietly = TRUE))
    asNamespace("mgcv") else baseenv())
  assign("xt", xt, envir = env)
  txt <- c(mu1 = build(mean_covariates, response[1]),
           mu2 = build(mean_covariates, response[2]),
           sigma1 = build(disp_covariates, ""),
           sigma2 = build(disp_covariates, ""),
           theta = build(dep_covariates, ""))
  fl <- lapply(txt, function(s) {
    f <- stats::as.formula(s, env = env)
    f
  })
  structure(fl, class = "mplpms_formula",
            settings = list(mean_covariates = mean_covariates,
                            disp_covariates = disp_covariates,
                            dep_covariates = dep_covariates,
                            response = response, region = region,
                            country = country, region_smooth = region_smooth,
                            country_re = country_re, age_smooth = age_smooth,
                            age = age, factors = factors, dropped = dropped))
}

#' @export
print.mplpms_formula <- function(x, ...) {
  s <- attr(x, "settings")
  xt <- environment(x[[1]])$xt
  .catw("<mplpms_formula> ", if (length(x) == 5) "five equations" else
          .nn(length(x), "equation"),
        "; region smoother '", s$region_smooth, "'",
        if (!is.null(xt)) paste0(" (xt: ", names(xt)[1], " for ",
                                 .nn(length(.xt_names(xt)), "region"), ")"),
        "\n")
  for (nm in names(x))
    cat(paste0(.wrap_line(paste0(sprintf("  %-7s", nm),
                                 paste(deparse(x[[nm]], width.cutoff = 500L),
                                       collapse = " ")),
                          extra = 7L), "\n"), sep = "")
  invisible(x)
}

# GJRM rebuilds the scale and dependence formulas with
# as.formula(paste(...)), which drops their environment and deparses their
# terms, so neither `xt = xt` nor an inline list survives. The neighbour
# structure is therefore registered here and the s() terms call a getter,
# `RegionSPC:::.mplpms_get_xt(key)`, which mgcv evaluates wherever the
# formula ends up. The key is a fingerprint of the structure itself, so
# (i) two fits with different graphs in one session use different keys and
# can run in any order or nested (the registry is only ever added to, and an
# entry never changes); (ii) refitting with the same graph reuses one entry,
# so the registry does not grow; (iii) the key does not depend on the
# process, so worker processes (parallel, future, mirai) that register the
# same graph use the same key. The getter is only called while gjrm() builds
# the model: a fitted object never needs it again (prediction, summaries and
# the extractors use the stored smooth objects), so fits saved with saveRDS()
# work in a new session.
.mplpms_registry <- new.env(parent = emptyenv())

.mplpms_get_xt <- function(key) {
  xt <- .mplpms_registry[[key]]
  if (is.null(xt))
    stop("Neighbour structure '", key, "' is not registered in this ",
         "session; refit with mplpms().", call. = FALSE)
  xt
}

.register_xt <- function(xt) {
  key <- paste0("xt_", .hash_object(xt, 16L))
  if (is.null(.mplpms_registry[[key]]))
    assign(key, xt, envir = .mplpms_registry)
  key
}

# replace the symbol `xt` of s(..., xt = xt) terms by a getter call
.inline_xt <- function(e, key) {
  if (!is.call(e)) return(e)
  if (identical(e[[1]], as.name("s")) && "xt" %in% names(e) &&
      identical(e[["xt"]], as.name("xt"))) {
    e[["xt"]] <- as.call(list(call(":::", as.name("RegionSPC"),
                                   as.name(".mplpms_get_xt")), key))
    return(e)
  }
  for (i in seq_along(e)[-1]) {
    if (is.call(e[[i]])) e[[i]] <- .inline_xt(e[[i]], key)
  }
  e
}

# Build the model data from a profile ---------------------------------------

.mplpms_occup3 <- function(x) {
  k <- suppressWarnings(as.numeric(as.character(x)))
  out <- rep(NA_character_, length(k))
  out[k == 1] <- "Occupied"
  out[k %in% 2:4] <- "Unemployed"
  out[k == 5] <- "Inactive"
  out
}

.mplpms_recode <- function(d, recode) {
  if (recode == "none") return(d)
  if (recode == "legacy") {
    d <- recode_legacy(d, factors = TRUE)
  } else {
    d <- recode_ehcvm(d, legacy_names = TRUE, warn = TRUE)
    # religion code 6 is not in the dictionary; it joins "Others"
    if (is.factor(d$hreligion2) && "Other" %in% levels(d$hreligion2)) {
      lv <- levels(d$hreligion2)
      lv[lv == "Other"] <- "Others"
      levels(d$hreligion2) <- lv
    }
    if ("hactiv7j" %in% names(d))
      d$hOccupStat7D3 <- factor(.mplpms_occup3(d$hactiv7j),
                                levels = c("Inactive", "Occupied",
                                           "Unemployed"))
    for (nm in intersect(names(.legacy_ref), names(d))) {
      if (!is.factor(d[[nm]])) next
      d[[nm]] <- droplevels(d[[nm]])
      if (.legacy_ref[[nm]] %in% levels(d[[nm]]))
        d[[nm]] <- stats::relevel(d[[nm]], ref = .legacy_ref[[nm]])
    }
  }
  d
}

.mplpms_recode_profile <- function(profile, recode) {
  d <- as.data.frame(profile, stringsAsFactors = FALSE)
  class(d) <- "data.frame"
  raw <- c("hdiploma", "hmstat", "heduc", "hbranch")
  if (recode == "auto") recode <- if (any(raw %in% names(d))) "ehcvm" else "none"
  if (!"Residency" %in% names(d) && "milieu" %in% names(d) &&
      recode == "none")
    d$Residency <- ifelse(as.numeric(d$milieu) == 1, "Urban", "Rural")
  list(data = .mplpms_recode(d, recode), recode = recode)
}

.mplpms_data <- function(profile, formula, weights, recode, region, country,
                         region_levels) {
  rec <- .mplpms_recode_profile(profile, recode)
  d <- rec$data
  recode <- rec$recode
  vars <- unique(unlist(lapply(formula, all.vars)))
  vars <- setdiff(vars, "xt")
  miss <- setdiff(vars, names(d))
  if (length(miss)) stop("Variable(s) of the formulas not in the profile: ",
                         paste(miss, collapse = ", "), call. = FALSE)
  keep_extra <- intersect(c("region", "region_id", "country", "year",
                            "weight", "food", "nonfood", "hhsize",
                            "poverty_line"), names(d))
  m <- d[, unique(c(vars, keep_extra)), drop = FALSE]
  for (v in vars) if (is.character(m[[v]])) m[[v]] <- factor(m[[v]])
  if (region %in% vars) {
    r <- as.character(m[[region]])
    lev <- region_levels %||% sort(unique(r))
    bad <- setdiff(unique(r), lev)
    if (length(bad))
      stop("Region(s) without an entry in the neighbour list: ",
           paste(utils::head(bad, 10), collapse = ", "),
           ". The names of the neighbour list must be the values of '",
           region, "'.", call. = FALSE)
    m[[region]] <- factor(r, levels = lev)
  }
  if (country %in% vars) m[[country]] <- factor(m[[country]])
  resp <- attr(formula, "settings")$response %||% c("food", "nonfood")
  # complete cases of the model variables and, when used, of the weight
  wv <- if (weights != "none" && "weight" %in% names(m)) "weight"
  cc <- stats::complete.cases(m[, c(vars, wv), drop = FALSE])
  if (!all(cc)) {
    message("mplpms(): ", sum(!cc), " household(s) with missing values ",
            "dropped.")
    m <- m[cc, , drop = FALSE]
  }
  for (y in resp) if (any(!is.finite(m[[y]]) | m[[y]] <= 0))
    stop("Response '", y, "' must be positive and finite for log-normal ",
         "and other positive margins.", call. = FALSE)
  w0 <- if ("weight" %in% names(m)) m$weight else rep(1, nrow(m))
  if (weights != "none" && any(!is.finite(w0) | w0 <= 0))
    stop("Weights must be positive and finite.", call. = FALSE)
  m$.mplpms_w <- switch(weights, raw = w0, normalised = w0 / mean(w0),
                        none = rep(1, nrow(m)))
  m$.mplpms_wsurvey <- w0
  rownames(m) <- NULL
  list(data = m, recode = recode)
}

#' Fit the MPLPMS (bivariate copula regression)
#'
#' Fits the Phase II monitoring model: a bivariate copula regression of
#' household food and non-food consumption, with five equations (see
#' [mplpms_formula()]) estimated by penalised maximum likelihood with
#' `GJRM::gjrm(model = "B", uni.fit = TRUE, gc.l = TRUE)`.
#'
#' Corrected defaults (see the errata of the companion article):
#' * **weights** are normalised to mean 1 (`"normalised"`). The published
#'   fit used the raw expansion weights (mean about 375) as frequency
#'   weights, which inflates the effective sample size about 375-fold, the
#'   AIC and BIC by the same factor, and shrinks the standard errors about
#'   19-fold (audit finding A6). Point estimates are identical under both
#'   choices up to optimiser tolerance; only inference changes.
#' * **recodes** use the EHCVM dictionary ([recode_ehcvm()]); the legacy
#'   recodes swap the CEPE and BAC labels of `hdiploma2` (finding A7).
#'   The corrected `hOccupStat7D3` is built from `hactiv7j` by code.
#' * **adjacency** is queen contiguity of the bundled open-licence layer,
#'   with any island linked to its nearest region ([mplpms_adjacency()];
#'   the WAEMU layer has none); the legacy polygon list gives a scrambled
#'   graph (finding A9).
#'
#' `legacy = TRUE` restores the published choices: raw weights, the legacy
#' recodes ([recode_legacy()]) and the neighbour graph of the legacy
#' `WAEMU.polys` list (built into the package), and so reproduces Table 7.
#'
#' `multistart > 1` refits with different initial trust-region radii
#' (`rinit` = 1, 0.1, 10, 0.01, 100, ...) and keeps the regular fit with the
#' highest penalised log-likelihood.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object (or a data
#'   frame) with the responses and covariates.
#' @param formula An [mplpms_formula()] object or a list of five formulas;
#'   by default `mplpms_formula(profile, xt = adjacency)`.
#' @param copula Copula family (GJRM code): `"N"`, `"C0"`, `"C90"`,
#'   `"C180"`, `"C270"`, `"J0"`, `"G0"`, `"F"`, `"AMH"`, `"FGM"`, `"T"`,
#'   `"PL"`, `"HO"`, ...
#' @param margins Two marginal distributions (GJRM codes), e.g.
#'   `c("LN", "LN")`, `c("DAGUM", "DAGUM")`, `c("GA", "WEI")`.
#' @param weights `"normalised"` (default), `"raw"` or `"none"`.
#' @param adjacency Neighbour structure for the MRF smoother: an
#'   `spc_adjacency` object, an mgcv `xt` list, a polygon list or a named
#'   neighbour list. Default: [mplpms_adjacency()] (queen, islands linked),
#'   or the legacy graph when `legacy = TRUE`. Ignored when `formula` is
#'   given.
#' @param legacy Reproduce the published model (see Details).
#' @param recode `"auto"` (EHCVM dictionary recodes when raw codes are
#'   present; legacy recodes when `legacy = TRUE`), `"ehcvm"`, `"legacy"` or
#'   `"none"` (use the covariates as they are).
#' @param region,country Region and country columns.
#' @param multistart Number of starts (see Details).
#' @param ... Further arguments for `GJRM::gjrm()` (e.g. `iterlimsp`).
#' @return An object of class `mplpms`: a list with `fit` (the `gjrm`
#'   object), `formula`, `frame` (region, country, year, survey weight,
#'   responses and poverty line of each household used), `data` (the model
#'   data passed to `gjrm()`), `settings`,
#'   `regularity` ([is_regular()]), `call` and `time` (minutes).
#' @seealso [mplpms_formula()], [mplpms_compare()], [mplpms_regional()],
#'   [mplpms_probs()], [is_regular()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 1500, n_regions = 9)
#'   f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   fit <- mplpms(sim$data, formula = f)
#'   fit
#'   AIC(fit)
#' }
#' }
mplpms <- function(profile, formula = NULL, copula = "N",
                   margins = c("LN", "LN"),
                   weights = c("normalised", "raw", "none"),
                   adjacency = NULL, legacy = FALSE,
                   recode = c("auto", "ehcvm", "legacy", "none"),
                   region = "region_id", country = "country",
                   multistart = 1, ...) {
  .need_gjrm()
  cl <- match.call()
  weights <- if (legacy && missing(weights)) "raw" else match.arg(weights)
  if (weights == "raw" && !legacy)
    warning("weights = \"raw\" uses the expansion weights as frequency ",
            "weights: the likelihood then counts every household about ",
            "mean(weight) times, which inflates the AIC and BIC and shrinks ",
            "the standard errors (audit finding A6). Use it only to ",
            "reproduce the published fit (legacy = TRUE).", call. = FALSE)
  recode <- if (legacy && missing(recode)) "legacy" else match.arg(recode)
  su <- .mplpms_setup(profile, formula, weights, recode, adjacency, legacy,
                      region, country)
  m <- su$data
  fl <- su$fl
  xt <- su$xt
  formula <- su$formula
  region <- su$region
  country <- su$country
  starts <- c(1, 0.1, 10, 0.01, 100, 0.5, 5)
  starts <- rep_len(starts, max(1L, as.integer(multistart)))
  t0 <- proc.time()[["elapsed"]]
  best <- NULL
  tries <- list()
  for (r in seq_along(starts)) {
    args <- list(formula = fl, data = m,
                 weights = as.name(".mplpms_w"), copula = copula,
                 margins = margins, model = "B", gc.l = TRUE,
                 uni.fit = TRUE, ...)
    if (length(starts) > 1) args$rinit <- starts[r]
    f <- tryCatch(eval(as.call(c(list(quote(GJRM::gjrm)), args))),
                  error = function(e) e)
    if (inherits(f, "error")) {
      tries[[r]] <- data.frame(start = r, rinit = starts[r],
                               logLik = NA_real_, regular = FALSE,
                               error = conditionMessage(f))
      next
    }
    reg <- is_regular(f)
    ll <- as.numeric(stats::logLik(f))
    tries[[r]] <- data.frame(start = r, rinit = starts[r], logLik = ll,
                             regular = reg$regular, error = NA_character_)
    better <- is.null(best) ||
      (reg$regular && !best$reg$regular) ||
      (reg$regular == best$reg$regular && ll > best$ll)
    if (better) best <- list(fit = f, reg = reg, ll = ll)
  }
  tries <- do.call(rbind, tries)
  if (is.null(best))
    stop("GJRM::gjrm() failed: ", tries$error[1], call. = FALSE)
  el <- (proc.time()[["elapsed"]] - t0) / 60
  frame_cols <- intersect(c(region, country, "region", "year", "food",
                            "nonfood", "hhsize", "poverty_line"), names(m))
  frame <- m[, frame_cols, drop = FALSE]
  frame$weight <- m$.mplpms_wsurvey
  frame$w_fit <- m$.mplpms_w
  out <- list(fit = best$fit, formula = formula, frame = frame, data = m,
              settings = list(copula = copula, margins = margins,
                              weights = weights, legacy = legacy,
                              recode = su$recode, region = region,
                              country = country,
                              adjacency = if (!is.null(xt)) names(xt)[1],
                              n = nrow(m), weight_mean = mean(frame$weight),
                              multistart = length(starts), starts = tries),
              regularity = best$reg, call = cl, time = el)
  class(out) <- "mplpms"
  out
}

# everything mplpms() does before calling gjrm()
.mplpms_setup <- function(profile, formula, weights, recode, adjacency,
                          legacy, region, country) {
  # recode first, so that the default formula sees the recoded covariates
  rec <- .mplpms_recode_profile(profile, recode)
  if (is.null(formula)) {
    if (is.null(adjacency))
      adjacency <- if (legacy) list(nb = .waemu_legacy_nb) else
        .mplpms_default_adjacency(rec$data, region)
    formula <- mplpms_formula(rec$data, xt = adjacency, region = region,
                              country = country)
  }
  if (!inherits(formula, "mplpms_formula")) {
    if (!is.list(formula) || length(formula) < 3)
      stop("'formula' must be an mplpms_formula object or a list of ",
           "formulas.", call. = FALSE)
    attr(formula, "settings") <- list(
      response = vapply(formula[1:2], function(f) all.vars(f[[2]])[1], ""),
      region = region, country = country)
  }
  st <- attr(formula, "settings")
  region <- st$region %||% region
  country <- st$country %||% country
  xt <- environment(formula[[1]])$xt
  prep <- .mplpms_data(rec$data, formula, weights, "none", region, country,
                       region_levels = .xt_names(xt))
  m <- prep$data
  prep$recode <- rec$recode
  fl <- unname(unclass(formula))
  attr(fl, "settings") <- NULL
  # GJRM rebuilds some formulas outside their environment (see .inline_xt)
  if (!is.null(xt)) {
    key <- .register_xt(xt)
    fl <- lapply(fl, .inline_xt, key = key)
  }
  list(data = m, fl = fl, xt = xt, formula = formula, region = region,
       country = country, recode = prep$recode, weights = weights)
}

#' Regularity checks of a fitted copula regression
#'
#' Checks the three conditions under which the MPLPMS estimates can be
#' trusted: the observed information (Hessian of the penalised
#' log-likelihood) is positive definite, the largest absolute gradient
#' component is small, and the dependence of the households is away from
#' the boundary of what the copula family can represent.
#'
#' The boundary is judged on the scale of Kendall's tau, where every family
#' has a fixed range: \eqn{(-1, 1)} for the Gaussian, t, Frank and Plackett
#' copulas, \eqn{(0, 1)} for Clayton, Joe, Gumbel, Galambos and Hougaard
#' and their survival versions (\eqn{(-1, 0)} for their 90 and 270 degree
#' rotations), \eqn{[(5 - 8 \log 2)/3, 1/3]}{[(5 - 8 log 2)/3, 1/3]} for
#' Ali-Mikhail-Haq and \eqn{[-2/9, 2/9]} for Farlie-Gumbel-Morgenstern. A
#' household is on the boundary when its tau lies within `boundary_tol` of
#' an end of that range: a dependence the family cannot reach (e.g. AMH or
#' FGM for strongly dependent data), the independence edge of a one-sided
#' family, or the numerical caps that GJRM puts on the linear predictor of
#' theta (which map to tau within about 1e-3 of the ends). A household also
#' counts as on the boundary when its theta reaches the value at which
#' `GJRM::theta2tau()` truncates it (Clayton 28, Joe 30, Gumbel 17, Frank
#' 35, Galambos 45). Moderate dependence is never flagged, whatever the
#' scale of theta (e.g. a Clayton theta of 0.2, tau = 0.09).
#'
#' @param fit An `mplpms` or `gjrm` object.
#' @param grad_tol Tolerance for the largest absolute gradient component.
#' @param boundary_tol Distance, on the Kendall's tau scale, to an end of
#'   the family's tau range below which a household counts as on the
#'   boundary.
#' @param max_boundary_share Largest share of households allowed on the
#'   boundary.
#' @return A list of class `mplpms_regular`: `regular` (all checks pass),
#'   `pd`, `eigen_min`, `eigen_max`, `max_grad`, `grad_ok`, `theta_range`,
#'   `tau_range`, `tau_bounds`, `boundary_share`, `boundary_ok`,
#'   `converged`.
#' @seealso [mplpms()], [mplpms_compare()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
#'   f <- mplpms_formula(sim$data, mean_covariates = "x1",
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   fit <- mplpms(sim$data, formula = f)
#'   is_regular(fit)
#' }
#' }
is_regular <- function(fit, grad_tol = 0.1, boundary_tol = 0.01,
                       max_boundary_share = 0.01) {
  if (inherits(fit, "mplpms")) fit <- fit$fit
  H <- fit$fit$hessian
  ev <- tryCatch(eigen(H, symmetric = TRUE, only.values = TRUE)$values,
                 error = function(e) NA_real_)
  pd <- all(is.finite(ev)) && min(ev) > 0
  g <- max(abs(fit$fit$gradient))
  th <- as.numeric(fit$theta)
  tau <- tryCatch(.tau_of(fit, th), error = function(e) NULL)
  b <- .tau_bounds(fit$BivD)
  edge <- !is.finite(th) | abs(th) >= .theta_cap(fit$BivD)
  # tau unavailable for the family: only the theta checks apply
  if (!is.null(tau))
    edge <- edge | !is.finite(tau) | tau - b[1] <= boundary_tol |
      b[2] - tau <= boundary_tol else tau <- rep(NA_real_, length(th))
  share <- mean(edge)
  out <- list(pd = pd, eigen_min = min(ev), eigen_max = max(ev),
              max_grad = g, grad_ok = is.finite(g) && g < grad_tol,
              theta_range = range(th), tau_range = range(tau),
              tau_bounds = b, boundary_share = share,
              boundary_ok = share <= max_boundary_share,
              converged = isTRUE(fit$fit$converged))
  out$regular <- out$pd && out$grad_ok && out$boundary_ok
  class(out) <- "mplpms_regular"
  out
}

# |theta| beyond which GJRM::theta2tau() truncates theta (tau is then
# unreliable): Clayton 28, Joe 30, Gumbel 17, Frank 35, Galambos 45
.theta_cap <- function(BivD) {
  if (grepl("^C(0|90|180|270)$", BivD)) return(28)
  if (grepl("^J(0|90|180|270)$", BivD)) return(30)
  if (grepl("^G(0|90|180|270)$", BivD)) return(17)
  if (grepl("^GAL(0|90|180|270)$", BivD)) return(45)
  if (BivD %in% "F") return(35)
  Inf
}

# range of Kendall's tau of a copula family (GJRM code)
.tau_bounds <- function(BivD) {
  if (BivD %in% "AMH") return(c((5 - 8 * log(2)) / 3, 1 / 3))
  if (BivD %in% "FGM") return(c(-2 / 9, 2 / 9))
  if (grepl("^(C|J|G|GAL)(0|180)$", BivD) || BivD %in% "HO")
    return(c(0, 1))
  if (grepl("^(C|J|G|GAL)(90|270)$", BivD)) return(c(-1, 0))
  c(-1, 1)
}

#' @export
print.mplpms_regular <- function(x, ...) {
  .catw("<regularity> ", if (x$regular) "regular" else "NOT regular", "\n",
        "  Hessian positive definite: ", x$pd, " (eigenvalues ",
        signif(x$eigen_min, 3), " to ", signif(x$eigen_max, 3), ")\n",
        "  max |gradient|: ", signif(x$max_grad, 3), "\n",
        "  theta range: ", paste(signif(x$theta_range, 4), collapse = " to "),
        "; tau range: ", paste(signif(x$tau_range %||% NA, 4),
                               collapse = " to "), "\n",
        "  share of households at the boundary: ",
        signif(x$boundary_share, 3), "\n")
  invisible(x)
}

#' @export
print.mplpms <- function(x, ...) {
  s <- x$settings
  f <- x$fit
  .catw("<mplpms> ", s$copula, " copula, margins ",
        paste(s$margins, collapse = "/"), "; n = ",
        format(s$n, big.mark = ","), "; weights ", s$weights,
        if (s$legacy) " (legacy mode)", "\n")
  .catw("  recodes: ", s$recode, "  adjacency xt: ",
        s$adjacency %||% "none", "\n")
  cat("  AIC ", format(stats::AIC(x), big.mark = ",", nsmall = 1),
      "  BIC ", format(stats::BIC(x), big.mark = ",", nsmall = 1), "\n",
      sep = "")
  cat("  sigma1 ", signif(f$sigma1.a, 4), "  sigma2 ",
      signif(f$sigma2.a, 4), "  theta ", signif(f$theta.a, 4),
      "  tau ", signif(.tau_mean(f), 4), "\n", sep = "")
  cat("  ", if (x$regularity$regular) "regular fit" else
    "fit NOT regular (see $regularity)", "; ", round(x$time, 2),
      " min\n", sep = "")
  invisible(x)
}

#' @export
summary.mplpms <- function(object, n.sim = 100, prob.lev = 0.05, ...) {
  .need_gjrm()
  s <- summary(object$fit, n.sim = n.sim, prob.lev = prob.lev, ...)
  out <- list(gjrm = s, settings = object$settings,
              regularity = object$regularity,
              table = mplpms_table(list(object))[1, ])
  class(out) <- "summary.mplpms"
  out
}

#' @export
print.summary.mplpms <- function(x, ...) {
  print(x$gjrm)
  cat("\n")
  print(x$regularity)
  invisible(x)
}

#' @exportS3Method stats::logLik
logLik.mplpms <- function(object, ...) {
  .need_gjrm()
  stats::logLik(object$fit)
}

#' @exportS3Method stats::nobs
nobs.mplpms <- function(object, ...) object$settings$n

#' @exportS3Method stats::AIC
AIC.mplpms <- function(object, ..., k = 2) {
  ll <- stats::logLik(object)
  -2 * as.numeric(ll) + k * attr(ll, "df")
}

#' @exportS3Method stats::BIC
BIC.mplpms <- function(object, ...) {
  ll <- stats::logLik(object)
  -2 * as.numeric(ll) + log(attr(ll, "nobs")) * attr(ll, "df")
}

#' @exportS3Method stats::coef
coef.mplpms <- function(object, ...) object$fit$coefficients

#' @exportS3Method stats::vcov
vcov.mplpms <- function(object, ...) object$fit$Vb

# mean Kendall's tau over households
.tau_mean <- function(f) mean(.tau_of(f, as.numeric(f$theta)))

# Kendall's tau of theta values, computed once per distinct value
.tau_of <- function(f, theta) {
  u <- unique(theta)
  tu <- GJRM::theta2tau(f$BivD, f$VC$nCa, u, tau.res = TRUE)$tau
  tu <- as.numeric(tu)
  if (length(tu) == 1 && length(u) > 1) tu <- rep(tu, length(u))
  tu[match(theta, u)]
}
