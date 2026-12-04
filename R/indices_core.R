# Native, vectorised, weighted inequality and poverty indices ----------------
#
# Every index is computed for all groups at once from data sorted by group.
# Weighted estimators follow the convey package (Biewen and Jenkins 2006 for
# Atkinson and generalised entropy), except the Gini, which uses the
# Langel and Tille (2013) form sum((2 R_i - w_i) w_i x_i) / (N T) - 1: it is
# invariant to the scale of the weights and is 0 for equal incomes, whereas
# convey::svygini() uses 2 R_i - 1, which adds about 1/n when weights are
# large (audit of P2). With unit weights both equal the ineq package formulas
# used by the legacy analysis. Linearised influence functions
# (d estimate / d w_i, the convention of convey) are returned when
# requested, for design-based standard errors.

.all_indices <- c("gini", "atkinson", "ge0", "ge1", "ge2", "watts", "sen",
                  "sst", "fgt0", "fgt1", "fgt2")
.poverty_indices <- c("watts", "sen", "sst", "fgt0", "fgt1", "fgt2",
                      "foster0")

.gsum <- function(v, gi, G) {
  s <- rowsum(v, gi, reorder = TRUE)
  out <- numeric(G)
  out[as.integer(rownames(s))] <- s[, 1]
  out
}

# weighted Gini of v within groups gi (1..G); returns estimates and, if
# lin = TRUE, the influence function in the original order of v.
.gini_grp <- function(v, w, gi, G, lin = FALSE) {
  o <- order(gi, v)
  vs <- v[o]; ws <- w[o]; gs <- gi[o]
  r <- stats::ave(ws, gs, FUN = cumsum)
  N <- .gsum(ws, gs, G)
  Tt <- .gsum(vs * ws, gs, G)
  T1 <- .gsum(r * vs * ws, gs, G)
  Q <- .gsum(ws * ws * vs, gs, G)
  est <- (2 * T1 - Q) / (Tt * N) - 1
  est[N <= 0] <- NA_real_
  est[N > 0 & Tt == 0] <- 0
  out <- list(est = est)
  if (lin) {
    Gc <- stats::ave(vs * ws, gs, FUN = cumsum)
    T1lin <- Tt[gs] - Gc + vs * ws + r * vs
    a <- 2 / (Tt * N); b <- -(2 * T1 - Q) / (Tt^2 * N)
    cc <- -(2 * T1 - Q) / (Tt * N^2)
    l <- a[gs] * (T1lin - ws * vs) + b[gs] * vs + cc[gs]
    l[!is.finite(l)] <- 0
    lo <- numeric(length(v)); lo[o] <- l
    out$lin <- lo
  }
  out
}

# Core engine. x: welfare (> 0); z: poverty line per observation; w: weights;
# gi: integer group 1..G. Returns list(est = G x K matrix, lin = list of
# n x G-sparse influence vectors per index (as n-vectors, each obs belongs
# to one group)).
.idx_engine <- function(x, z, w, gi, G, indices, epsilon = 0.5, lin = FALSE) {
  n <- length(x)
  N <- .gsum(w, gi, G)
  Y <- .gsum(w * x, gi, G)
  mu <- Y / N
  r <- x / z
  poor <- r < 1
  gap <- ifelse(poor, 1 - r, 0)
  est <- matrix(NA_real_, G, length(indices), dimnames = list(NULL, indices))
  L <- if (lin) list() else NULL
  for (id in indices) {
    if (id == "gini") {
      g <- .gini_grp(x, w, gi, G, lin)
      est[, id] <- g$est
      if (lin) L[[id]] <- g$lin
    } else if (id == "atkinson") {
      e <- epsilon
      U0 <- N; U1 <- Y
      if (e == 1) {
        T0 <- .gsum(w * log(x), gi, G)
        A <- 1 - (U0 / U1) * exp(T0 / U0)
        est[, id] <- A
        if (lin) L[[id]] <- ((A - 1) * (1 - T0 / U0) / U0)[gi] +
          x * ((1 - A) / U1)[gi] + log(x) * ((A - 1) / U0)[gi]
      } else {
        Ue <- .gsum(w * x^(1 - e), gi, G)
        af <- e / (1 - e); bf <- 1 / (1 - e)
        est[, id] <- 1 - (Ue / N)^bf / mu
        if (lin) L[[id]] <- (af * Ue^bf / (U1 * U0^bf))[gi] +
          x * (Ue^bf / (U0^af * U1^2))[gi] -
          bf * x^(1 - e) * (Ue^af / (U0^af * U1))[gi]
      }
    } else if (id %in% c("ge0", "ge1", "ge2")) {
      a <- as.numeric(substring(id, 3))
      u <- x / mu[gi]
      sc <- if (a == 0) -log(u) else if (a == 1) u * log(u) else
        (u^a - 1) / (a^2 - a)
      ge <- .gsum(w * sc, gi, G) / N
      est[, id] <- ge
      if (lin) {
        pY <- if (a == 0) 1 / mu else if (a == 1) -(1 / mu) * (ge + 1) else
          -(1 / (mu * (a - 1))) * ((a^2 - a) * ge + 1)
        L[[id]] <- (sc - ge[gi]) / N[gi] + pY[gi] * (x - mu[gi]) / N[gi]
      }
    } else if (id %in% c("fgt0", "fgt1", "fgt2", "watts", "foster0")) {
      h <- switch(id,
        fgt0 = as.numeric(poor),
        fgt1 = gap,
        fgt2 = gap^2,
        watts = ifelse(poor, -log(r), 0),
        foster0 = ifelse(poor, ((z - x) / z)^(-1), 0))
      p <- .gsum(w * h, gi, G) / N
      est[, id] <- p
      if (lin) L[[id]] <- (h - p[gi]) / N[gi]
    } else if (id == "sen") {
      pw <- w * poor
      Np <- .gsum(pw, gi, G)
      H <- Np / N
      I <- .gsum(pw * gap, gi, G) / Np
      gp <- .gini_grp(r[poor], w[poor], gi[poor], G, lin)
      Gp <- gp$est
      Gp[is.na(Gp)] <- 0
      s <- H * (I + (1 - I) * Gp)
      s[Np == 0] <- 0
      est[, id] <- s
      if (lin) {
        I0 <- I; I0[Np == 0] <- 0
        dH <- (poor - H[gi]) / N[gi]
        dI <- ifelse(poor, (gap - I0[gi]) / Np[gi], 0)
        dG <- numeric(n); dG[poor] <- gp$lin
        l <- dH * (I0 + (1 - I0) * Gp)[gi] + (H * (1 - Gp))[gi] * dI +
          (H * (1 - I0))[gi] * dG
        l[(Np == 0)[gi]] <- 0
        L[[id]] <- l
      }
    } else if (id == "sst") {
      F1 <- .gsum(w * gap, gi, G) / N
      gg <- .gini_grp(gap, w, gi, G, lin)
      Gg <- gg$est
      Gg[is.na(Gg) | F1 == 0] <- 0
      est[, id] <- F1 * (1 + Gg)
      if (lin) {
        dF <- (gap - F1[gi]) / N[gi]
        L[[id]] <- dF * (1 + Gg)[gi] + F1[gi] * gg$lin
      }
    } else stop("Unknown index '", id, "'.", call. = FALSE)
  }
  list(est = est, lin = L, N = N, n = tabulate(gi, G))
}

.single <- function(x, w, z, id, epsilon = 0.5) {
  if (is.null(w)) w <- rep(1, length(x))
  if (is.null(z)) z <- rep(1, length(x))
  z <- rep_len(z, length(x))
  ok <- !(is.na(x) | is.na(w) | is.na(z))
  x <- x[ok]; w <- w[ok]; z <- z[ok]
  if (!length(x)) return(NA_real_)
  if (id %in% c("atkinson", "ge0", "ge1", "ge2", "watts") && any(x <= 0))
    stop("The ", id, " index needs strictly positive welfare.", call. = FALSE)
  unname(.idx_engine(x, z, w, rep(1L, length(x)), 1L, id, epsilon)$est[1, 1])
}

#' Native weighted inequality and poverty indices
#'
#' Weighted, vectorised implementations of the Phase I indices for one
#' distribution. With `w = NULL` (unit weights) they reproduce the formulas
#' of the `ineq` package used by the legacy analysis (`Gini(corr = FALSE)`,
#' `Atkinson()`, `Watts()`, `Sen()`); with weights they follow `convey`,
#' except for the Gini (see below).
#'
#' * `gini_index()`: Gini, \eqn{\sum_i (2R_i - w_i) w_i x_i / (N T) - 1} with
#'   \eqn{R_i} the cumulated weight up to \eqn{i} in ascending order, \eqn{N}
#'   the total weight and \eqn{T} the weighted total (Langel and Tillé
#'   2013). It equals the mean-difference Gini of the weighted distribution,
#'   is 0 when all incomes are equal and does not depend on the scale of the
#'   weights. `convey::svygini()` uses \eqn{2R_i - 1} instead of
#'   \eqn{2R_i - w_i}; with large weights (e.g. household weight times
#'   household size) that adds about \eqn{1/n} to the index, so the two
#'   differ by \eqn{\sum_i w_i (w_i - 1) x_i / (N T)}. With unit weights
#'   they coincide. The Gini among the poor (Sen) and of the poverty gaps
#'   (Sen-Shorrocks-Thon) use the same estimator.
#' * `atkinson_index()`: Atkinson with inequality aversion `epsilon`.
#' * `ge_index()`: generalised entropy GE(`alpha`); `alpha = 1` is the Theil
#'   index and `alpha = 0` the mean log deviation.
#' * `fgt_index()`: Foster-Greer-Thorbecke, standard labels: `alpha = 0`
#'   headcount ratio, `alpha = 1` poverty gap index, `alpha = 2` severity
#'   (squared gap).
#' * `watts_index()`: Watts, mean of \eqn{\log(z/x)} over the poor.
#' * `sen_index()`: Sen, \eqn{H (I + (1 - I) G_p)}, with \eqn{G_p} the Gini
#'   among the poor.
#' * `sst_index()`: Sen-Shorrocks-Thon, \eqn{FGT_1 (1 + G_g)}, with
#'   \eqn{G_g} the Gini of the poverty gap ratios over the whole population.
#'
#' A household is poor when \eqn{x < z} (strictly). `z` may be a vector (one
#' line per household, e.g. each country's own line); poverty measures are
#' then computed on \eqn{x/z}.
#'
#' @param x Welfare vector.
#' @param w Weights (`NULL` for unit weights).
#' @param epsilon Atkinson inequality aversion (default 0.5, as in the
#'   companion article).
#' @param alpha Generalised entropy or FGT parameter.
#' @param z Poverty line(s), recycled to the length of `x`.
#' @return A number.
#' @export
#' @examples
#' x <- c(50, 120, 180, 260, 400, 900)
#' w <- c(2, 1, 3, 1, 1, 2)
#' gini_index(x)
#' gini_index(x, w)
#' atkinson_index(x, w, epsilon = 0.5)
#' ge_index(x, w, alpha = 1)       # Theil
#' fgt_index(x, z = 200, w = w, alpha = 0)  # headcount ratio
#' fgt_index(x, z = 200, w = w, alpha = 1)  # poverty gap
#' fgt_index(x, z = 200, w = w, alpha = 2)  # severity
#' watts_index(x, z = 200, w = w)
#' sen_index(x, z = 200, w = w)
#' sst_index(x, z = 200, w = w)
gini_index <- function(x, w = NULL) .single(x, w, NULL, "gini")

#' @rdname gini_index
#' @export
atkinson_index <- function(x, w = NULL, epsilon = 0.5)
  .single(x, w, NULL, "atkinson", epsilon)

#' @rdname gini_index
#' @export
ge_index <- function(x, w = NULL, alpha = 1) {
  if (!alpha %in% c(0, 1, 2)) {
    if (is.null(w)) w <- rep(1, length(x))
    mu <- sum(w * x) / sum(w)
    return(sum(w * ((x / mu)^alpha - 1)) / sum(w) / (alpha^2 - alpha))
  }
  .single(x, w, NULL, paste0("ge", alpha))
}

#' @rdname gini_index
#' @export
fgt_index <- function(x, z, w = NULL, alpha = 0) {
  if (alpha %in% c(0, 1, 2)) return(.single(x, w, z, paste0("fgt", alpha)))
  if (is.null(w)) w <- rep(1, length(x))
  z <- rep_len(z, length(x))
  g <- ifelse(x < z, 1 - x / z, 0)
  sum(w * g^alpha * (x < z)) / sum(w)
}

#' @rdname gini_index
#' @export
watts_index <- function(x, z, w = NULL) .single(x, w, z, "watts")

#' @rdname gini_index
#' @export
sen_index <- function(x, z, w = NULL) .single(x, w, z, "sen")

#' @rdname gini_index
#' @export
sst_index <- function(x, z, w = NULL) .single(x, w, z, "sst")

#' Growth rate of an index between two profiles
#'
#' `type = "simple"` is \eqn{100 (I_2 - I_1) / I_1}, the formula stated in
#' Table 4 of the companion article (the default). `type = "midpoint"` is
#' \eqn{100 (I_2 - I_1) / ((I_1 + I_2) / 2)}, the formula the legacy code
#' actually used (audit finding A4). The midpoint rate is symmetric and
#' bounded in \eqn{[-200, 200]}; the simple rate is undefined when
#' \eqn{I_1 = 0}.
#'
#' @param x Index in the base period.
#' @param y Index in the comparison period.
#' @param type `"simple"` or `"midpoint"`.
#' @return Numeric vector of percentage changes.
#' @export
#' @examples
#' growth_rate(0.40, 0.36)
#' growth_rate(0.40, 0.36, "midpoint")
growth_rate <- function(x, y, type = c("simple", "midpoint")) {
  type <- match.arg(type)
  if (type == "simple") 100 * (y - x) / x else ((y - x) / ((y + x) / 2)) * 100
}
