#' Cross-national tests of regional index values
#'
#' Tests whether the regional values of an index (in one profile) or their
#' growth rates differ between countries: the national confirmation step of
#' Table 4 of the companion article, where a national S2 or S3 difference is
#' kept only if significant at 5%.
#'
#' * `"anova"`: one-way classical ANOVA, `stats::aov(value ~ country)`, as
#'   in the legacy script;
#' * `"tukey"`: Tukey honest significant differences, `stats::TukeyHSD()`;
#' * `"welch"`: Welch's heteroscedastic one-way test,
#'   `stats::oneway.test(var.equal = FALSE)`;
#' * `"games_howell"`: Games-Howell pairwise comparisons (native): for
#'   groups \eqn{i, j}, \eqn{t = (\bar y_j - \bar y_i)/\sqrt{s_i^2/n_i +
#'   s_j^2/n_j}}{t = (mean_j - mean_i)/sqrt(s_i^2/n_i + s_j^2/n_j)} with
#'   Welch-Satterthwaite degrees of freedom and p-values from the
#'   studentised range distribution, \eqn{P(Q > \sqrt 2 |t|)} for \eqn{k}
#'   groups.
#'
#' Pairs are labelled `"j-i"` with difference \eqn{\bar y_j - \bar y_i}, as
#' in `TukeyHSD()`.
#'
#' @param x An `spc_index_table` from [spc_indices()] grouped by country
#'   and region, an [spc_signals()] object, or a data frame with columns
#'   `by` and `index` (a column of values).
#' @param index Index name(s), e.g. `"gini"` (legacy: `"Gini"`).
#' @param by Grouping column; default `"country"`.
#' @param profile A year (e.g. `2021`) or `"change"` for the growth rates.
#'   Default `"change"`. Ignored when `x` is a plain data frame.
#' @param methods Any of `"anova"`, `"tukey"`, `"welch"`, `"games_howell"`.
#' @param conf.level Confidence level of the pairwise intervals.
#' @param alpha Significance level of the `significant` columns.
#' @return An object of class `spc_anova`: a list with data frames
#'   `anova` (`index`, `profile`, `df1`, `df2`, `F`, `p`), `welch` (the
#'   same), `tukey` and `games_howell` (`index`, `profile`, `pair`, `diff`,
#'   `lwr`, `upr`, `p_adj`; Games-Howell also `se`, `t`, `df`), each with a
#'   `significant` column; and `fits`, the `aov` fits by index.
#' @seealso [spc_signals()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, by = "region", indices = c("gini", "watts"))
#' spc_anova(tab, c("gini", "watts"), profile = 2021)
#' spc_anova(tab, "gini", profile = "change", methods = c("anova", "welch"))
spc_anova <- function(x, index, by = "country", profile = "change",
                      methods = c("anova", "tukey", "welch", "games_howell"),
                      conf.level = 0.95, alpha = 0.05) {
  methods <- match.arg(methods, several.ok = TRUE)
  res <- list(anova = NULL, tukey = NULL, welch = NULL, games_howell = NULL,
              fits = list())
  for (i in index) {
    d <- .anova_data(x, i, by, profile)
    prof <- if (is.data.frame(x) && !inherits(x, c("spc_index_table",
                                                     "spc_signals")))
      NA_character_ else as.character(profile)
    tag <- data.frame(index = i, profile = prof, stringsAsFactors = FALSE)
    if (any(c("anova", "tukey") %in% methods)) {
      fit <- stats::aov(y ~ g, data = d)
      res$fits[[i]] <- fit
      if ("anova" %in% methods) {
        tb <- summary(fit)[[1]]
        res$anova <- rbind(res$anova, cbind(tag, data.frame(
          df1 = tb[1, "Df"], df2 = tb[2, "Df"], F = tb[1, "F value"],
          p = tb[1, "Pr(>F)"])))
      }
      if ("tukey" %in% methods) {
        tk <- stats::TukeyHSD(fit, conf.level = conf.level)$g
        res$tukey <- rbind(res$tukey, cbind(tag, data.frame(
          pair = rownames(tk), diff = tk[, "diff"], lwr = tk[, "lwr"],
          upr = tk[, "upr"], p_adj = tk[, "p adj"], row.names = NULL,
          stringsAsFactors = FALSE)))
      }
    }
    if ("welch" %in% methods) {
      w <- stats::oneway.test(y ~ g, data = d, var.equal = FALSE)
      res$welch <- rbind(res$welch, cbind(tag, data.frame(
        df1 = unname(w$parameter[1]), df2 = unname(w$parameter[2]),
        F = unname(w$statistic), p = w$p.value)))
    }
    if ("games_howell" %in% methods)
      res$games_howell <- rbind(res$games_howell,
                                cbind(tag, games_howell(d$y, d$g, conf.level)))
  }
  for (k in c("anova", "welch")) if (!is.null(res[[k]]))
    res[[k]]$significant <- res[[k]]$p < alpha
  for (k in c("tukey", "games_howell")) if (!is.null(res[[k]]))
    res[[k]]$significant <- res[[k]]$p_adj < alpha
  res <- res[!vapply(res, is.null, logical(1))]
  structure(res, class = "spc_anova", alpha = alpha, by = by,
            conf.level = conf.level)
}

.anova_data <- function(x, i, by, profile) {
  if (inherits(x, "spc_signals")) {
    d <- as.data.frame(x)
    d <- d[d$index == i, , drop = FALSE]
    if (!nrow(d)) stop("Index '", i, "' not in 'x'.", call. = FALSE)
    col <- if (identical(as.character(profile), "change")) "growth" else
      paste0("value_", profile)
  } else if (inherits(x, "spc_index_table")) {
    d <- as.data.frame(spc_layout(x, "wide"))
    col <- paste0(i, "_", profile)
  } else if (is.data.frame(x)) {
    d <- x
    col <- i
  } else stop("'x' must be an spc_index_table, spc_signals or data frame.",
              call. = FALSE)
  if (!col %in% names(d))
    stop("Column '", col, "' not found (index '", i, "', profile '",
         profile, "').", call. = FALSE)
  if (!by %in% names(d)) stop("Grouping column '", by, "' not found.",
                              call. = FALSE)
  y <- as.numeric(d[[col]])
  ok <- is.finite(y)
  if (any(!ok))
    warning(sum(!ok), " missing or infinite value(s) of '", col,
            "' dropped.", call. = FALSE)
  data.frame(y = y[ok], g = factor(d[[by]][ok]))
}

#' Games-Howell pairwise comparisons
#'
#' Pairwise mean comparisons for unequal variances and unequal group sizes
#' (Games and Howell, 1976). Used by [spc_anova()].
#'
#' @param y Numeric response.
#' @param g Grouping factor.
#' @param conf.level Confidence level of the intervals.
#' @return A data frame with one row per pair `"j-i"`: `pair`, `diff`
#'   (\eqn{\bar y_j - \bar y_i}), `se`, `t`, `df` (Welch-Satterthwaite),
#'   `lwr`, `upr`, `p_adj`. Groups with fewer than two observations give
#'   `NA`.
#' @export
#' @examples
#' games_howell(warpbreaks$breaks, warpbreaks$tension)
games_howell <- function(y, g, conf.level = 0.95) {
  g <- droplevels(as.factor(g))
  ok <- is.finite(y) & !is.na(g)
  y <- y[ok]; g <- g[ok]
  lv <- levels(g)
  k <- length(lv)
  if (k < 2) stop("At least two groups are needed.", call. = FALSE)
  m <- tapply(y, g, mean)
  v <- tapply(y, g, stats::var)
  n <- tapply(y, g, length)
  pr <- utils::combn(k, 2)
  i <- pr[1, ]; j <- pr[2, ]
  vi <- v[i] / n[i]; vj <- v[j] / n[j]
  diff <- unname(m[j] - m[i])
  se <- unname(sqrt(vi + vj))
  df <- unname((vi + vj)^2 / (vi^2 / (n[i] - 1) + vj^2 / (n[j] - 1)))
  t <- diff / se
  qc <- stats::qtukey(conf.level, k, df) / sqrt(2)
  p <- stats::ptukey(abs(t) * sqrt(2), k, df, lower.tail = FALSE)
  data.frame(pair = paste(lv[j], lv[i], sep = "-"), diff = diff, se = se,
             t = t, df = df, lwr = diff - qc * se, upr = diff + qc * se,
             p_adj = p, stringsAsFactors = FALSE)
}

#' @export
print.spc_anova <- function(x, digits = 4, ...) {
  cat("<spc_anova> by ", attr(x, "by"), "; alpha = ", attr(x, "alpha"),
      "\n", sep = "")
  sh <- function(d) {
    num <- vapply(d, is.numeric, logical(1))
    d[num] <- lapply(d[num], signif, digits)
    d
  }
  if (!is.null(x$anova)) { cat("\nClassical ANOVA\n")
    print(sh(x$anova), row.names = FALSE) }
  if (!is.null(x$welch)) { cat("\nWelch one-way test\n")
    print(sh(x$welch), row.names = FALSE) }
  for (k in c("tukey", "games_howell")) if (!is.null(x[[k]])) {
    s <- x[[k]][x[[k]]$significant %in% TRUE, , drop = FALSE]
    cat("\n", if (k == "tukey") "Tukey HSD" else "Games-Howell", ": ",
        nrow(s), " of ", nrow(x[[k]]), " pairs significant\n", sep = "")
    if (nrow(s)) print(sh(s[, c("index", "profile", "pair", "diff", "p_adj")]),
                       row.names = FALSE)
  }
  invisible(x)
}
