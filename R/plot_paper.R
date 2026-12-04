#' Regenerate the Phase I figures of the article (Figures 5 to 20)
#'
#' Draws the regional and national geo-spatial control charts of the
#' companion article (levels in 2018 and 2021 and growth rates of the
#' Atkinson, Gini, Watts, Sen and Foster indices) with [plot_spc_map()], with
#' S2/S3 flags outlined, and writes them as PNG files. Legacy tables use the
#' published index columns (`foster0`, `foster1`); corrected tables use
#' `fgt0` (headcount) for Figures 13/18 and `fgt1` (poverty gap) for
#' Figures 14/19, since the published "Foster alpha = 1" column was the
#' headcount (audit finding A2).
#'
#' @param indices_legacy,indices_corrected `NULL` or a list with elements
#'   `region` and `country`, each an `spc_index_table` from [spc_indices()]
#'   (`legacy = TRUE` for the first). An element may be missing; its
#'   figures are skipped.
#' @param out_dir Output directory; the figures go to the sub-directories
#'   `phase1_legacy` and `phase1_corrected`.
#' @param width,height,dpi Size (inches) and resolution of the PNG files.
#' @param figures Figure numbers to draw (default `5:20`).
#' @return Invisibly, a data frame with `mode`, `figure`, `file` and
#'   `caption` of the written files.
#' @seealso [plot_spc_map()]
#' @export
#' @examples
#' \donttest{
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' ix <- c("atkinson", "gini", "watts", "sen", "fgt0", "fgt1")
#' cor <- list(region = spc_indices(p, indices = ix),
#'             country = spc_indices(p, by = "country", indices = ix))
#' out <- paper_figures(indices_corrected = cor, out_dir = tempdir(),
#'                      figures = c(5, 15))
#' out
#' }
paper_figures <- function(indices_legacy = NULL, indices_corrected = NULL,
                          out_dir, width = 9, height = 5, dpi = 150,
                          figures = 5:20) {
  if (missing(out_dir)) stop("Give 'out_dir'.", call. = FALSE)
  res <- list()
  for (mode in c("legacy", "corrected")) {
    tabs <- if (mode == "legacy") indices_legacy else indices_corrected
    if (is.null(tabs)) next
    if (inherits(tabs, "spc_index_table")) tabs <- list(region = tabs)
    dir <- file.path(out_dir, paste0("phase1_", mode))
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    fm <- .paper_figure_map(mode == "legacy")
    fm <- fm[fm$figure %in% figures, , drop = FALSE]
    sigs <- lapply(tabs, function(t) if (is.null(t)) NULL else
      .as_signals(t, NULL, "mean"))
    for (k in seq_len(nrow(fm))) {
      f <- fm[k, ]
      sig <- sigs[[f$level]]
      if (is.null(sig)) next
      ix <- strsplit(f$indices, ",", fixed = TRUE)[[1]]
      if (!all(ix %in% sig$index)) {
        warning("Figure ", f$figure, ": index(es) ",
                paste(setdiff(ix, sig$index), collapse = ", "),
                " not in the ", f$level, " table; skipped.", call. = FALSE)
        next
      }
      prof <- if (f$profile == "change") "change" else
        attr(sig, "years")
      pl <- plot_spc_map(sig, ix, profile = prof, signals = sig,
                         labels = f$level == "country",
                         title = paste0("Figure ", f$figure, " (", mode,
                                        "): ", f$caption))
      file <- file.path(dir, sprintf("fig%02d_%s_%s_%s.png", f$figure,
                                     f$level, gsub(",", "-", f$indices),
                                     f$profile))
      h <- if (length(ix) > 2) height * 1.7 else height
      ggplot2::ggsave(file, pl, width = width, height = h, dpi = dpi,
                      bg = "white")
      res[[length(res) + 1]] <- data.frame(mode = mode, figure = f$figure,
                                           file = file, caption = f$caption,
                                           stringsAsFactors = FALSE)
    }
  }
  invisible(do.call(rbind, res))
}

.paper_figure_map <- function(legacy) {
  i <- if (legacy) c(atk = "Atkinson", gini = "Gini", watts = "watts",
                     sen = "sen", f0 = "foster0", f1 = "foster1") else
    c(atk = "atkinson", gini = "gini", watts = "watts", sen = "sen",
      f0 = "fgt0", f1 = "fgt1")
  f0 <- if (legacy) "poverty incidence (Foster, alpha = 0; published column)"
    else "poverty incidence (FGT(0) headcount)"
  f1 <- if (legacy) "poverty severity (Foster, alpha = 1; published column)"
    else "poverty gap (FGT(1))"
  pov <- paste(i[c("watts", "sen", "f0", "f1")], collapse = ",")
  ineq <- paste(i[c("atk", "gini")], collapse = ",")
  data.frame(
    figure = 5:20,
    level = rep(c("region", "country", "region", "country"),
                c(3, 3, 5, 5)),
    indices = c(i[["atk"]], i[["gini"]], ineq, i[["atk"]], i[["gini"]], ineq,
                i[["watts"]], i[["sen"]], i[["f0"]], i[["f1"]], pov,
                i[["watts"]], i[["sen"]], i[["f0"]], i[["f1"]], pov),
    profile = c("levels", "levels", "change", "levels", "levels", "change",
                "levels", "levels", "levels", "levels", "change",
                "levels", "levels", "levels", "levels", "change"),
    caption = c(
      "Regional inequality, Atkinson", "Regional inequality, Gini",
      "Regional inequality growth (%), Atkinson and Gini",
      "National inequality, Atkinson", "National inequality, Gini",
      "National inequality growth (%), Atkinson and Gini",
      "Regional poverty, Watts", "Regional poverty, Sen",
      paste("Regional", f0), paste("Regional", f1),
      "Regional poverty growth (%), Watts, Sen, Foster",
      "National poverty, Watts", "National poverty, Sen",
      paste("National", f0), paste("National", f1),
      "National poverty growth (%), Watts, Sen, Foster"),
    stringsAsFactors = FALSE)
}
