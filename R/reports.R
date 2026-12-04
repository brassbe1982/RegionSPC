# Layer 12: Quarto reports. render_report() copies a template of
# inst/quarto to a temporary folder, saves the bundle there and calls
# quarto::quarto_render(). The templates are thin: the tables, figures and
# data-driven sentences come from the internal .rpt_*() helpers below, and
# every label and sentence comes from the EN/FR string table
# inst/quarto/strings.yml (this file stays ASCII).

.report_types <- c("bloc", "national", "regional_brief", "errata",
                   "technical")

#' Render a monitoring report
#'
#' Renders one of the Quarto report templates shipped in
#' `system.file("quarto", package = "RegionSPC")` from a results bundle
#' ([run_monitoring()]), in English or French, to html, pdf or docx:
#'
#' * `"bloc"`: the regional executive report (maps, control charts, the
#'   register of flagged regions, cross-national tests, the Phase I /
#'   Phase II link of Table 8 and the policy map of Table 10);
#' * `"national"`: one country (`params$country`): its regions, its
#'   national indices against the bloc, its charts and the instruments
#'   that the policy map associates with its flagged regions;
#' * `"regional_brief"`: a two-page brief for one region
#'   (`params$region`, with `params$country` when the name is not unique):
#'   its indices, its signals, its Phase II effects and the instruments
#'   associated with its signals;
#' * `"errata"`: legacy against corrected results, from [compare_legacy()]
#'   (give the legacy bundle in `legacy_bundle`);
#' * `"technical"`: the methods appendix (index definitions, design-based
#'   standard errors, signal rules, the Monte Carlo summary of
#'   `inst/montecarlo/results`, the Phase II model and the limitations).
#'
#' The template folder is copied to a temporary directory, the bundle is
#' saved there as an rds file whose path is passed to the template as a
#' parameter, and [quarto::quarto_render()] is called; the output is then
#' copied to `output_dir`. Figures are static ggplot2 images in every
#' format; with `leaflet = TRUE`, html reports add an interactive leaflet
#' map (bundles whose geometry has a geographic CRS).
#'
#' **Finding Quarto.** The quarto R package looks for the Quarto
#' command-line tool in the environment variable `QUARTO_PATH`, then on the
#' `PATH`. When neither is set, `render_report()` also tries the copy of
#' Quarto bundled with RStudio (e.g.
#' `C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe` on
#' Windows) and sets `QUARTO_PATH` for the call. pdf output needs a LaTeX
#' installation (TinyTeX or MiKTeX).
#'
#' **Development copies.** When RegionSPC is loaded with
#' `pkgload::load_all()` / `devtools::load_all()`, the environment variable
#' `REGIONSPC_SRC` is set to the source folder for the call, and the
#' template loads the same source; otherwise it calls
#' `library(RegionSPC)`.
#'
#' @param bundle An [spc_bundle()] or the path of one saved with
#'   [save_bundle()]. For `type = "errata"`, the corrected bundle.
#' @param type Report type (see Description).
#' @param lang `"en"` or `"fr"`.
#' @param format `"html"`, `"pdf"` or `"docx"`.
#' @param output_dir Folder of the rendered file (created if needed).
#' @param params List of template parameters: `country` (ISO3 code or
#'   name, for `"national"`; optional for `"regional_brief"`) and `region`
#'   (for `"regional_brief"`).
#' @param legacy_bundle For `type = "errata"`: the legacy bundle (object or
#'   path).
#' @param output_file File name of the output; default
#'   `<type>[_<country or region>]_<lang>.<ext>`.
#' @param leaflet Add an interactive leaflet map to html reports.
#' @param quiet Suppress the Quarto log.
#' @return The path of the rendered file, invisibly, with attribute
#'   `seconds` (rendering time).
#' @seealso [run_monitoring()], [compare_legacy()]
#' @export
#' @examples
#' \dontrun{
#' b <- run_monitoring(bloc_waemu(), profile, mplpms_fit = "extract.rds")
#' render_report(b, "bloc", lang = "fr", format = "docx",
#'               output_dir = "reports")
#' render_report(b, "regional_brief", lang = "fr", output_dir = "reports",
#'               params = list(country = "BFA", region = "Sahel"))
#' }
render_report <- function(bundle,
                          type = c("bloc", "national", "regional_brief",
                                   "errata", "technical"),
                          lang = c("en", "fr"),
                          format = c("html", "pdf", "docx"),
                          output_dir = ".", params = list(),
                          legacy_bundle = NULL, output_file = NULL,
                          leaflet = FALSE, quiet = TRUE) {
  type <- match.arg(type)
  lang <- match.arg(lang)
  format <- match.arg(format)
  for (p in c("quarto", "yaml", "knitr", "rmarkdown"))
    if (!requireNamespace(p, quietly = TRUE))
      stop("Package '", p, "' is needed for render_report().", call. = FALSE)
  qbin <- .quarto_bin()
  if (is.null(qbin))
    stop("The Quarto command-line tool was not found. Install Quarto ",
         "(https://quarto.org) or set the environment variable QUARTO_PATH ",
         "to the quarto executable.", call. = FALSE)
  if (type == "national" && is.null(params$country))
    stop("The national report needs params = list(country = ...).",
         call. = FALSE)
  if (type == "regional_brief" && is.null(params$region))
    stop("The regional brief needs params = list(region = ...).",
         call. = FALSE)
  if (type == "errata" && is.null(legacy_bundle))
    stop("The errata report needs 'legacy_bundle'.", call. = FALSE)

  tmp <- tempfile("regionspc_report_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  src <- system.file("quarto", package = "RegionSPC")
  if (!nzchar(src)) stop("Report templates not found.", call. = FALSE)
  file.copy(list.files(src, full.names = TRUE, all.files = FALSE), tmp,
            recursive = TRUE)
  bpath <- .report_bundle_file(bundle, file.path(tmp, "bundle.rds"))
  lpath <- if (is.null(legacy_bundle)) "" else
    .report_bundle_file(legacy_bundle, file.path(tmp, "bundle_legacy.rds"))
  b <- read_bundle(bpath)
  ctx <- .rpt_context(b, lang, country = params$country,
                      region = params$region, check_unit = TRUE)

  # environment of the Quarto call
  # The R process started by Quarto does not inherit .libPaths(): pass the
  # session's library paths through R_LIBS so that the templates load the
  # same RegionSPC (and dependencies) as this session.
  env <- c(QUARTO_PATH = qbin, QUARTO_R = R.home("bin"),
           REGIONSPC_SRC = .regionspc_src(), R_LIBS = .report_r_libs())
  old <- Sys.getenv(names(env), unset = NA)
  on.exit(.restore_env(old), add = TRUE, after = FALSE)
  do.call(Sys.setenv, as.list(env))

  input <- file.path(tmp, paste0(type, ".qmd"))
  meta <- list(lang = lang, title = .rpt_title(ctx, type),
               subtitle = .rpt_subtitle(ctx, type),
               date = format(Sys.Date(), "%Y-%m-%d"))
  ep <- list(bundle = bpath, legacy = lpath, lang = lang,
             country = as.character(params$country %||% ""),
             region = as.character(params$region %||% ""),
             leaflet = isTRUE(leaflet) && format == "html")
  t0 <- Sys.time()
  quarto::quarto_render(input = input, output_format = format,
                        execute_params = ep, metadata = meta, quiet = quiet)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  ext <- c(html = "html", pdf = "pdf", docx = "docx")[[format]]
  out <- file.path(tmp, paste0(type, ".", ext))
  if (!file.exists(out))
    stop("Quarto did not produce ", basename(out), ".", call. = FALSE)
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  of <- output_file %||% paste0(
    type, if (type == "national") paste0("_", .slug(ctx$country)),
    if (type == "regional_brief") paste0("_", .slug(ctx$country), "_",
                                         .slug(ctx$region)),
    "_", lang, ".", ext)
  dest <- file.path(output_dir, of)
  if (!file.copy(out, dest, overwrite = TRUE))
    stop("Could not write ", dest, call. = FALSE)
  invisible(structure(normalizePath(dest, winslash = "/"), seconds = secs))
}

# ---------------------------------------------------------------------------
# Quarto discovery and environment

.quarto_bin <- function() {
  ok <- function(p) length(p) == 1 && !is.na(p) && nzchar(p) &&
    file.exists(p)
  p <- Sys.getenv("QUARTO_PATH")
  if (ok(p)) return(normalizePath(p, winslash = "/"))
  if (requireNamespace("quarto", quietly = TRUE)) {
    p <- tryCatch(quarto::quarto_path(), error = function(e) NULL)
    if (!is.null(p) && ok(p)) return(normalizePath(p, winslash = "/"))
  }
  p <- Sys.which("quarto")
  if (ok(p)) return(normalizePath(p, winslash = "/"))
  cand <- character()
  rp <- Sys.getenv("RSTUDIO_PANDOC")
  if (nzchar(rp))
    cand <- c(cand, file.path(dirname(rp), "quarto", "bin",
                              c("quarto.exe", "quarto")))
  if (.Platform$OS.type == "windows") {
    for (pf in unique(c(Sys.getenv("ProgramFiles"), "C:/Program Files",
                        file.path(Sys.getenv("LOCALAPPDATA"), "Programs"))))
      if (nzchar(pf))
        cand <- c(cand, file.path(pf, "RStudio", "resources", "app", "bin",
                                  "quarto", "bin", "quarto.exe"),
                  file.path(pf, "Quarto", "bin", "quarto.exe"))
  } else {
    cand <- c(cand,
              "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
              "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
              "/usr/local/bin/quarto", "/opt/quarto/bin/quarto")
  }
  for (p in cand) if (ok(p)) return(normalizePath(p, winslash = "/"))
  NULL
}

.quarto_available <- function() {
  requireNamespace("quarto", quietly = TRUE) &&
    requireNamespace("yaml", quietly = TRUE) &&
    requireNamespace("knitr", quietly = TRUE) &&
    requireNamespace("rmarkdown", quietly = TRUE) &&
    !is.null(.quarto_bin())
}

# source folder of a development copy loaded by pkgload, else ""
.regionspc_src <- function() {
  p <- tryCatch(getNamespaceInfo("RegionSPC", "path"),
                error = function(e) "")
  if (nzchar(p) && file.exists(file.path(p, "DESCRIPTION")) &&
      file.exists(file.path(p, "R", "reports.R")))
    normalizePath(p, winslash = "/") else ""
}

# library paths of this session, for R_LIBS of the Quarto R process: the
# session's .libPaths() first, then any R_LIBS already set
.report_r_libs <- function(paths = .libPaths()) {
  old <- Sys.getenv("R_LIBS")
  old <- if (nzchar(old)) strsplit(old, .Platform$path.sep, fixed = TRUE)[[1]]
  p <- c(normalizePath(paths, winslash = "/", mustWork = FALSE), old)
  p <- p[nzchar(p)]
  paste(unique(p), collapse = .Platform$path.sep)
}

.restore_env <- function(old) {
  for (k in names(old)) {
    if (is.na(old[[k]])) Sys.unsetenv(k) else
      do.call(Sys.setenv, stats::setNames(list(old[[k]]), k))
  }
}

.report_bundle_file <- function(b, file) {
  if (is.character(b) && length(b) == 1) {
    read_bundle(b)
    file.copy(b, file, overwrite = TRUE)
  } else if (inherits(b, "spc_bundle")) {
    save_bundle(b, file, compress = TRUE)
  } else {
    stop("'bundle' must be an spc_bundle or the path of a saved bundle.",
         call. = FALSE)
  }
  normalizePath(file, winslash = "/")
}

.slug <- function(x) {
  x <- iconv(as.character(x), "UTF-8", "ASCII//TRANSLIT", sub = "")
  x <- gsub("['`^~\"]", "", x)  # macOS iconv writes an accent mark before the letter
  x <- gsub("[^A-Za-z0-9]+", "-", x)
  gsub("^-|-$", "", x)
}

# ---------------------------------------------------------------------------
# report context: bundle, strings, formatting

.rpt_strings <- function(lang) {
  f <- system.file("quarto", "strings.yml", package = "RegionSPC")
  y <- yaml::read_yaml(f)
  if (is.null(y[[lang]])) stop("No strings for language '", lang, "'.",
                               call. = FALSE)
  # missing keys fall back to English
  utils::modifyList(y$en, y[[lang]])
}

.rpt_context <- function(bundle, lang = "en", legacy = NULL, country = NULL,
                         region = NULL, check_unit = FALSE) {
  if (is.character(bundle)) bundle <- read_bundle(bundle)
  if (is.character(legacy) && nzchar(legacy)) legacy <- read_bundle(legacy)
  if (is.character(legacy)) legacy <- NULL
  S <- .rpt_strings(lang)
  ctx <- new.env(parent = emptyenv())
  ctx$B <- bundle
  ctx$L <- legacy
  ctx$lang <- lang
  ctx$S <- S
  yrs <- bundle$meta$settings$years %||%
    attr(bundle$indices$region, "years")
  ctx$years <- yrs
  ctx$y1 <- yrs[1]
  ctx$y2 <- yrs[length(yrs)]
  ctx$mode <- bundle$meta$mode
  ctx$legacy <- identical(ctx$mode, "legacy")
  ctx$hc <- .headcount_name(bundle)
  ctx$gini <- if (ctx$legacy) "Gini" else "gini"
  ctx$bloc <- .bloc_name(S, bundle$spec$name %||% "bloc")
  ctx$calibrated <- isTRUE(attr(bundle$signals$region, "calibrated"))
  ctx$country <- if (!is.null(country) && nzchar(country))
    .rpt_match_country(ctx, country) else NULL
  ctx$region <- NULL
  if (!is.null(region) && nzchar(region)) {
    u <- .rpt_match_region(ctx, region, ctx$country)
    ctx$region <- u$region
    ctx$country <- u$country
  }
  ctx
}

# string lookup with {name} placeholders
.s <- function(ctx, key, ...) {
  txt <- ctx$S[[key]]
  if (is.null(txt)) stop("Missing report string: ", key, call. = FALSE)
  v <- list(...)
  for (n in names(v))
    txt <- gsub(paste0("{", n, "}"), paste(v[[n]], collapse = ", "), txt,
                fixed = TRUE)
  txt
}

.num <- function(ctx, x, digits = 3) {
  fr <- identical(ctx$lang, "fr")
  out <- formatC(as.numeric(x), format = "f", digits = digits,
                 big.mark = if (fr) "\u00a0" else ",",
                 decimal.mark = if (fr) "," else ".")
  out[!is.finite(as.numeric(x))] <- ctx$S$na
  out
}

.int <- function(ctx, x) .num(ctx, round(x), 0)

.pct <- function(ctx, x, digits = 1, sign = FALSE) {
  v <- .num(ctx, x, digits)
  if (sign) v <- ifelse(is.finite(x) & x > 0, paste0("+", v), v)
  sfx <- if (identical(ctx$lang, "fr")) "\u00a0%" else "%"
  ifelse(is.finite(x), paste0(v, sfx), ctx$S$na)
}

.yes_no <- function(ctx, x) {
  ifelse(is.na(x), ctx$S$na, ifelse(x, ctx$S$yes_word, ctx$S$no_word))
}

# look-up of a named string list, NA when absent
.lookup <- function(lst, key) {
  lab <- unlist(lst)
  if (!length(lab)) return(rep(NA_character_, length(key)))
  unname(lab[as.character(key)])
}

.ilab <- function(ctx, i) {
  out <- .lookup(ctx$S$index, i)
  ifelse(is.na(out), .index_label(i), out)
}

.cname <- function(ctx, code) {
  sp <- ctx$B$spec$countries
  out <- .lookup(ctx$S$country, code)
  if (!is.null(sp$name)) {
    en <- sp$name[match(code, sp$country)]
    out <- ifelse(is.na(out), en, out)
  }
  ifelse(is.na(out), code, out)
}

.rpt_match_country <- function(ctx, x) {
  cc <- unique(ctx$B$units$country %||% ctx$B$spec$countries$country)
  if (toupper(x) %in% cc) return(toupper(x))
  nm <- c(stats::setNames(cc, tolower(.cname(ctx, cc))),
          stats::setNames(ctx$B$spec$countries$country,
                          tolower(ctx$B$spec$countries$name)))
  k <- nm[tolower(x)]
  if (is.na(k)) stop("Unknown country: ", x, call. = FALSE)
  unname(k)
}

.rpt_match_region <- function(ctx, region, country = NULL) {
  u <- ctx$B$units
  if (is.null(u)) stop("The bundle has no regional units.", call. = FALSE)
  hit <- tolower(u$region) == tolower(region)
  if (!is.null(country)) hit <- hit & u$country == country
  if (!any(hit)) stop("Unknown region: ", region,
                      if (!is.null(country)) paste0(" (", country, ")"),
                      call. = FALSE)
  if (sum(hit) > 1)
    stop("Region '", region, "' exists in several countries; give ",
         "params$country.", call. = FALSE)
  u[hit, c("country", "region")]
}

.rpt_title <- function(ctx, type) {
  bloc <- ctx$bloc
  switch(type,
    bloc = .s(ctx, "title_bloc", bloc = bloc),
    national = .s(ctx, "title_national", country = .cname(ctx, ctx$country)),
    regional_brief = .s(ctx, "title_brief", region = ctx$region,
                        country = .cname(ctx, ctx$country)),
    errata = .s(ctx, "title_errata", bloc = bloc),
    technical = .s(ctx, "title_technical", bloc = bloc))
}

.rpt_subtitle <- function(ctx, type) {
  .s(ctx, if (type == "errata") "subtitle_errata" else if (ctx$legacy)
     "subtitle_legacy" else "subtitle_corrected",
     y1 = ctx$y1, y2 = ctx$y2, bloc = ctx$bloc)
}

# pipe-table output that works in html, docx and pdf
.kable <- function(d, align = NULL, caption = NULL) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  rownames(d) <- NULL
  if (is.null(align))
    align <- ifelse(vapply(d, function(z) is.numeric(z) ||
                             all(grepl("^[-+0-9.,%\u00a0 ]*$|^n\\.", z)),
                           TRUE), "r", "l")
  knitr::kable(d, format = "pipe", align = align, caption = caption)
}

# bullet list (markdown), for a chunk with results = "asis" or as inline
# knitr output
.bullets <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(invisible())
  knitr::asis_output(paste0("\n", paste0("- ", x, collapse = "\n"), "\n\n"))
}

.bloc_name <- function(S, name) {
  tr <- unlist(S$bloc_names)
  if (!is.null(tr) && name %in% names(tr)) unname(tr[[name]]) else name
}

# caveats, full (reports) or short (brief)
.rpt_caveats <- function(ctx, short = FALSE) {
  B <- ctx$B
  nominal <- identical(B$meta$settings$welfare, "total/hhsize")
  if (short) {
    return(c(ctx$S$cav_short_profiles,
             if (ctx$calibrated) ctx$S$cav_short_rules,
             if (.rpt_has(ctx, "mplpms")) ctx$S$cav_short_phase2,
             ctx$S$cav_short_policy,
             if (ctx$legacy) ctx$S$cav_legacy))
  }
  c(ctx$S$cav_profiles,
    if (ctx$calibrated) ctx$S$cav_rules else ctx$S$cav_rules_uncal,
    ctx$S$cav_centre,
    if (nominal) ctx$S$cav_nominal,
    if (.rpt_has(ctx, "mplpms")) ctx$S$cav_phase2,
    if (.rpt_has(ctx, "policy")) ctx$S$cav_policy,
    if (ctx$legacy) ctx$S$cav_legacy else ctx$S$cav_corrected)
}

.rpt_unit <- function(ctx) {
  u <- ctx$B$meta$settings$unit %||% ""
  switch(u, person = ctx$S$unit_person, household = ctx$S$unit_household, u)
}

.rpt_welfare <- function(ctx) {
  w <- ctx$B$meta$settings$welfare %||% ""
  if (identical(w, "total/hhsize")) ctx$S$welfare_nominal_pc else w
}

.mode_word <- function(ctx) {
  if (ctx$legacy) ctx$S$legacy_word else ctx$S$corrected_word
}

# ---------------------------------------------------------------------------
# data helpers

.rpt_sig <- function(ctx, level = "region") {
  s <- ctx$B$signals[[level]]
  if (is.null(s)) return(NULL)
  as.data.frame(s)
}

# subset of an spc_signals object, keeping its attributes
.rpt_subset_signals <- function(sig, keep) {
  a <- attributes(sig)
  out <- as.data.frame(sig)[keep, , drop = FALSE]
  rownames(out) <- NULL
  for (k in setdiff(names(a), c("names", "row.names", "class")))
    attr(out, k) <- a[[k]]
  class(out) <- class(sig)
  out
}

.rpt_has <- function(ctx, what) {
  switch(what,
    mplpms = !is.null(ctx$B$mplpms$regional),
    link = !is.null(ctx$B$link) && nrow(ctx$B$link) > 0,
    policy = !is.null(ctx$B$policy$rules),
    geometry = !is.null(ctx$B$geometry),
    tests = !is.null(ctx$B$tests),
    register = !is.null(ctx$B$register$rule),
    calibrated = isTRUE(ctx$calibrated),
    legacy_bundle = !is.null(ctx$L),
    FALSE)
}

.rpt_counts <- function(ctx) {
  s <- .rpt_sig(ctx)
  hc <- s[s$index == ctx$hc, ]
  y2 <- ctx$y2
  out <- list(
    n_regions = nrow(ctx$B$units %||% unique(s[, c("country", "region")])),
    n_countries = length(unique(s$country)),
    households = sum(ctx$B$meta$profile$households$n),
    s2 = sum(hc[[paste0("S2_", y2)]] %in% TRUE),
    s3 = sum(hc$S3 %in% TRUE),
    s2s3 = sum(hc[[paste0("S2_", y2)]] %in% TRUE & hc$S3 %in% TRUE),
    centre = hc[[paste0("centre_", y2)]][1])
  if (ctx$calibrated) {
    out$s2c <- sum(hc[[paste0("S2cal_", y2)]] %in% TRUE)
    out$s3c <- sum(hc$S3cal %in% TRUE)
  }
  out
}

# ---------------------------------------------------------------------------
# sentences

.rpt_key_messages <- function(ctx, country = NULL) {
  k <- .rpt_counts(ctx)
  B <- ctx$B
  msg <- .s(ctx, "km_scope", n_regions = k$n_regions,
            n_countries = k$n_countries, y1 = ctx$y1, y2 = ctx$y2,
            households = .int(ctx, k$households))
  msg <- c(msg, .s(ctx, "km_s2s3", index = .ilab(ctx, ctx$hc), y2 = ctx$y2,
                   s2 = k$s2, centre = .num(ctx, k$centre), s3 = k$s3,
                   s2s3 = k$s2s3, n_regions = k$n_regions))
  if (ctx$calibrated)
    msg <- c(msg, .s(ctx, "km_calibrated", s2c = k$s2c, s3c = k$s3c))
  if (.rpt_has(ctx, "register")) {
    r <- B$register$rule
    m <- .s(ctx, "km_register", n = nrow(r), p3 = sum(r$priority == 3),
            top_n = B$meta$settings$top_n %||% 5)
    if (!is.null(B$register$calibrated))
      m <- paste(m, .s(ctx, "km_register_cal",
                       n = nrow(B$register$calibrated),
                       p3 = sum(B$register$calibrated$priority == 3)))
    msg <- c(msg, m)
  }
  if (.rpt_has(ctx, "tests")) {
    a <- do.call(rbind, lapply(B$tests, function(z) z$anova))
    sig <- a[a$p < 0.05, ]
    msg <- c(msg, if (nrow(sig)) .s(ctx, "km_anova_some",
      list = paste0(.ilab(ctx, sig$index), " (",
                    ifelse(sig$profile == "change", ctx$S$growth_word,
                           sig$profile), ")"),
      n = nrow(a)) else .s(ctx, "km_anova_none", n = nrow(a)))
  }
  if (.rpt_has(ctx, "mplpms") && !is.null(B$mplpms$table$tau)) {
    t <- B$mplpms$table
    msg <- c(msg, .s(ctx, "km_tau", tau = .num(ctx, t$tau[1]),
                     lo = .num(ctx, t$tau_lower[1]),
                     hi = .num(ctx, t$tau_upper[1])))
  }
  if (.rpt_has(ctx, "link")) {
    tb <- table(factor(B$link$reading, c("structural", "compositional",
                                        "higher-than-expected")))
    msg <- c(msg, .s(ctx, "km_link", n = nrow(B$link),
                     structural = tb[[1]], compositional = tb[[2]],
                     higher = tb[[3]]))
  }
  msg
}

.rpt_national_messages <- function(ctx) {
  cc <- ctx$country
  sc <- .rpt_sig(ctx, "country")
  sr <- .rpt_sig(ctx, "region")
  y1 <- ctx$y1
  y2 <- ctx$y2
  h <- sc[sc$index == ctx$hc & sc$country == cc, ]
  rr <- sr[sr$index == ctx$hc & sr$country == cc, ]
  out <- .s(ctx, "nat_headcount", country = .cname(ctx, cc),
            index = .ilab(ctx, ctx$hc), y1 = y1, y2 = y2,
            v1 = .num(ctx, h[[paste0("value_", y1)]]),
            v2 = .num(ctx, h[[paste0("value_", y2)]]),
            centre = .num(ctx, h[[paste0("centre_", y2)]]),
            position = if (isTRUE(h[[paste0("S2_", y2)]])) ctx$S$above else
              ctx$S$below)
  out <- c(out, .s(ctx, "nat_regions", n = nrow(rr),
                   s2 = sum(rr[[paste0("S2_", y2)]] %in% TRUE),
                   s3 = sum(rr$S3 %in% TRUE), y2 = y2))
  if (.rpt_has(ctx, "register")) {
    r <- as.data.frame(ctx$B$register$rule)
    r <- r[r$country == cc, ]
    out <- c(out, if (nrow(r)) .s(ctx, "nat_register", n = nrow(r),
                                  list = r$region) else
      .s(ctx, "nat_register_none"))
  }
  out
}

.rpt_brief_messages <- function(ctx) {
  s <- .rpt_sig(ctx)
  y1 <- ctx$y1
  y2 <- ctx$y2
  d <- s[s$index == ctx$hc & s$country == ctx$country &
           s$region == ctx$region, ]
  all <- s[s$index == ctx$hc, ]
  rk <- rank(-all[[paste0("value_", y2)]], ties.method = "min",
             na.last = "keep")[all$country == ctx$country &
                                 all$region == ctx$region]
  out <- .s(ctx, "brief_level", region = ctx$region,
            index = .ilab(ctx, ctx$hc), y2 = y2,
            v2 = .num(ctx, d[[paste0("value_", y2)]]),
            centre = .num(ctx, d[[paste0("centre_", y2)]]),
            position = if (isTRUE(d[[paste0("S2_", y2)]])) ctx$S$above else
              ctx$S$below,
            rank = rk, n = nrow(all))
  out <- c(out, .s(ctx, if (isTRUE(d$S3)) "brief_rise" else "brief_fall",
                   y1 = y1, v1 = .num(ctx, d[[paste0("value_", y1)]]),
                   growth = .pct(ctx, d$growth, sign = TRUE)))
  if (ctx$calibrated) {
    c2 <- isTRUE(d[[paste0("S2cal_", y2)]])
    c3 <- isTRUE(d$S3cal)
    out <- c(out, .s(ctx, if (c2 || c3) "brief_cal_yes" else "brief_cal_no",
                     which = paste(c(if (c2) "S2\\*", if (c3) "S3\\*"),
                                   collapse = ", ")))
  }
  if (.rpt_has(ctx, "register")) {
    r <- as.data.frame(ctx$B$register$rule)
    hit <- r$country == ctx$country & r$region == ctx$region
    out <- c(out, if (any(hit)) .s(ctx, "brief_in_register",
                                   priority = r$priority[hit]) else
      .s(ctx, "brief_not_in_register"))
  }
  out
}

# ---------------------------------------------------------------------------
# tables

.rpt_signal_mark <- function(ctx, rule, cal) {
  if (is.null(cal)) cal <- rep(FALSE, length(rule))
  ifelse(rule %in% TRUE & cal %in% TRUE, ctx$S$mark_both,
         ifelse(rule %in% TRUE, ctx$S$mark_rule, ""))
}

# national indices: one row per country and index (or per country)
.rpt_tab_national <- function(ctx, indices = NULL, country = NULL) {
  s <- .rpt_sig(ctx, "country")
  indices <- indices %||% intersect(c(ctx$hc, "watts", "gini"),
                                    unique(s$index))
  s <- s[s$index %in% indices, ]
  if (!is.null(country)) s <- s[s$country == country, ]
  y1 <- ctx$y1
  y2 <- ctx$y2
  d <- data.frame(
    a = .cname(ctx, s$country), b = .ilab(ctx, s$index),
    c = .num(ctx, s[[paste0("value_", y1)]]),
    d = .num(ctx, s[[paste0("value_", y2)]]),
    e = .pct(ctx, s$growth, sign = TRUE),
    f = .num(ctx, s[[paste0("centre_", y2)]]),
    g = .rpt_signal_mark(ctx, s[[paste0("S2_", y2)]],
                         s[[paste0("S2cal_", y2)]]),
    h = .rpt_signal_mark(ctx, s$S3, s$S3cal),
    stringsAsFactors = FALSE)
  d <- d[order(d$b, d$a), ]
  names(d) <- c(ctx$S$col_country, ctx$S$col_index, y1, y2,
                ctx$S$col_growth, .s(ctx, "col_centre", y = y2),
                paste0("S2 ", y2), "S3")
  d
}

# regional indices of one country (or all)
.rpt_tab_regions <- function(ctx, country = NULL, index = NULL) {
  s <- .rpt_sig(ctx, "region")
  index <- index %||% ctx$hc
  s <- s[s$index == index, ]
  if (!is.null(country)) s <- s[s$country == country, ]
  y1 <- ctx$y1
  y2 <- ctx$y2
  s <- s[order(-s[[paste0("value_", y2)]]), ]
  d <- data.frame(
    a = s$region, b = .num(ctx, s[[paste0("value_", y1)]]),
    c = .num(ctx, s[[paste0("value_", y2)]]),
    d = .num(ctx, 1.96 * (s[[paste0("se_", y2)]] %||%
                            rep(NA_real_, nrow(s)))),
    e = .pct(ctx, s$growth, sign = TRUE),
    f = .rpt_signal_mark(ctx, s[[paste0("S2_", y2)]],
                         s[[paste0("S2cal_", y2)]]),
    g = .rpt_signal_mark(ctx, s$S3, s$S3cal),
    h = s$priority, stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_region, y1, y2, .s(ctx, "col_moe", y = y2),
                ctx$S$col_growth, paste0("S2 ", y2), "S3",
                ctx$S$col_priority)
  if (ctx$legacy) d[[4]] <- NULL
  d
}

# all indices of one region (brief)
.rpt_tab_region_indices <- function(ctx) {
  s <- .rpt_sig(ctx, "region")
  s <- s[s$country == ctx$country & s$region == ctx$region, ]
  y1 <- ctx$y1
  y2 <- ctx$y2
  d <- data.frame(
    a = .ilab(ctx, s$index), b = .num(ctx, s[[paste0("value_", y1)]]),
    c = .num(ctx, s[[paste0("value_", y2)]]),
    e = .pct(ctx, s$growth, sign = TRUE),
    f = .num(ctx, s[[paste0("centre_", y2)]]),
    g = .rpt_signal_mark(ctx, s[[paste0("S2_", y2)]],
                         s[[paste0("S2cal_", y2)]]),
    h = .rpt_signal_mark(ctx, s$S3, s$S3cal), stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_index, y1, y2, ctx$S$col_growth,
                .s(ctx, "col_centre", y = y2), paste0("S2 ", y2), "S3")
  d
}

.rpt_localise_signals <- function(ctx, x) {
  lab <- unlist(ctx$S$index)
  for (i in names(lab)) {
    en <- .index_label(i)
    if (!identical(en, lab[[i]])) x <- gsub(en, lab[[i]], x, fixed = TRUE)
  }
  x
}

.rpt_tab_register <- function(ctx, which = "rule", country = NULL,
                              n = NULL) {
  r <- ctx$B$register[[which]]
  if (is.null(r)) return(NULL)
  r <- as.data.frame(r)
  if (!is.null(country)) r <- r[r$country == country, ]
  if (!is.null(n)) r <- utils::head(r, n)
  d <- data.frame(a = .cname(ctx, r$country), b = r$region,
                  c = r$priority,
                  d = .rpt_localise_signals(ctx, r$signals),
                  stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_country, ctx$S$col_region, ctx$S$col_priority,
                ctx$S$col_signals)
  d
}

.rpt_tab_anova <- function(ctx) {
  a <- do.call(rbind, lapply(ctx$B$tests, function(z) z$anova))
  w <- do.call(rbind, lapply(ctx$B$tests, function(z) z$welch))
  d <- data.frame(
    a = .ilab(ctx, a$index),
    b = ifelse(a$profile == "change", ctx$S$growth_word, a$profile),
    c = .num(ctx, a$F, 2), d = .num(ctx, a$p, 3),
    e = .yes_no(ctx, a$p < 0.05), stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_index, ctx$S$col_profile, "F (ANOVA)", "p",
                ctx$S$col_sig5)
  if (!is.null(w) && nrow(w) == nrow(a)) {
    d[[paste0("p (Welch)")]] <- .num(ctx, w$p, 3)
  }
  d
}

.rpt_reading <- function(ctx, x) {
  lab <- unlist(ctx$S$reading)
  out <- unname(lab[x])
  ifelse(is.na(out), x, out)
}

.rpt_tab_link <- function(ctx, country = NULL, region = NULL) {
  l <- as.data.frame(ctx$B$link)
  if (!is.null(country)) l <- l[l$country == country, ]
  if (!is.null(region)) l <- l[l$region == region, ]
  if (!nrow(l)) return(NULL)
  hc <- ctx$hc
  g <- l[[paste0(hc, "_growth")]]
  d <- data.frame(
    a = l$region, b = .cname(ctx, l$country), c = l$priority,
    d = if (is.null(g)) ctx$S$na else .pct(ctx, g, sign = TRUE),
    e = .pct(ctx, l$mu1_pct, 1, sign = TRUE),
    f = .pct(ctx, l$mu2_pct, 1, sign = TRUE),
    g = .num(ctx, l$tau, 3), h = .rpt_reading(ctx, l$reading),
    stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_region, ctx$S$col_country, ctx$S$col_priority,
                .s(ctx, "col_hc_growth", index = .ilab(ctx, hc)),
                ctx$S$col_food_effect, ctx$S$col_nonfood_effect,
                ctx$S$col_tau, ctx$S$col_reading)
  if (!is.null(l$reading_effects))
    d[[ctx$S$col_reading_effects]] <- ifelse(is.na(l$reading_effects), "",
                                             l$reading_effects)
  if (!is.null(country)) d[[2]] <- NULL
  d
}

# Phase II effects of one region (brief)
.rpt_tab_region_effects <- function(ctx) {
  l <- as.data.frame(ctx$B$link)
  l <- l[l$country == ctx$country & l$region == ctx$region, ]
  rg <- ctx$B$mplpms$regional
  u <- ctx$B$units
  rid <- u$region_id[u$country == ctx$country & u$region == ctx$region]
  # the identified regional total (country random effect + MRF effect) when
  # the extract has it, else the raw MRF effect (extracts saved before 0.1.0)
  if (!is.null(rg$totals)) {
    e <- as.data.frame(rg$totals)
    e <- e[as.character(e$region_id) == rid, ]
    e$estimate <- e$total
    e$lower <- e$total_lower
    e$upper <- e$total_upper
  } else e <- rg$effects[as.character(rg$effects$region_id) == rid, ]
  if (!nrow(e)) return(NULL)
  par <- c("mu1", "mu2", "sigma1", "sigma2", "theta")
  e <- e[match(par, e$parameter), ]
  pct <- e$parameter %in% c("mu1", "mu2")
  f <- function(v) ifelse(pct, .pct(ctx, 100 * (exp(v) - 1), 1, TRUE),
                          .num(ctx, v, 3))
  d <- data.frame(a = unlist(ctx$S$param)[par], b = f(e$estimate),
                  c = paste0("[", f(e$lower), " ; ", f(e$upper), "]"),
                  d = .yes_no(ctx, e$lower > 0 | e$upper < 0),
                  stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_param, ctx$S$col_effect, ctx$S$col_ci95,
                ctx$S$col_sig5)
  d
}

.rpt_policy_text <- function(ctx, id, field, en) {
  tr <- ctx$S$policy[[id]][[field]]
  if (is.null(tr) || identical(ctx$lang, "en")) en else tr
}

.rpt_sdg <- function(x) {
  if (is.list(x)) vapply(x, function(z) paste(z, collapse = ", "), "") else
    as.character(x)
}

# policy table grouped by rule; `bloc = TRUE` gives the bloc-level rules
.rpt_tab_policy <- function(ctx, country = NULL, region = NULL,
                            bloc = FALSE) {
  P <- ctx$B$policy
  if (is.null(P$rules)) return(NULL)
  rules <- as.data.frame(unclass(P$rules), stringsAsFactors = FALSE)
  if (bloc) {
    rr <- rules[rules$trigger == "bloc", ]
    if (!nrow(rr)) return(NULL)
    d <- data.frame(
      a = vapply(seq_len(nrow(rr)), function(i)
        .rpt_policy_text(ctx, rr$id[i], "target", rr$target[i]), ""),
      b = vapply(seq_len(nrow(rr)), function(i)
        .rpt_policy_text(ctx, rr$id[i], "instrument", rr$instrument[i]), ""),
      c = vapply(seq_len(nrow(rr)), function(i)
        .rpt_policy_text(ctx, rr$id[i], "lead_actor", rr$lead_actor[i]), ""),
      d = .rpt_sdg(rr$sdg), stringsAsFactors = FALSE)
    names(d) <- c(ctx$S$col_target, ctx$S$col_instrument,
                  ctx$S$col_lead_actor, ctx$S$col_sdg)
    return(d)
  }
  u <- P$units
  if (is.null(u)) return(NULL)
  u <- as.data.frame(unclass(u), stringsAsFactors = FALSE)
  u <- u[!is.na(u$region), ]
  if (!is.null(country)) u <- u[u$country == country, ]
  if (!is.null(region)) u <- u[u$region == region, ]
  if (!nrow(u)) return(NULL)
  ids <- unique(u$rule)
  d <- do.call(rbind, lapply(ids, function(id) {
    x <- u[u$rule == id, ]
    r <- rules[rules$id == id, ][1, ]
    data.frame(
      a = .rpt_trigger(ctx, r$trigger),
      b = paste(if (is.null(region)) paste0(x$region, if (is.null(country))
        paste0(" (", x$country, ")")) else x$region, collapse = ", "),
      c = .rpt_policy_text(ctx, id, "instrument", r$instrument),
      d = .rpt_policy_text(ctx, id, "lead_actor", r$lead_actor),
      e = .rpt_policy_text(ctx, id, "indicator", r$indicator),
      f = .rpt_sdg(r$sdg), stringsAsFactors = FALSE)
  }))
  names(d) <- c(ctx$S$col_trigger, ctx$S$col_regions, ctx$S$col_instrument,
                ctx$S$col_lead_actor, ctx$S$col_indicator, ctx$S$col_sdg)
  if (!is.null(region)) d[[2]] <- NULL
  d
}

.rpt_trigger <- function(ctx, trigger) {
  lab <- unlist(ctx$S$trigger)
  out <- unname(lab[trigger])
  ifelse(is.na(out), trigger, out)
}

# ---------------------------------------------------------------------------
# figures (static ggplot2, labels in the report language)

.rpt_geometry <- function(ctx, level = "region", country = NULL) {
  g <- ctx$B$geometry
  if (is.null(g)) return(NULL)
  if (level == "country")
    return(bloc_geometry_national(spec = .spec_stub(ctx$B), geometry = g))
  if (!is.null(country)) g <- g[g$country == country, ]
  g
}

.rpt_map <- function(ctx, index = NULL, profile = NULL, level = "region",
                     country = NULL, highlight = NULL, labels = FALSE) {
  index <- index %||% ctx$hc
  profile <- profile %||% ctx$y2
  sig <- ctx$B$signals[[level]]
  g <- .rpt_geometry(ctx, level, country)
  if (is.null(sig) || is.null(g)) return(NULL)
  change <- identical(as.character(profile), "change")
  p <- suppressWarnings(suppressMessages(plot_spc_map(
    sig, index, profile = profile, signals = sig, geometry = g,
    labels = labels || level == "country")))
  d <- as.data.frame(sig)
  ctr <- if (change) NA else d[[paste0("centre_", profile)]][d$index ==
                                                                index][1]
  ttl <- if (change) .s(ctx, "fig_map_change", index = .ilab(ctx, index),
                        y1 = ctx$y1, y2 = ctx$y2) else
    .s(ctx, "fig_map_level", index = .ilab(ctx, index), y = profile)
  sub <- if (change) .s(ctx, "fig_map_change_sub") else
    .s(ctx, "fig_map_level_sub", centre = .num(ctx, ctr),
       units = if (level == "country") ctx$S$countries_word else
         ctx$S$regions_word)
  flv <- if (ctx$calibrated) c("rule", "rule + calibrated") else "rule"
  fl_lab <- if (ctx$calibrated) c(ctx$S$flag_rule, ctx$S$flag_both) else
    ctx$S$flag_rule
  fl_name <- if (change) ctx$S$flag_s3 else ctx$S$flag_s2
  p <- suppressMessages(p +
    ggplot2::scale_linetype_manual(
      values = c("rule" = "22", "rule + calibrated" = "solid")[flv],
      limits = flv, labels = fl_lab, name = fl_name) +
    ggplot2::scale_linewidth_manual(
      values = c("rule" = 0.35, "rule + calibrated" = 0.8)[flv],
      limits = flv, labels = fl_lab, name = fl_name) +
    ggplot2::guides(fill = ggplot2::guide_colourbar(
      title = if (change) ctx$S$legend_growth else ctx$S$legend_index)) +
    ggplot2::labs(title = ttl, subtitle = sub))
  if (!is.null(highlight)) {
    h <- g[g$region == highlight, ]
    if (nrow(h))
      p <- p + ggplot2::geom_sf(data = h, fill = NA, colour = "#B2182B",
                                linewidth = 1.1, inherit.aes = FALSE)
  }
  p
}

.rpt_chart <- function(ctx, index = NULL, profile = NULL, country = NULL) {
  index <- index %||% ctx$hc
  profile <- profile %||% ctx$y2
  sig <- ctx$B$signals$region
  if (is.null(sig)) return(NULL)
  if (!is.null(country)) {
    d <- as.data.frame(sig)
    sig <- .rpt_subset_signals(sig, d$country == country)
  }
  change <- identical(as.character(profile), "change")
  p <- plot_control_chart(sig, index, profile)
  rl <- if (change) "S3" else "S2"
  lv <- c("no signal", paste0(rl, " only"), paste0(rl, " and ", rl, "*"))
  labs <- c(ctx$S$status_none, .s(ctx, "status_rule", rule = rl),
            .s(ctx, "status_both", rule = rl))
  d <- as.data.frame(sig)
  ctr <- if (change) 0 else d[[paste0("centre_", profile)]][d$index ==
                                                               index][1]
  alpha <- .num(ctx, ctx$B$meta$settings$alpha %||% 0.05, 2)
  nose <- if (ctx$calibrated) "" else "_nose"
  sub <- if (change) .s(ctx, paste0("fig_chart_change_sub", nose),
                        alpha = alpha) else
    .s(ctx, paste0("fig_chart_level_sub", nose), centre = .num(ctx, ctr),
       alpha = alpha)
  suppressMessages(p +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c("grey45", "#E69F00", "#D55E00"), lv),
      labels = labs, drop = FALSE, name = NULL) +
    ggplot2::labs(
      title = if (change) .s(ctx, "fig_chart_change",
                             index = .ilab(ctx, index), y1 = ctx$y1,
                             y2 = ctx$y2) else
        .s(ctx, "fig_chart_level", index = .ilab(ctx, index), y = profile),
      subtitle = sub,
      y =if (change) ctx$S$legend_growth else .ilab(ctx, index)))
}

.rpt_tau_map <- function(ctx) {
  rg <- ctx$B$mplpms$regional
  if (is.null(rg)) return(NULL)
  g <- ctx$B$geometry %||% rg$geometry
  p <- suppressMessages(plot_mplpms_map(rg, "tau", geometry = g))
  p + ggplot2::labs(title = ctx$S$fig_tau, subtitle = ctx$S$fig_tau_sub) +
    ggplot2::guides(fill = ggplot2::guide_colourbar(title = "tau"))
}

# legacy against corrected headcount, regional (errata)
.rpt_errata_scatter <- function(ctx, er, year) {
  d <- er$indices
  d <- d[d$level == "region" & d$index == "fgt0" & d$year == year, ]
  if (!nrow(d)) return(NULL)
  ggplot2::ggplot(d, ggplot2::aes(x = .data$legacy, y = .data$corrected)) +
    ggplot2::geom_abline(colour = "grey60") +
    ggplot2::geom_point(ggplot2::aes(colour = .data$country), size = 1.6) +
    ggplot2::labs(x = .s(ctx, "fig_err_x", y = year),
                  y = .s(ctx, "fig_err_y", y = year),
                  colour = ctx$S$col_country,
                  title = .s(ctx, "fig_err_title", y = year)) +
    ggplot2::coord_equal() +
    ggplot2::theme_minimal(base_size = 9)
}

# ---------------------------------------------------------------------------
# errata tables

.rpt_errata <- function(ctx) {
  if (is.null(ctx$L)) stop("No legacy bundle.", call. = FALSE)
  compare_legacy(ctx$L, ctx$B)
}

.rpt_tab_errata_summary <- function(ctx, er) {
  s <- er$summary
  d <- data.frame(a = unlist(ctx$S$err_component)[s$component],
                  b = s$compared, c = s$changed,
                  d = unlist(ctx$S$err_criterion)[s$component],
                  stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_component, ctx$S$col_compared,
                ctx$S$col_changed, ctx$S$col_criterion)
  d
}

.rpt_tab_errata_national <- function(ctx, er, index = "fgt0") {
  d <- er$indices
  d <- d[d$level == "country" & d$index == index, ]
  if (!nrow(d)) return(NULL)
  yrs <- c(as.character(ctx$years), "growth")
  w <- do.call(cbind, lapply(yrs, function(y) {
    x <- d[d$year == y, ]
    x <- x[match(sort(unique(d$country)), x$country), ]
    f <- if (y == "growth") function(v) .pct(ctx, v, 1, TRUE) else
      function(v) .num(ctx, v, 3)
    out <- data.frame(f(x$legacy), f(x$corrected), stringsAsFactors = FALSE)
    names(out) <- paste(if (y == "growth") ctx$S$col_growth else y,
                        c(ctx$S$legacy_word, ctx$S$corrected_word))
    out
  }))
  g <- d[d$year == "growth", ]
  g <- g[match(sort(unique(d$country)), g$country), ]
  out <- data.frame(a = .cname(ctx, sort(unique(d$country))), w,
                    b = ifelse(g$sign_change %in% TRUE, ctx$S$yes_word, ""),
                    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[1] <- ctx$S$col_country
  names(out)[ncol(out)] <- ctx$S$col_reversal
  out
}

.rpt_tab_errata_regional <- function(ctx, er) {
  d <- er$indices
  d <- d[d$level == "region", ]
  s <- er$signals
  s <- s[s$level == "region", ]
  ix <- unique(d$index)
  y2 <- as.character(ctx$y2)
  out <- do.call(rbind, lapply(ix, function(i) {
    v <- d[d$index == i & d$year == y2, ]
    g <- d[d$index == i & d$year == "growth", ]
    f <- s[s$index == i, ]
    data.frame(
      a = .ilab(ctx, i),
      b = .num(ctx, stats::median(v$legacy, na.rm = TRUE)),
      c = .num(ctx, stats::median(v$corrected, na.rm = TRUE)),
      d = .pct(ctx, stats::median(abs(v$rel_diff_pct), na.rm = TRUE), 1),
      e = sum(g$sign_change %in% TRUE),
      f = sum(f[[paste0("S2_", y2, "_legacy")]] !=
                f[[paste0("S2_", y2, "_corrected")]], na.rm = TRUE),
      g = sum(f$S3_legacy != f$S3_corrected, na.rm = TRUE),
      stringsAsFactors = FALSE)
  }))
  names(out) <- c(ctx$S$col_index,
                  .s(ctx, "col_median_legacy", y = y2),
                  .s(ctx, "col_median_corrected", y = y2),
                  .s(ctx, "col_median_absrel", y = y2),
                  ctx$S$col_reversals, .s(ctx, "col_s2_changed", y = y2),
                  ctx$S$col_s3_changed)
  out
}

.rpt_tab_errata_register <- function(ctx, er, status) {
  r <- er$register
  if (is.null(r)) return(NULL)
  r <- r[r$status == status, ]
  if (!nrow(r)) return(NULL)
  d <- data.frame(a = .cname(ctx, r$country), b = r$region,
                  c = ifelse(is.na(r$priority_legacy), "",
                             r$priority_legacy),
                  d = ifelse(is.na(r$priority_corrected), "",
                             r$priority_corrected),
                  stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_country, ctx$S$col_region,
                paste(ctx$S$col_priority, ctx$S$legacy_word),
                paste(ctx$S$col_priority, ctx$S$corrected_word))
  if (!is.null(r$in_calibrated))
    d[[ctx$S$col_in_calibrated]] <- .yes_no(ctx, r$in_calibrated)
  d
}

.rpt_tab_errata_anova <- function(ctx, er) {
  a <- er$anova
  if (is.null(a)) return(NULL)
  d <- data.frame(
    a = .ilab(ctx, a$index),
    b = ifelse(a$profile == "change", ctx$S$growth_word, a$profile),
    c = .num(ctx, a$F_legacy, 2), d = .num(ctx, a$p_legacy, 3),
    e = .num(ctx, a$F_corrected, 2), f = .num(ctx, a$p_corrected, 3),
    g = .yes_no(ctx, a$changed), stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_index, ctx$S$col_profile,
                paste("F", ctx$S$legacy_word), paste("p", ctx$S$legacy_word),
                paste("F", ctx$S$corrected_word),
                paste("p", ctx$S$corrected_word), ctx$S$col_conclusion)
  d
}

.rpt_tab_errata_mplpms <- function(ctx, er) {
  m <- er$mplpms
  if (is.null(m)) return(NULL)
  f <- function(k, dig = 3) if (k %in% names(m)) .num(ctx, m[[k]], dig) else
    rep(ctx$S$na, nrow(m))
  d <- data.frame(
    a = ifelse(m$mode == "legacy", ctx$S$legacy_word, ctx$S$corrected_word),
    b = f("n", 0), c = f("AIC", 0), d = f("sigma1"), e = f("sigma2"),
    g = f("tau"), h = paste0("[", f("tau_lower"), " ; ", f("tau_upper"), "]"),
    i = if ("regular" %in% names(m)) .yes_no(ctx, m$regular) else ctx$S$na,
    stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_mode, "n", "AIC", "sigma1", "sigma2", "tau",
                ctx$S$col_ci95, ctx$S$col_regular)
  d
}

# full annex: one row per region and index
.rpt_tab_errata_annex <- function(ctx, er) {
  d <- er$indices
  d <- d[d$level == "region", ]
  yrs <- c(as.character(ctx$years), "growth")
  k <- unique(d[, c("country", "region", "index")])
  k <- k[order(k$index, k$country, k$region), ]
  key <- paste(k$country, k$region, k$index)
  cols <- lapply(yrs, function(y) {
    x <- d[d$year == y, ]
    m <- match(key, paste(x$country, x$region, x$index))
    f <- if (y == "growth") function(v) .pct(ctx, v, 1, TRUE) else
      function(v) .num(ctx, v, 3)
    out <- data.frame(f(x$legacy[m]), f(x$corrected[m]),
                      stringsAsFactors = FALSE)
    names(out) <- paste(if (y == "growth") ctx$S$col_growth else y,
                        c("L", "C"))
    out
  })
  out <- data.frame(a = .ilab(ctx, k$index), b = k$country, c = k$region,
                    do.call(cbind, cols), check.names = FALSE,
                    stringsAsFactors = FALSE)
  names(out)[1:3] <- c(ctx$S$col_index, ctx$S$col_country_code,
                       ctx$S$col_region)
  out
}

# ---------------------------------------------------------------------------
# technical appendix tables

.rpt_tab_se <- function(ctx) {
  lg <- attr(ctx$B$indices$region, "long")
  if (is.null(lg) || !any(is.finite(lg$se))) return(NULL)
  lg$cv <- ifelse(lg$value > 0, lg$se / lg$value, NA_real_)
  out <- do.call(rbind, lapply(split(lg, list(lg$index, lg$year),
                                     drop = TRUE), function(z) data.frame(
    index = z$index[1], year = z$year[1],
    se = stats::median(z$se, na.rm = TRUE),
    cv = stats::median(z$cv, na.rm = TRUE),
    cv30 = sum(z$cv > 0.3, na.rm = TRUE), n = nrow(z))))
  out <- out[order(match(out$index, unique(lg$index)), out$year), ]
  d <- data.frame(a = .ilab(ctx, out$index), b = out$year,
                  c = .num(ctx, out$se, 4), d = .pct(ctx, 100 * out$cv, 1),
                  e = paste0(out$cv30, " / ", out$n),
                  stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_index, ctx$S$col_profile, ctx$S$col_median_se,
                ctx$S$col_median_cv, ctx$S$col_cv30)
  d
}

.mc_file <- function(f) {
  p <- system.file("montecarlo", "results", f, package = "RegionSPC")
  if (nzchar(p) && file.exists(p)) p else NULL
}

.rpt_tab_mc_signals <- function(ctx, index = "fgt0") {
  f <- .mc_file("mc_signals_headline.csv")
  if (is.null(f)) return(NULL)
  d <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
  d <- d[d$index == index & d$rule %in% c("S2", "S3", "S2&S3", "S2*",
                                          "S3*", "funnel998", "shewhart"), ]
  if (!nrow(d)) return(NULL)
  # power columns, named power_<scenario> or power_t1_<scenario>
  want <- c("power_mean_-0.2", "power_mean_-0.3", "power_dep_+0.35")
  key <- sub("^power_t1_", "power_", names(d))
  pw <- names(d)[key %in% want]
  pw <- pw[order(match(key[key %in% want], want))]
  lab_pw <- unlist(ctx$S$mc_power)[sub("^power_t1_", "power_", pw)]
  out <- data.frame(a = unlist(ctx$S$mc_rule)[d$rule],
                    b = .pct(ctx, 100 * d$far, 2),
                    c = .num(ctx, d$arl0, 1), stringsAsFactors = FALSE)
  out$a <- ifelse(is.na(out$a), d$rule, out$a)
  for (k in pw) out[[k]] <- .pct(ctx, 100 * d[[k]], 0)
  names(out) <- c(ctx$S$col_rule, ctx$S$col_far, "ARL0",
                  lab_pw)
  out
}

.rpt_mc_info <- function(ctx, study) {
  f <- .mc_file(paste0("mc_", study, "_info.csv"))
  if (is.null(f)) return(NULL)
  utils::read.csv(f, stringsAsFactors = FALSE)
}

.rpt_tab_mc_indices <- function(ctx) {
  f <- .mc_file("mc_indices.csv")
  if (is.null(f)) return(NULL)
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  d <- d[d$index %in% c("gini", "watts", "fgt0") & d$icc == max(d$icc), ]
  if (!nrow(d)) return(NULL)
  out <- data.frame(a = .ilab(ctx, d$index), b = d$n,
                    c = .pct(ctx, d$abs_rel_bias_pct, 1),
                    e = .num(ctx, d$se_ratio, 2),
                    f = .pct(ctx, 100 * d$coverage, 1),
                    stringsAsFactors = FALSE)
  out <- out[order(out$a, d$n), ]
  names(out) <- c(ctx$S$col_index, ctx$S$col_mc_n, ctx$S$col_abs_bias,
                  ctx$S$col_se_ratio, ctx$S$col_coverage)
  out
}

.rpt_tab_mc_mplpms <- function(ctx) {
  f <- .mc_file("mc_mplpms.csv")
  if (is.null(f)) return(NULL)
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  d <- d[d$parameter %in% c("sigma1", "sigma2", "tau") |
           grepl("^mu[12]:", d$parameter) & !grepl("Intercept", d$parameter), ]
  out <- data.frame(a = d$scenario, b = d$parameter,
                    c = .num(ctx, d$true, 3), e = .num(ctx, d$bias, 4),
                    f = .num(ctx, d$rmse, 4),
                    g = ifelse(is.na(d$coverage), ctx$S$na,
                               .pct(ctx, 100 * d$coverage, 0)),
                    stringsAsFactors = FALSE)
  names(out) <- c(ctx$S$col_scenario, ctx$S$col_param, ctx$S$col_true,
                  ctx$S$col_bias, "RMSE", ctx$S$col_coverage)
  out
}

.rpt_tab_households <- function(ctx) {
  h <- ctx$B$meta$profile$households
  if (is.null(h)) return(NULL)
  w <- stats::reshape(h[, c("country", "year", "n")], idvar = "country",
                      timevar = "year", direction = "wide")
  names(w) <- sub("^n\\.", "", names(w))
  w <- w[order(w$country), ]
  out <- data.frame(a = .cname(ctx, w$country), stringsAsFactors = FALSE)
  for (k in setdiff(names(w), "country")) out[[k]] <- .int(ctx, w[[k]])
  names(out)[1] <- ctx$S$col_country
  out
}

.rpt_tab_poverty_lines <- function(ctx) {
  pl <- ctx$B$meta$profile$poverty_lines %||% ctx$B$spec$poverty_lines
  if (is.null(pl)) return(NULL)
  pl <- pl[pl$year %in% ctx$years, ]
  w <- stats::reshape(pl[, c("country", "year", "poverty_line")],
                      idvar = "country", timevar = "year",
                      direction = "wide")
  names(w) <- sub("^poverty_line\\.", "", names(w))
  w <- w[order(w$country), ]
  out <- data.frame(a = .cname(ctx, w$country), stringsAsFactors = FALSE)
  for (k in setdiff(names(w), "country")) out[[k]] <- .num(ctx, w[[k]], 1)
  names(out)[1] <- ctx$S$col_country
  out
}

.rpt_tab_mplpms <- function(ctx) {
  t <- ctx$B$mplpms$table
  if (is.null(t)) return(NULL)
  f <- function(k, dig = 3) if (k %in% names(t)) .num(ctx, t[[k]][1], dig)
    else ctx$S$na
  d <- data.frame(
    a = c("n", "AIC", "edf", "sigma1", "sigma2", "tau", ctx$S$col_ci95,
          ctx$S$col_regular),
    b = c(f("n", 0), f("AIC", 0), f("edf", 1), f("sigma1"), f("sigma2"),
          f("tau"), paste0("[", f("tau_lower"), " ; ", f("tau_upper"), "]"),
          if ("regular" %in% names(t)) .yes_no(ctx, t$regular[1]) else
            ctx$S$na),
    stringsAsFactors = FALSE)
  names(d) <- c(ctx$S$col_quantity, ctx$S$col_value)
  d
}

.rpt_versions <- function(ctx) {
  v <- ctx$B$meta$versions
  paste0(names(v), " ", v, collapse = "; ")
}
