quarto_ok <- function() RegionSPC:::.quarto_available()

test_that("the EN and FR string tables are complete", {
  skip_if_not_installed("yaml")
  f <- system.file("quarto", "strings.yml", package = "RegionSPC")
  y <- yaml::read_yaml(f)
  expect_setequal(names(y), c("en", "fr"))
  # every French key exists in English (missing French keys fall back)
  expect_length(setdiff(names(y$fr), names(y$en)), 0)
  # top-level keys of the text are translated, not left to the fallback
  scalar <- names(y$en)[vapply(y$en, is.character, TRUE)]
  expect_length(setdiff(scalar, names(y$fr)), 0)
  for (k in c("audit", "limitations", "reading", "param", "trigger",
              "err_component", "err_criterion", "mc_rule", "mc_power"))
    expect_equal(length(y$fr[[k]]), length(y$en[[k]]), info = k)
  # every key used by the templates and the report code exists
  qmd <- list.files(system.file("quarto", package = "RegionSPC"),
                    pattern = "[.](qmd|R)$", recursive = TRUE,
                    full.names = TRUE)
  src <- unlist(lapply(qmd, readLines, encoding = "UTF-8"))
  used <- unique(unlist(regmatches(src, gregexpr('\\bs\\("[a-z0-9_]+"', src))))
  used <- sub('^s\\("', "", sub('"$', "", used))
  code <- deparse(RegionSPC:::.rpt_key_messages)
  for (fn in ls(asNamespace("RegionSPC"), pattern = "^[.]rpt_|^[.]s$",
                all.names = TRUE))
    code <- c(code, deparse(get(fn, asNamespace("RegionSPC"))))
  k1 <- unlist(regmatches(code, gregexpr('[.]s\\(ctx, "[a-z0-9_]+"', code)))
  k2 <- unlist(regmatches(code, gregexpr("ctx[$]S[$][a-z0-9_]+", code)))
  used <- unique(c(used, sub('^[.]s\\(ctx, "', "", sub('"$', "", k1)),
                   sub("^ctx[$]S[$]", "", k2)))
  expect_gt(length(used), 100)
  expect_length(setdiff(used, names(y$en)), 0)
  # policy translations cover the rules of the shipped policy map
  skip_if_not_installed("yaml")
  ids <- policy_map()$id
  expect_length(setdiff(ids, names(y$fr$policy)), 0)
})

test_that("report helpers format numbers and strings by language", {
  skip_if_not_installed("yaml")
  b <- pipe_bundles()$corrected
  en <- RegionSPC:::.rpt_context(b, "en")
  fr <- RegionSPC:::.rpt_context(b, "fr", country = "C02",
                                 region = "Region 7")
  expect_identical(RegionSPC:::.num(en, 1234.5678, 2), "1,234.57")
  expect_identical(RegionSPC:::.num(fr, 1234.5678, 2), "1\u00a0234,57")
  expect_identical(RegionSPC:::.pct(fr, 12.34, 1, sign = TRUE),
                   "+12,3\u00a0%")
  expect_identical(RegionSPC:::.pct(en, NA), "n.a.")
  expect_identical(RegionSPC:::.s(en, "title_bloc", bloc = "X"),
                   "X: regional consumption monitoring report")
  expect_error(RegionSPC:::.s(en, "no_such_key"), "Missing report string")
  expect_identical(RegionSPC:::.ilab(fr, "fgt0"),
                   "FGT(0) (taux de pauvret\u00e9)")
  expect_identical(RegionSPC:::.ilab(en, "watts"), "Watts")
  expect_identical(RegionSPC:::.cname(fr, "CIV"), "C\u00f4te d'Ivoire")
  expect_identical(RegionSPC:::.cname(en, "C01"), "Country C01")
  expect_identical(fr$country, "C02")
  expect_identical(fr$region, "Region 7")
  expect_identical(RegionSPC:::.bloc_name(fr$S, "WAEMU"), "UEMOA")
  expect_identical(RegionSPC:::.bloc_name(en$S, "WAEMU"), "WAEMU")
  expect_error(RegionSPC:::.rpt_context(b, "en", region = "Nowhere"),
               "Unknown region")
  expect_error(RegionSPC:::.rpt_context(b, "en", country = "XYZ"),
               "Unknown country")
  expect_identical(RegionSPC:::.rpt_match_country(en, "country c03"), "C03")
  expect_identical(RegionSPC:::.slug("Tillab\u00e9ry / Niger"),
                   "Tillabery-Niger")
})

test_that("report tables and figures are built from the bundle", {
  skip_if_not_installed("yaml")
  bb <- pipe_bundles()
  for (lg in c("en", "fr")) {
    ctx <- RegionSPC:::.rpt_context(bb$corrected, lg, legacy = bb$legacy,
                                    country = "C02", region = "Region 7")
    expect_gt(length(RegionSPC:::.rpt_key_messages(ctx)), 5)
    expect_length(RegionSPC:::.rpt_national_messages(ctx), 3)
    expect_gte(length(RegionSPC:::.rpt_brief_messages(ctx)), 3)
    nat <- RegionSPC:::.rpt_tab_national(ctx)
    expect_equal(nrow(nat), 3 * 3)
    expect_equal(nrow(RegionSPC:::.rpt_tab_regions(ctx, "C02")), 5)
    expect_equal(nrow(RegionSPC:::.rpt_tab_region_indices(ctx)), 7)
    expect_equal(nrow(RegionSPC:::.rpt_tab_register(ctx)),
                 nrow(bb$corrected$register$rule))
    expect_equal(nrow(RegionSPC:::.rpt_tab_anova(ctx)), 12)
    expect_equal(nrow(RegionSPC:::.rpt_tab_link(ctx)),
                 nrow(bb$corrected$link))
    expect_equal(nrow(RegionSPC:::.rpt_tab_region_effects(ctx)), 5)
    expect_gt(nrow(RegionSPC:::.rpt_tab_policy(ctx)), 0)
    expect_equal(nrow(RegionSPC:::.rpt_tab_policy(ctx, bloc = TRUE)), 2)
    expect_gt(nrow(RegionSPC:::.rpt_tab_se(ctx)), 0)
    expect_gt(nrow(RegionSPC:::.rpt_tab_mc_signals(ctx)), 0)
    expect_gt(nrow(RegionSPC:::.rpt_tab_mc_indices(ctx)), 0)
    expect_gt(nrow(RegionSPC:::.rpt_tab_mc_mplpms(ctx)), 0)
    expect_equal(nrow(RegionSPC:::.rpt_tab_households(ctx)), 3)
    expect_equal(nrow(RegionSPC:::.rpt_tab_poverty_lines(ctx)), 3)
    er <- RegionSPC:::.rpt_errata(ctx)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_summary(ctx, er)), 5)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_national(ctx, er)), 3)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_regional(ctx, er)), 5)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_annex(ctx, er)), 5 * 15)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_mplpms(ctx, er)), 2)
    expect_equal(nrow(RegionSPC:::.rpt_tab_errata_anova(ctx, er)), 10)
    for (p in list(RegionSPC:::.rpt_map(ctx),
                   RegionSPC:::.rpt_map(ctx, profile = "change"),
                   RegionSPC:::.rpt_map(ctx, level = "country"),
                   RegionSPC:::.rpt_map(ctx, country = "C02",
                                        highlight = "Region 7"),
                   RegionSPC:::.rpt_chart(ctx),
                   RegionSPC:::.rpt_chart(ctx, profile = "change",
                                          country = "C02"),
                   RegionSPC:::.rpt_tau_map(ctx),
                   RegionSPC:::.rpt_errata_scatter(ctx, er, "2021")))
      expect_s3_class(p, "ggplot")
    expect_gt(length(RegionSPC:::.rpt_caveats(ctx)), 5)
    expect_length(RegionSPC:::.rpt_caveats(ctx, short = TRUE), 4)
  }
  # legacy bundle: no standard errors, no calibrated register
  lctx <- RegionSPC:::.rpt_context(bb$legacy, "fr")
  expect_null(RegionSPC:::.rpt_tab_se(lctx))
  expect_true(any(grepl("legacy", RegionSPC:::.rpt_caveats(lctx))))
  expect_s3_class(RegionSPC:::.rpt_chart(lctx), "ggplot")
  expect_false("95% margin 2021" %in% names(RegionSPC:::.rpt_tab_regions(
    RegionSPC:::.rpt_context(bb$legacy, "en"))))
})

test_that("the regional brief shows the regional totals of the WAEMU bundle", {
  skip_if_not_installed("yaml")
  b <- read_bundle(system.file("extdata", "waemu_bundle_corrected.rds",
                               package = "RegionSPC"))
  tot <- b$mplpms$regional$totals
  expect_false(is.null(tot))
  expect_setequal(unique(tot$parameter),
                  c("mu1", "mu2", "sigma1", "sigma2", "theta"))
  ctx <- RegionSPC:::.rpt_context(b, "en", country = "BFA", region = "Sahel")
  d <- RegionSPC:::.rpt_tab_region_effects(ctx)
  expect_equal(nrow(d), 5)
  rid <- b$units$region_id[b$units$country == "BFA" &
                             b$units$region == "Sahel"]
  th <- tot[tot$parameter == "theta" & tot$region_id == rid, ]
  expect_identical(d[[2]][5], RegionSPC:::.num(ctx, th$total, 3))
  # without totals (bundles saved before 0.1.0) the raw MRF effect is used
  b$mplpms$regional$totals <- NULL
  ctx <- RegionSPC:::.rpt_context(b, "en", country = "BFA", region = "Sahel")
  ef <- b$mplpms$regional$effects
  th <- ef[ef$parameter == "theta" & ef$region_id == rid, ]
  expect_identical(RegionSPC:::.rpt_tab_region_effects(ctx)[[2]][5],
                   RegionSPC:::.num(ctx, th$estimate, 3))
})

test_that("Quarto is found", {
  skip_on_cran()
  skip_if_not_installed("quarto")
  old <- Sys.getenv("QUARTO_PATH", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("QUARTO_PATH") else
    Sys.setenv(QUARTO_PATH = old))
  Sys.setenv(QUARTO_PATH = file.path(tempdir(), "no-quarto.exe"))
  q <- RegionSPC:::.quarto_bin()
  skip_if(is.null(q), "Quarto is not installed")
  expect_true(file.exists(q))
})

test_that("render_report() checks its arguments", {
  skip_on_cran()
  skip_if_not(quarto_ok(), "Quarto is not available")
  b <- pipe_bundles()$corrected
  od <- tempfile("rep")
  expect_error(render_report(b, "national", output_dir = od), "country")
  expect_error(render_report(b, "regional_brief", output_dir = od), "region")
  expect_error(render_report(b, "errata", output_dir = od), "legacy_bundle")
  expect_error(render_report(list(), "bloc", output_dir = od), "spc_bundle")
  expect_error(render_report(b, "regional_brief", output_dir = od,
                             params = list(region = "Atlantis")),
               "Unknown region")
})

render_one <- function(type, lang, format = "html") {
  bb <- pipe_bundles()
  od <- file.path(tempdir(), "regionspc-reports")
  f <- render_report(bb$corrected, type, lang, format, output_dir = od,
                     params = list(country = "C02", region = "Region 7"),
                     legacy_bundle = if (type == "errata") bb$legacy)
  expect_true(file.exists(f))
  expect_gt(file.size(f), 1e4)
  expect_gt(attr(f, "seconds"), 0)
  f
}

html_text <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"),
                               collapse = "\n")

test_that("every report type renders to html in English and French", {
  skip_on_cran()
  skip_if_not(quarto_ok(), "Quarto is not available")
  expect_heading <- function(f, x) expect_true(grepl(x, html_text(f),
                                                     fixed = TRUE),
                                               info = paste(basename(f), x))
  f <- render_one("bloc", "en")
  expect_heading(f, "Key messages")
  expect_heading(f, "Register of flagged regions")
  expect_heading(f, "Region 7")
  expect_gte(lengths(regmatches(html_text(f),
                                gregexpr("data:image/png", html_text(f)))), 6)
  f <- render_one("bloc", "fr")
  expect_heading(f, "Messages cl\u00e9s")
  expect_heading(f, "lang=\"fr\"")
  f <- render_one("national", "en")
  expect_heading(f, "Country C02: national monitoring report")
  f <- render_one("national", "fr")
  expect_heading(f, "Indices nationaux")
  f <- render_one("regional_brief", "en")
  expect_heading(f, "Region 7 (Country C02)")
  f <- render_one("regional_brief", "fr")
  expect_heading(f, "Instruments associ\u00e9s")
  f <- render_one("errata", "en")
  expect_heading(f, "Sources of the differences")
  expect_heading(f, "foster0")
  f <- render_one("errata", "fr")
  expect_heading(f, "Origine des \u00e9carts")
  f <- render_one("technical", "en")
  expect_heading(f, "Monte Carlo evidence")
  f <- render_one("technical", "fr")
  expect_heading(f, "R\u00e9sultats de Monte-Carlo")
})

test_that("bloc and regional briefs render to docx", {
  skip_on_cran()
  skip_if_not(quarto_ok(), "Quarto is not available")
  for (x in list(c("bloc", "en"), c("regional_brief", "fr"))) {
    f <- render_one(x[1], x[2], "docx")
    expect_match(f, "[.]docx$")
    # a docx file is a zip archive holding word/document.xml
    z <- utils::unzip(f, list = TRUE)
    expect_true("word/document.xml" %in% z$Name)
    expect_true(any(grepl("^word/media/", z$Name)))
  }
})

test_that("render_report() passes the session's library paths to Quarto (P10)", {
  skip_if_not_installed("quarto")
  skip_if_not_installed("yaml")
  skip_if_not_installed("knitr")
  skip_if_not_installed("rmarkdown")
  b <- pipe_bundles()$corrected
  lib <- file.path(tempdir(), "regionspc-fake-lib")
  dir.create(lib, showWarnings = FALSE)
  withr_lib <- .libPaths()
  on.exit(.libPaths(withr_lib), add = TRUE)
  .libPaths(c(lib, withr_lib))
  old <- Sys.getenv(c("R_LIBS", "REGIONSPC_SRC"), unset = NA)
  prev_lib <- if (.Platform$OS.type == "windows") "C:/previous/lib" else "/previous/lib"
  Sys.setenv(R_LIBS = prev_lib)
  on.exit(RegionSPC:::.restore_env(old), add = TRUE)
  seen <- NULL
  local_mocked_bindings(.quarto_bin = function() "quarto")
  local_mocked_bindings(
    quarto_render = function(input, output_format, ...) {
      seen <<- Sys.getenv(c("R_LIBS", "REGIONSPC_SRC", "QUARTO_PATH"))
      writeLines(strrep("x", 100), sub("[.]qmd$", ".html", input))
      invisible()
    }, .package = "quarto")
  q_before <- Sys.getenv("QUARTO_PATH", unset = NA)
  f <- render_report(b, "bloc", output_dir = tempfile("rep"))
  expect_true(file.exists(f))
  libs <- strsplit(seen[["R_LIBS"]], .Platform$path.sep, fixed = TRUE)[[1]]
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  # the session's library paths come first, in order, then the old R_LIBS
  expect_equal(libs[seq_along(.libPaths())], norm(.libPaths()))
  expect_identical(libs[1], norm(lib))
  expect_true(prev_lib %in% libs)
  expect_identical(seen[["QUARTO_PATH"]], "quarto")
  # restored after the call
  expect_identical(Sys.getenv("R_LIBS"), prev_lib)
  expect_identical(Sys.getenv("QUARTO_PATH", unset = NA), q_before)
  # .report_r_libs() drops duplicates and empty entries
  Sys.setenv(R_LIBS = "")
  r <- RegionSPC:::.report_r_libs(c(lib, lib))
  expect_identical(r, norm(lib))
})
