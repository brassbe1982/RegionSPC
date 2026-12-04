p3_tabs <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      p <- p3_profile()
      ix <- c("atkinson", "gini", "watts", "sen", "fgt0", "fgt1")
      cache <<- list(region = spc_indices(p, indices = ix),
                     country = spc_indices(p, by = "country", indices = ix))
    }
    cache
  }
})

test_that("national geometry dissolves regions by country", {
  nat <- bloc_geometry_national()
  expect_s3_class(nat, "sf")
  expect_equal(nrow(nat), 8)
  expect_setequal(nat$country, unique(waemu_regions$country))
  expect_true("name" %in% names(nat))
})

test_that("plot_spc_map returns ggplot objects with the expected layers", {
  tabs <- p3_tabs()
  m <- plot_spc_map(tabs$region, "gini", profile = c(2018, 2021))
  expect_true(inherits(m, "ggplot"))
  expect_equal(geoms(m), "GeomSf")
  expect_s3_class(m$facet, "FacetWrap")
  expect_match(m$labels$subtitle, "Centre line \\(mean of the 51 regions\\)")
  mo <- plot_spc_map(tabs$region, "fgt0", profile = "change", signals = TRUE,
                     labels = TRUE)
  expect_equal(geoms(mo), c("GeomSf", "GeomSf", "GeomText"))
  expect_match(mo$labels$subtitle, "Reference value: 0")
  # flagged regions are those with S3
  s <- spc_signals(tabs$region)
  fl <- mo$layers[[2]]$data
  expect_setequal(fl$region, s$region[s$index == "fgt0" & s$S3 %in% TRUE])
  mn <- plot_spc_map(tabs$country, c("watts", "sen"), profile = 2021,
                     signals = s <- spc_signals(tabs$country), labels = TRUE)
  expect_true(inherits(mn, "ggplot"))
  expect_match(mn$labels$subtitle, "3 countries")
  expect_error(plot_spc_map(tabs$region, "gini", profile = c(2018, "change")),
               "mixed")
  expect_error(plot_spc_map(tabs$region, "gini", profile = 2030), "profile")
  expect_error(plot_spc_map(tabs$region, "gini", level = "country"),
               "region level")
  expect_error(plot_spc_map(tabs$region, "fgt2"), "not available")
  expect_warning(plot_spc_map(tabs$region, "gini",
                              geometry = bloc_geometry()[1:5, ]),
                 "without geometry")
})

test_that("interactive maps are leaflet widgets", {
  skip_if_not_installed("leaflet")
  tabs <- p3_tabs()
  m <- plot_spc_map(tabs$region, "fgt0", profile = 2021, signals = TRUE,
                    interactive = TRUE)
  expect_s3_class(m, "leaflet")
  expect_error(plot_spc_map(tabs$region, c("fgt0", "gini"), profile = 2021,
                            interactive = TRUE), "one index")
})

test_that("control chart, funnel and register plots", {
  tabs <- p3_tabs()
  s <- spc_signals(tabs$region)
  cc <- plot_control_chart(s, "fgt0", 2021)
  expect_true(inherits(cc, "ggplot"))
  expect_equal(geoms(cc), c("GeomHline", "GeomErrorbar", "GeomPoint",
                            "GeomPoint"))
  expect_s3_class(cc$facet, "FacetGrid")
  cg <- plot_control_chart(s, "gini", "change")
  expect_true(inherits(cg, "ggplot"))
  expect_error(plot_control_chart(s, c("gini", "fgt0")), "one index")
  sl <- suppressMessages(spc_signals(spc_indices(p3_profile(), by = "country",
                                                 legacy = TRUE)))
  cl <- plot_control_chart(sl, "foster1", 2018)
  expect_equal(geoms(cl), c("GeomHline", "GeomPoint"))
  fp <- plot_funnel(tabs$region, "fgt0", 2021)
  expect_true(inherits(fp, "ggplot"))
  expect_true(all(c("GeomHline", "GeomLine", "GeomPoint") %in% geoms(fp)))
  fp2 <- plot_funnel(spc_limits_funnel(s, "gini"), labels = FALSE)
  expect_equal(geoms(fp2), c("GeomHline", "GeomLine", "GeomLine",
                             "GeomPoint"))
  rg <- plot_register(spc_register(s, top_n = 3))
  expect_true(inherits(rg, "ggplot"))
  expect_equal(geoms(rg), c("GeomTile", "GeomText"))
  expect_error(plot_register(s), "spc_register")
})

test_that("Lorenz curves and profile histograms", {
  p <- p3_profile()
  lz <- plot_lorenz(p)
  expect_true(inherits(lz, "ggplot"))
  expect_equal(geoms(lz), c("GeomAbline", "GeomLine"))
  d <- lz$data
  expect_equal(length(unique(d$group)), 2)
  expect_true(all(d$L <= d$p + 1e-12))
  expect_equal(range(d$L), c(0, 1))
  # Gini of the curve data equals gini_index with person weights
  s18 <- p$year == 2018
  expect_equal(d$gini[d$group == "2018"][1],
               gini_index(p$total[s18] / p$hhsize[s18],
                          p$weight[s18] * p$hhsize[s18]))
  expect_true(inherits(plot_lorenz(p, by = "country", weights = FALSE),
                       "ggplot"))
  expect_error(plot_lorenz(p, by = "zone"), "not in the profile")
  h <- plot_profile_hist(p)
  expect_true(inherits(h, "ggplot"))
  expect_equal(geoms(h), "GeomBar")
  expect_equal(nlevels(h$data$panel), 4)
  h1 <- plot_profile_hist(p, log = FALSE, weights = TRUE)
  expect_equal(nlevels(h1$data$panel), 2)
  expect_error(plot_profile_hist(p, vars = "rent"), "not in the profile")
})

test_that("paper_figures writes the PNG files of Figures 5-20", {
  skip_on_cran()   # several seconds
  tabs <- p3_tabs()
  out <- file.path(tempdir(), "p3_figures")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  res <- paper_figures(indices_corrected = tabs, out_dir = out,
                       figures = c(5, 7, 10, 15), dpi = 40, width = 5,
                       height = 3)
  expect_equal(res$figure, c(5, 7, 10, 15))
  expect_true(all(file.exists(res$file)))
  expect_true(all(basename(dirname(res$file)) == "phase1_corrected"))
  leg <- list(region = spc_indices(p3_profile(), legacy = TRUE))
  res2 <- suppressMessages(paper_figures(indices_legacy = leg, out_dir = out,
                                         figures = c(13, 18), dpi = 40,
                                         width = 5, height = 3))
  expect_equal(res2$figure, 13)   # no national table: Figure 18 skipped
  expect_match(basename(res2$file), "foster0")
  fm <- RegionSPC:::.paper_figure_map(FALSE)
  expect_equal(fm$figure, 5:20)
  expect_error(paper_figures(), "out_dir")
})

# build the full plot (scales, statistics and drawing), where ggplot2 emits
# its data warnings, on a null device
render_quietly <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_warning(ggplot2::ggplotGrob(p))
}

test_that("maps join units to polygons by key, never by row order", {
  tabs <- p3_tabs()
  s <- spc_signals(tabs$region)
  g <- bloc_geometry()
  set.seed(3)
  gs <- g[sample(nrow(g)), ]                 # shuffled geometry rows
  k <- function(d) paste(d$country, d$region, sep = " / ")
  d1 <- plot_spc_map(s, "gini", profile = 2021, geometry = g)$data
  d2 <- plot_spc_map(s, "gini", profile = 2021, geometry = gs)$data
  expect_equal(d2$value[match(k(d1), k(d2))], d1$value)
  # every polygon carries the value of its own unit (NA without data)
  sg <- as.data.frame(s)[s$index == "gini", ]
  expect_equal(d2$value, sg$value_2021[match(k(d2), k(sg))])
  expect_equal(sum(!is.na(d2$value)), nrow(sg))
  # ... and its own polygon
  a2 <- as.numeric(sf::st_area(d2))
  ag <- as.numeric(sf::st_area(g))[match(k(d2), k(g))]
  expect_equal(a2, ag)
  # change maps and national maps too
  dc <- plot_spc_map(s, "fgt0", profile = "change", geometry = gs)$data
  sf0 <- as.data.frame(s)[s$index == "fgt0", ]
  expect_equal(dc$value, sf0$growth[match(k(dc), k(sf0))])
  sn <- spc_signals(tabs$country)
  nat <- bloc_geometry_national()
  dn <- plot_spc_map(sn, "watts", profile = 2018,
                     geometry = nat[rev(seq_len(nrow(nat))), ])$data
  snw <- as.data.frame(sn)[sn$index == "watts", ]
  expect_equal(dn$value, snw$value_2018[match(dn$country, snw$country)])
})

test_that("maps fall back to region names only when they are unambiguous", {
  tabs <- p3_tabs()
  s <- spc_signals(tabs$region)
  g <- bloc_geometry()
  g2 <- g
  g2$country <- tolower(g2$country)          # codes that do not match 'x'
  d <- plot_spc_map(s, "gini", profile = 2021, geometry = g2)$data
  sg <- as.data.frame(s)[s$index == "gini", ]
  expect_equal(d$value, sg$value_2021[match(d$region, sg$region)])
  # a region name shared by two countries cannot be joined by name
  i <- which(g2$country != g2$country[1])[1]
  g3 <- g2
  g3$region[i] <- g3$region[1]
  expect_error(plot_spc_map(s, "gini", profile = 2021, geometry = g3),
               "several countries")
})

test_that("the S3 tick of the control chart agrees with the S3* test", {
  tabs <- p3_tabs()
  s <- spc_signals(tabs$region, fdr = FALSE)
  for (i in c("gini", "fgt0")) {
    cg <- plot_control_chart(s, i, "change")
    d <- cg$data
    si <- as.data.frame(s)[s$index == i, ]
    m <- match(paste(d$country, d$region), paste(si$country, si$region))
    ok <- is.finite(d$ucl)
    expect_true(any(ok))
    # above the tick exactly when the unadjusted one-sided p < alpha
    expect_equal(d$value[ok] > d$ucl[ok], si$p_S3[m][ok] < 0.05)
    expect_equal(d$value[ok] > d$ucl[ok], si$S3cal[m][ok])
  }
  sm <- spc_signals(spc_indices(p3_profile(), indices = "gini",
                                growth = "midpoint"), fdr = FALSE)
  d <- plot_control_chart(sm, "gini", "change")$data
  si <- as.data.frame(sm)
  m <- match(paste(d$country, d$region), paste(si$country, si$region))
  expect_equal(d$value > d$ucl, si$S3cal[m])
})

test_that("every plot renders without warnings in both modes", {
  skip_on_cran()   # renders about 40 plots
  p <- p3_profile()
  ix <- c("atkinson", "gini", "watts", "sen", "fgt0", "fgt1")
  for (leg in c(FALSE, TRUE)) {
    tr <- if (leg) spc_indices(p, legacy = TRUE) else
      spc_indices(p, indices = ix)
    tc <- if (leg) spc_indices(p, by = "country", legacy = TRUE) else
      spc_indices(p, by = "country", indices = ix)
    sr <- suppressMessages(spc_signals(tr))
    sc <- suppressMessages(spc_signals(tc))
    for (i in if (leg) c("Gini", "foster1") else c("gini", "fgt0")) {
      yrs <- attr(sr, "years")
      render_quietly(plot_spc_map(sr, i, profile = yrs, signals = sr))
      render_quietly(plot_spc_map(sr, i, profile = "change", signals = sr))
      render_quietly(plot_spc_map(sc, i, profile = yrs, signals = sc,
                                  labels = TRUE))
      render_quietly(plot_spc_map(sc, i, profile = "change", signals = sc,
                                  labels = TRUE))
      render_quietly(plot_control_chart(sr, i, 2021))
      render_quietly(plot_control_chart(sr, i, "change"))
      render_quietly(plot_control_chart(sc, i, 2018))
      render_quietly(plot_funnel(tr, i, 2021))
    }
    render_quietly(plot_register(spc_register(sr, top_n = 5)))
    render_quietly(plot_register(spc_register(sr, top_n = NULL)))
  }
  render_quietly(plot_lorenz(p))
  render_quietly(plot_lorenz(p, by = "country", weights = FALSE))
  render_quietly(plot_profile_hist(p))
  render_quietly(plot_profile_hist(p, log = FALSE, weights = TRUE))
})
