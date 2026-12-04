test_that("bundled WAEMU geometry has 103 regions and is small", {
  g <- bloc_geometry()
  expect_s3_class(g, "sf")
  expect_equal(nrow(g), 103)
  expect_equal(g$region_id, 1:103)
  expect_named(waemu_regions, c("region_id", "region", "admin1", "country",
                                "country_name", "geometry"))
  expect_true(all(sf::st_is_valid(waemu_regions)))
  key <- waemu_crosswalk[!duplicated(waemu_crosswalk$region_id), ]
  expect_equal(waemu_regions$region, key$region[match(1:103, key$region_id)])
  expect_lt(as.numeric(utils::object.size(waemu_regions)), 1e6)
  # no two regions overlap (open layer cleaned along national borders)
  ov <- suppressMessages(sf::st_relate(waemu_regions, pattern = "2********"))
  expect_true(all(lengths(ov) == 1))
})

test_that("bloc_geometry() sources: open, user sf, legacy polys", {
  expect_error(bloc_geometry(source = "legacy_polys"), "not distributed")
  spec2 <- bloc_waemu(); spec2$name <- "Other"
  expect_error(bloc_geometry(spec2), "Supply 'regions'|WAEMU only")
  expect_error(bloc_geometry(spec2, source = "open"), "WAEMU only")
  # a user layer matched by name, or by a region_id column
  u <- waemu_regions[5:7, ]
  g1 <- bloc_geometry(regions = u, check = FALSE)
  expect_equal(g1$region_id, 5:7)
  u2 <- sf::st_sf(region_id = u$region_id, geometry = sf::st_geometry(u))
  g2 <- bloc_geometry(regions = u2, check = FALSE, source = "user")
  expect_equal(g2$region, u$region)
  expect_error(bloc_geometry(regions = u2[, 0], check = FALSE), "not in")
  expect_warning(bloc_geometry(regions = u), "no geometry")
  # legacy polys are relabelled by location
  pl <- polys_from_sf(bloc_geometry()[1:4, ])
  names(pl) <- rev(names(pl))
  gl <- bloc_geometry(polys = pl, source = "legacy_polys", check = FALSE)
  expect_true(all(polys_audit(polys_from_sf(gl))$match))
  expect_warning(gk <- bloc_geometry(polys = pl, source = "legacy_polys",
                                     relabel = FALSE, check = FALSE),
                 "scrambled")
  expect_false(all(polys_audit(polys_from_sf(gk))$match))
  pl2 <- pl; pl2[[2]] <- pl2[[1]]
  expect_error(bloc_geometry(polys = pl2, source = "legacy_polys",
                             check = FALSE), "one to one")
})

test_that("sf_from_polys() reads nested rings as holes (even-odd rule)", {
  sq <- function(a, b) cbind(c(a, b, b, a, a), c(a, a, b, b, a))
  pl <- list("1" = rbind(sq(0, 10), c(NA, NA), sq(4, 6)), "2" = sq(4, 6))
  g <- sf_from_polys(pl, crs = NA_character_)
  expect_equal(as.numeric(sf::st_area(g)), c(96, 4))
  a <- region_adjacency(sf::st_sf(region_id = 1:2, country = "X",
                                  geometry = sf::st_geometry(g)))
  expect_equal(a$xt$nb[["1"]], 2L)
})

test_that("adjacency types return nb lists and mgcv xt", {
  g <- bloc_geometry()
  for (t in c("queen", "rook", "within_country", "distance", "knn")) {
    a <- region_adjacency(g, t, k = 3)
    expect_s3_class(a, "spc_adjacency")
    expect_s3_class(a$nb, "nb")
    expect_length(a$nb, 103)
    expect_equal(names(a$xt), "nb")
    expect_equal(names(a$xt$nb), as.character(1:103))
    # symmetric
    nb <- a$xt$nb
    sym <- all(vapply(seq_along(nb), function(i)
      all(vapply(nb[[i]], function(j) i %in% nb[[j]], TRUE)), TRUE))
    expect_true(sym, label = t)
  }
  q <- region_adjacency(g, "queen")
  wc <- region_adjacency(g, "within_country")
  expect_true(all(mapply(function(a, b) all(b %in% a), q$xt$nb, wc$xt$nb)))
  expect_lt(sum(lengths(wc$xt$nb)), sum(lengths(q$xt$nb)))
  # Abidjan (1) borders Sud Comoe (13), Agneby-Tiassa (16), Grands Ponts (26), La Me (30)
  expect_setequal(q$xt$nb[["1"]], c(13L, 16L, 26L, 30L))
  # Bolama (63): the OpenStreetMap-based layer extends the region over the
  # channel to Quinara (60), so it is no longer an island (it was on GADM)
  expect_length(q$islands, 0)
  expect_equal(q$xt$nb[["63"]], 60L)
  expect_equal(sum(lengths(q$xt$nb)) / 2, 234)
  # links across all 11 national borders shared by member countries
  e <- do.call(rbind, lapply(seq_along(q$xt$nb), function(i)
    cbind(g$country[i], g$country[q$xt$nb[[i]]])))
  e <- e[e[, 1] < e[, 2], , drop = FALSE]
  expect_setequal(unique(paste(e[, 1], e[, 2])),
    c("BEN BFA", "BEN NER", "BEN TGO", "BFA CIV", "BFA MLI", "BFA NER",
      "BFA TGO", "CIV MLI", "GNB SEN", "MLI NER", "MLI SEN"))
  expect_true(79L %in% q$xt$nb[["34"]])   # Alibori-Dosso, across the Niger
  expect_output(print(q), "spc_adjacency")
  if (requireNamespace("spdep", quietly = TRUE)) {
    expect_true(inherits(spdep::nb2listw(q$nb, zero.policy = TRUE), "listw"))
  }
})

test_that("polys route reproduces the mgcv polys xt", {
  g <- bloc_geometry()[1:6, ]
  pl <- polys_from_sf(g)
  a <- region_adjacency(g, "polys", polys = pl)
  expect_identical(a$xt$polys, pl[as.character(g$region_id)])
  back <- sf_from_polys(pl)
  expect_equal(nrow(back), 6)
  au <- polys_audit(pl, bloc_geometry())
  expect_true(all(au$match))
  expect_no_warning(region_adjacency(g, "polys", polys = pl))
  names(pl) <- rev(names(pl))
  expect_false(all(polys_audit(pl, bloc_geometry())$match))
  # a mislabelled list is flagged where mgcv or a map would use it (A9)
  expect_warning(region_adjacency(g, "polys", polys = pl), "polys_audit")
  expect_warning(bloc_geometry(polys = pl, check = FALSE), "scrambled")
  expect_no_warning(gp <- bloc_geometry(polys = polys_from_sf(bloc_geometry())))
  expect_equal(nrow(gp), 103)
})

test_that("legacy WAEMU.polys: route reproducible and labels audited", {
  f <- derived_file("WAEMU_polys_legacy.rds")
  skip_if_not(file.exists(f), "legacy polys not available")
  pl <- readRDS(f)
  expect_warning(a <- region_adjacency(bloc_geometry(), "polys", polys = pl),
                 "98 of 103")
  expect_identical(a$xt$polys, pl[as.character(1:103)])
  au <- polys_audit(pl)
  # the legacy list is in GADM file order, not region_2 order (finding A9)
  expect_equal(sum(au$match), 5)
  expect_setequal(au$name[au$match], c("1", "34", "43", "62", "85"))
  # mgcv's graph (pol2nb on the list, read by name) versus true contiguity
  edges <- function(nb) {
    e <- do.call(rbind, lapply(seq_along(nb), function(i)
      if (length(nb[[i]])) cbind(i, nb[[i]])))
    unique(paste(pmin(e[, 1], e[, 2]), pmax(e[, 1], e[, 2])))
  }
  leg <- lapply(a$nb, function(v) v[v > 0])
  tru <- region_adjacency(bloc_geometry())$xt$nb
  expect_equal(length(edges(tru)), 234)
  expect_equal(length(intersect(edges(leg), edges(tru))), 31)
  # the exact legacy (GADM) layer is rebuilt from the user-supplied list,
  # relabelled by location: queen contiguity on it has the 231 GADM links
  gl <- bloc_geometry(polys = pl, source = "legacy_polys")
  expect_equal(nrow(gl), 103)
  expect_true(all(polys_audit(polys_from_sf(gl))$match))
  ql <- region_adjacency(gl)
  expect_equal(length(edges(ql$xt$nb)), 231)
  expect_equal(ql$islands, "63")
  expect_equal(length(intersect(edges(ql$xt$nb), edges(tru))), 230)
})
