# Builds the bundled `waemu_regions` layer (103 WAEMU monitoring regions)
# from openly licensed boundaries, replacing the GADM 3.6 derived layer
# (GADM forbids redistribution). Run from the package root with
#   REGIONSPC_THIRD_PARTY=<folder> Rscript data-raw/waemu_regions_open.R
# The folder holds the files listed in geoboundaries/geoboundaries_manifest.csv
# and naturalearth/ne_10m_admin1_NER.geojson. See inst/COPYRIGHTS.
#
# Sources (all ADM1 except Cote d'Ivoire, monitored at ADM2):
#   geoBoundaries gbOpen (Runfola et al. 2020): BEN, BFA, GNB, MLI, SEN, TGO
#     ADM1 and CIV ADM2 (simplified layers);
#   Natural Earth 10m admin-1 (public domain): NER. The geoBoundaries NER
#     ADM1 layer has 6 units (Tahoua/Agadez and Zinder/Diffa merged).
#
# Steps:
#   1. read the layers; match every feature to a monitoring region through
#      the explicit name crosswalk `xw` below (exact string match, no fuzzy
#      matching); stop if a feature is unmatched or a region is not matched
#      exactly once;
#   2. union the features of each region (bloc merges);
#   3. make the borders between countries consistent: fill the gaps
#      between member countries and resolve their overlaps (closing of the
#      outline, then mapshaper -clean), see below;
#   4. simplify with rmapshaper (keep_shapes = TRUE, shared borders kept),
#      st_make_valid(), and check validity, the absence of overlaps and the
#      cross-border contiguities.

suppressMessages(library(sf))
tp <- Sys.getenv("REGIONSPC_THIRD_PARTY",
  "05_Data-and-results/third_party")
keep <- as.numeric(Sys.getenv("REGIONSPC_KEEP", "0.25"))

old_s2 <- sf_use_s2(FALSE)

# ---- 1. explicit name crosswalk ---------------------------------------------
# layer: source file key; name: feature name in the layer (`shapeName` for
# geoBoundaries, `name` for Natural Earth); region_id: monitoring region
# (waemu_crosswalk$region_id); required: FALSE for names of units that the
# survey merged into another region and that the current layers do not
# contain (they are mapped if a later release of a layer splits them out).
xw <- read.csv(text = '
layer,name,region_id,required,note
CIV2,District Autonome D\'Abidjan,1,TRUE,Abidjan autonomous district
CIV2,Haut-Sassandra,2,TRUE,
CIV2,Poro,3,TRUE,
CIV2,Gbeke,4,TRUE,
CIV2,Indenie-Djuablin,5,TRUE,
CIV2,Tonkpi,6,TRUE,
CIV2,District Autonome De Yamoussoukro,7,TRUE,Yamoussoukro autonomous district
CIV2,Gontougo,8,TRUE,
CIV2,San Pedro,9,TRUE,San-Pedro
CIV2,Kabadougou,10,TRUE,
CIV2,N\'Zi,11,TRUE,
CIV2,Marahoue,12,TRUE,
CIV2,Sud-Comoe,13,TRUE,Sud Comoe
CIV2,Worodougou,14,TRUE,
CIV2,Loh-Djiboua,15,TRUE,
CIV2,Agneby-Tiassa,16,TRUE,
CIV2,Goh,17,TRUE,
CIV2,Cavally,18,TRUE,
CIV2,Bafing,19,TRUE,
CIV2,Bagoue,20,TRUE,
CIV2,Belier,21,TRUE,
CIV2,Bere,22,TRUE,
CIV2,Bounkani,23,TRUE,
CIV2,Folon,24,TRUE,
CIV2,Gbokle,25,TRUE,
CIV2,Grands Ponts,26,TRUE,
CIV2,Guemon,27,TRUE,
CIV2,Hambol,28,TRUE,
CIV2,Iffou,29,TRUE,
CIV2,Me,30,TRUE,La Me
CIV2,Nawa,31,TRUE,
CIV2,Tchologo,32,TRUE,
CIV2,Moronou,33,TRUE,
BEN,Alibori,34,TRUE,
BEN,Atakora,35,TRUE,
BEN,Atlanique,36,TRUE,Atlantique (misspelt in the layer)
BEN,Borgou,37,TRUE,
BEN,Collines,38,TRUE,
BEN,Kouffo,39,TRUE,
BEN,Donga,40,TRUE,
BEN,Littoral,41,TRUE,
BEN,Mono,42,TRUE,
BEN,Oueme,43,TRUE,
BEN,Plateau,44,TRUE,
BEN,Zou,45,TRUE,
BFA,Boucle du Mouhoun,46,TRUE,
BFA,Cascades,47,TRUE,
BFA,Centre,48,TRUE,
BFA,Centre-Est,49,TRUE,
BFA,Centre-Nord,50,TRUE,
BFA,Centre-Ouest,51,TRUE,
BFA,Centre-Sud,52,TRUE,
BFA,Est,53,TRUE,
BFA,Hauts-Bassins,54,TRUE,Haut-Bassins in the survey
BFA,Nord,55,TRUE,
BFA,Plateau Central,56,TRUE,Plateau-Central
BFA,Sahel,57,TRUE,
BFA,Sud-Ouest,58,TRUE,
GNB,Tombali,59,TRUE,
GNB,Quinara,60,TRUE,
GNB,Oio,61,TRUE,
GNB,Biombo,62,TRUE,
GNB,Bolama,63,TRUE,Bolama-Bijagos islands
GNB,Bafat\u00e1,64,TRUE,
GNB,Gabu,65,TRUE,Gabu (Gabu with accent in the survey)
GNB,Cacheu,66,TRUE,
GNB,Bissau,67,TRUE,Bissau autonomous sector
MLI,Kayes,68,TRUE,
MLI,Koulikouro,69,TRUE,Koulikoro (misspelt in the layer)
MLI,Sikasso,70,TRUE,
MLI,Segou,71,TRUE,
MLI,Mopti,72,TRUE,
MLI,Tombouctou,73,TRUE,Timbuktu; includes Taoudenit (survey code 10)
MLI,Taoudenit,73,FALSE,merged into Timbuktu by the survey; not in the layer
MLI,Taoudeni,73,FALSE,merged into Timbuktu by the survey; not in the layer
MLI,Gao,74,TRUE,includes Menaka (survey code 11)
MLI,Menaka,74,FALSE,merged into Gao by the survey; not in the layer
MLI,Kidal,75,TRUE,
MLI,Bamako,76,TRUE,Bamako district
NER,Agadez,77,TRUE,
NER,Diffa,78,TRUE,
NER,Dosso,79,TRUE,Dossa in geoBoundaries NER (not used)
NER,Maradi,80,TRUE,
NER,Tahoua,81,TRUE,
NER,Tillab\u00e9ri,82,TRUE,Tillabery; Tillaberi in geoBoundaries NER (not used)
NER,Zinder,83,TRUE,
NER,Niamey,84,TRUE,
SEN,Dakar,85,TRUE,
SEN,Ziguinchor,86,TRUE,
SEN,Diourbel,87,TRUE,
SEN,Saint Louis,88,TRUE,Saint-Louis
SEN,Tambacounda,89,TRUE,
SEN,Kaolack,90,TRUE,
SEN,Thies,91,TRUE,
SEN,Louga,92,TRUE,
SEN,Fatick,93,TRUE,
SEN,Kolda,94,TRUE,
SEN,Matam,95,TRUE,
SEN,Kaffrine,96,TRUE,
SEN,Kedougou,97,TRUE,
SEN,Sedhiou,98,TRUE,
TGO,Maritime Region,99,TRUE,Maritime; includes Lome commune (survey code 6)
TGO,Lome,99,FALSE,merged into Maritime by the survey; not in the layer
TGO,Golfe,99,FALSE,merged into Maritime by the survey; not in the layer
TGO,Plateaux Region,100,TRUE,
TGO,Centrale Region,101,TRUE,
TGO,Kara Region,102,TRUE,
TGO,Savanes Region,103,TRUE,
', stringsAsFactors = FALSE, strip.white = TRUE, encoding = "UTF-8")
# read.csv() keeps the \u escapes literally; decode them
xw$name <- vapply(xw$name, function(s)
  eval(parse(text = paste0('"', gsub('"', '\\\\"', s), '"'))), "")
xw$name <- enc2utf8(xw$name)

layers <- data.frame(
  layer = c("BEN", "BFA", "CIV2", "GNB", "MLI", "SEN", "TGO", "NER"),
  iso = c("BEN", "BFA", "CIV", "GNB", "MLI", "SEN", "TGO", "NER"),
  file = c(sprintf("geoboundaries/geoBoundaries-%s-ADM1_simplified.geojson",
                   c("BEN", "BFA")),
           "geoboundaries/geoBoundaries-CIV-ADM2_simplified.geojson",
           sprintf("geoboundaries/geoBoundaries-%s-ADM1_simplified.geojson",
                   c("GNB", "MLI", "SEN", "TGO")),
           "naturalearth/ne_10m_admin1_NER.geojson"),
  name_col = c(rep("shapeName", 7), "name"), stringsAsFactors = FALSE)

# monitoring-region keys, as in the current layer
data_env <- new.env()
load("data/waemu_crosswalk.rda", envir = data_env)
cw <- data_env$waemu_crosswalk
key <- cw[!duplicated(cw$region_id), c("region_id", "region", "admin1", "country")]
key <- key[order(key$region_id), ]
cnames <- c(BEN = "Benin", BFA = "Burkina Faso", CIV = "C\u00f4te d'Ivoire",
            GNB = "Guinea-Bissau", MLI = "Mali", NER = "Niger",
            SEN = "Senegal", TGO = "Togo")
key$country_name <- unname(cnames[key$country])
stopifnot(identical(key$region_id, 1:103))

feat <- do.call(rbind, lapply(seq_len(nrow(layers)), function(i) {
  x <- st_read(file.path(tp, layers$file[i]), quiet = TRUE)
  x <- st_transform(x, 4326)
  nm <- enc2utf8(as.character(x[[layers$name_col[i]]]))
  st_sf(layer = layers$layer[i], iso = layers$iso[i], name = nm,
        geometry = st_geometry(x))
}))

# ---- matching (fails loudly) ----------------------------------------------
fk <- paste(feat$layer, feat$name, sep = "|")
xk <- paste(xw$layer, xw$name, sep = "|")
stopifnot(!anyDuplicated(xk))
m <- match(fk, xk)
if (anyNA(m))
  stop("Features with no crosswalk entry: ",
       paste(fk[is.na(m)], collapse = "; "), call. = FALSE)
feat$region_id <- xw$region_id[m]
n_req <- vapply(which(xw$required), function(r) sum(m == r), 1L)
if (any(n_req != 1L))
  stop("Required crosswalk names not matched exactly once: ",
       paste(xk[xw$required][n_req != 1L], collapse = "; "), call. = FALSE)
req_per_region <- table(factor(xw$region_id[xw$required], levels = 1:103))
if (any(req_per_region != 1L))
  stop("Regions without exactly one required name: ",
       paste(names(req_per_region)[req_per_region != 1L], collapse = ", "),
       call. = FALSE)
n_reg <- table(factor(feat$region_id, levels = 1:103))
if (any(n_reg == 0L))
  stop("Monitoring regions with no feature: ",
       paste(names(n_reg)[n_reg == 0L], collapse = ", "), call. = FALSE)
# country of the feature must be the country of its region
bad <- feat$iso != key$country[feat$region_id]
if (any(bad)) stop("Country mismatch: ", paste(fk[bad], collapse = "; "))
merged <- xw[!xw$required & xk %in% fk, ]
cat("Features:", nrow(feat), "| regions:", length(unique(feat$region_id)),
    "| merged names present in the layers:", nrow(merged), "\n")

# ---- 2. union by region ---------------------------------------------------
feat <- st_make_valid(feat)
geo <- lapply(1:103, function(r) st_union(st_geometry(feat)[feat$region_id == r]))
rg <- st_sf(key, geometry = do.call(c, geo))
rg <- st_make_valid(rg)
rg$geometry <- st_cast(st_collection_extract(st_geometry(rg), "POLYGON"),
                       "MULTIPOLYGON")

# ---- 3. consistent cross-border topology ------------------------------------
# The layers of neighbouring countries come from different sources, so their
# common borders overlap (up to about 850 km2 along Burkina Faso-Niger) and
# leave gaps, and GEOS queen contiguity finds no cross-border neighbour at
# all.
# 3a. Gaps open at one end (e.g. the 150 m strip along the Niger river
#     between Alibori and Dosso, open towards Nigeria) are found by a
#     morphological closing of the bloc outline with radius `close_deg`
#     (planar, in degrees). Each piece of (closing - outline) that touches
#     regions of two or more countries is labelled with the touching region
#     that it overlaps most once grown by 1e-5 degrees (a proxy for the
#     longest shared border). Pieces touching one country only (coastal
#     inlets, borders with non-member countries) are dropped, so the outline
#     of the bloc changes only along borders between member countries.
# 3b. mapshaper's -clean command (bundled with rmapshaper; called through
#     its internal ms_sf() because rmapshaper exports no ms_clean()) snaps
#     vertices closer than `snap_deg`, assigns each overlap to one of the
#     overlapping regions and fills enclosed gaps smaller than `gap_km2` with
#     the neighbouring region that shares the longest border; -dissolve2
#     then merges the labelled gap pieces into their regions.
close_deg <- 0.005   # about 550 m
snap_deg <- 0.0005   # about 55 m
gap_km2 <- 500
U <- st_union(st_geometry(rg))
closed <- suppressWarnings(st_buffer(st_buffer(U, close_deg, nQuadSegs = 8),
                                     -close_deg, nQuadSegs = 8))
gp <- st_cast(suppressWarnings(st_collection_extract(st_difference(closed, U),
                                                     "POLYGON")), "POLYGON")
gb <- suppressWarnings(st_buffer(gp, 1e-5, nQuadSegs = 2))
hit <- st_intersects(gb, rg)
n_ctry <- vapply(hit, function(h) length(unique(rg$country[h])), 1L)
use <- which(n_ctry >= 2)
gap_id <- vapply(use, function(j) {
  h <- hit[[j]]
  a <- as.numeric(st_area(st_intersection(gb[j], st_geometry(rg)[h])))
  rg$region_id[h][which.max(a)]
}, 1L)
cat("Cross-border gap pieces:", length(use), "of", length(gp), "| area",
    round(sum(as.numeric(st_area(st_transform(gp[use], "ESRI:102022")))) / 1e6),
    "km2\n")
lay <- rbind(rg[, "region_id"], st_sf(region_id = gap_id, geometry = gp[use]))
cl <- rmapshaper:::ms_sf(lay, sprintf(
  "-clean gap-fill-area=%dkm2 snap-interval=%s -dissolve2 region_id",
  gap_km2, snap_deg))
cl <- cl[order(cl$region_id), ]
stopifnot(nrow(cl) == 103, identical(as.integer(cl$region_id), 1:103))
ratio <- as.numeric(st_area(st_transform(cl, "ESRI:102022"))) /
  as.numeric(st_area(st_transform(rg, "ESRI:102022")))
cat("Area after cleaning / before: min", round(min(ratio), 4), "max",
    round(max(ratio), 4), "\n")
stopifnot(all(abs(ratio - 1) < 0.05))
rg <- st_sf(key, geometry = st_geometry(cl))

# ---- 4. simplify, validate, check -----------------------------------------
simp <- rmapshaper::ms_simplify(rg, keep = keep, keep_shapes = TRUE,
                                snap = TRUE)
simp <- st_make_valid(simp)
simp$geometry <- st_cast(st_collection_extract(st_geometry(simp), "POLYGON"),
                         "MULTIPOLYGON")
stopifnot(nrow(simp) == 103, all(st_is_valid(simp)),
          identical(as.integer(simp$region_id), 1:103))
ov <- st_relate(simp, pattern = "2********")
ov <- lapply(seq_along(ov), function(i) setdiff(ov[[i]], i))
if (sum(lengths(ov)))
  stop(sum(lengths(ov)) / 2, " pairs of regions overlap after simplification")
q <- st_relate(simp, pattern = "F***T****")
pairs <- unique(do.call(rbind, lapply(seq_along(q), function(i)
  if (length(q[[i]])) cbind(i, q[[i]]))))
cp <- unique(apply(pairs, 1, function(p)
  paste(sort(simp$country[p]), collapse = "-")))
cross <- sort(cp[vapply(strsplit(cp, "-"), function(s) s[1] != s[2], TRUE)])
expected <- c("BEN-BFA", "BEN-NER", "BEN-TGO", "BFA-CIV", "BFA-MLI", "BFA-NER",
              "BFA-TGO", "CIV-MLI", "GNB-SEN", "MLI-NER", "MLI-SEN")
if (!setequal(cross, expected))
  stop("Cross-border contiguities differ from the expected country pairs: ",
       paste(setdiff(union(cross, expected), intersect(cross, expected)),
             collapse = ", "), call. = FALSE)
cat("Regions without a queen neighbour:", sum(lengths(q) == 0), "\n")
stopifnot(any(q[[34]] == 79))   # Alibori-Dosso, the narrowest border gap
cat("Queen links:", nrow(pairs) / 2, "| cross-border pairs:", length(cross),
    "\n")

waemu_regions <- st_sf(
  region_id = as.integer(simp$region_id), region = enc2utf8(simp$region),
  admin1 = enc2utf8(simp$admin1), country = simp$country,
  country_name = enc2utf8(simp$country_name),
  geometry = st_geometry(simp))
rownames(waemu_regions) <- NULL
sf_use_s2(old_s2)
print(object.size(waemu_regions), units = "Kb")
save(waemu_regions, file = "data/waemu_regions.rda", compress = "xz")
cat("data/waemu_regions.rda:", file.size("data/waemu_regions.rda"), "bytes\n")
