# ==============================================================================
# 24_map_layers.R   (code/20_clubes/)
# Builds, once, the map layers used by the maps of the clubs (Quarto report and
# paper figures). Heavy geometry work is done here so that maps render fast.
# ==============================================================================
#
# INPUTS (bucket)
#   raw/districts/INE_distritos_<reference_year>.gpkg  district boundaries of the
#                                                      reference edition (2011)
#   intermediate/atlas.parquet                          urban municipalities and areas
#   intermediate/adrh_demog.parquet                     population by district (ADRH)
#
# OUTPUT (bucket)
#   processed/geo/map_layers.gpkg, layers:
#     districts      dist_key, mun_key, urban_area (simplified boundaries)
#     municipalities mun_key, urban_area
#     provinces      prov (background and borders)
#     areas          urban_area, population, pop_year (union of ALL municipalities
#                    of the area in the Atlas, not only those with Idealista data)
#     area_points    one point inside each area, with its population (for
#                    proportional symbols)
#     canary_box     frame drawn around the Canary Islands
#
# PROJECTION AND CANARY ISLANDS
#   Everything is in ETRS89 / UTM 30N (EPSG:25830). The Canary Islands
#   (provinces 35 and 38) are moved next to the peninsula, inside a frame, as
#   in most maps of Spain: their position on the map is NOT their real one.
#
# POPULATION
#   ADRH population of maps: population_year (default: latest year), summed
#   by municipality (first 5 digits of the district code) then by urban area.
#   Municipal codes do not change with district boundaries: no crosswalk needed.
#
# NEEDS IN config.yml (all optional)
#   districts: reference_year: 2011
#   maps:
#     population_year: null     # null = latest ADRH year
#     simplify_m: 30            # tolerance of the boundary simplification, metres
# ==============================================================================

source("code/00_setup.R")

`%||%` <- function(a, b) if (is.null(a)) b else a

REF_YEAR  <- cfg$districts$reference_year %||% 2011
SIMPLIFY  <- cfg$maps$simplify_m %||% 30
CRS_MAP   <- 25830
CANARY    <- c("35", "38")
O_LAYERS  <- file.path(S3_PROC, "geo", "map_layers.gpkg")
TMP <- file.path(tempdir(), "maps"); dir.create(TMP, showWarnings = FALSE, recursive = TRUE)


# ==============================================================================
# 1. DISTRICTS
# ==============================================================================
step("1. Districts")
d <- st_read(s3_local_copy(file.path(S3_RAW, "districts", paste0("INE_distritos_", REF_YEAR, ".gpkg"))), quiet = TRUE) %>%
  select(dist_key, mun_key) %>%
  st_transform(CRS_MAP) %>% st_make_valid()
if (anyDuplicated(d$dist_key)) {
  d <- d %>% group_by(dist_key, mun_key) %>% summarise(do_union = TRUE, .groups = "drop")
}
message(nrow(d), " districts, ", n_distinct(d$mun_key), " municipalities")

# Moves the Canary Islands next to the peninsula (south-west of Andalusia).
CAN_SHIFT <- NULL
move_canary <- function(x, prov_col = NULL) {
  pv <- if (is.null(prov_col)) substr(x$mun_key, 1, 2) else x[[prov_col]]
  can <- pv %in% CANARY
  if (!any(can)) return(x)
  if (is.null(CAN_SHIFT)) {
    bb_c <- st_bbox(x[can, ]); bb_p <- st_bbox(x[!can, ])
    # Top-left corner of the islands goes 150 km west and 80 km south of the
    # peninsula's south-west corner.
    CAN_SHIFT <<- c(bb_p[["xmin"]] - 150000 - bb_c[["xmin"]], bb_p[["ymin"]] - 80000 - bb_c[["ymax"]])
  }
  g <- st_geometry(x); g[can] <- g[can] + CAN_SHIFT; st_geometry(x) <- st_set_crs(g, CRS_MAP); x
}
d <- move_canary(d)
# Simplified boundaries are for drawing only; unions are made on the full ones
# (simplifying first can break the topology).
simplify <- function(x) st_make_valid(st_simplify(x, dTolerance = SIMPLIFY, preserveTopology = TRUE))


# ==============================================================================
# 2. URBAN AREAS OF THE ATLAS
# ==============================================================================
step("2. Urban areas")
atlas_raw <- s3_read_parquet(file.path(S3_INTER, "atlas.parquet"))
pick_col <- function(cands, label) {
  hit <- cands[cands %in% names(atlas_raw)][1]
  if (is.na(hit)) stop("Atlas: no ", label, " column. Columns: ", paste(names(atlas_raw), collapse = ", "))
  hit
}
a_area <- pick_col(c("denominacion_urbana", "area_urbana", "nombre_area_urbana", "denominacion_area_urbana",
                     "gran_area_urbana", "ambito_urbano"), "urban area name")
# Same cleaning as 01_build_panels.R, so that names match the panels.
clean_area <- function(x) str_squish(str_remove(x, regex(
  "^municipio urbano pertenecient[ea] (al|a la) (gran )?[aá]rea urbana( (de|del)\\b)?\\s*[:.-]?\\s*", ignore_case = TRUE)))
mun_area <- atlas_raw %>%
  transmute(mun_key, urban_cat, urban_area = clean_area(.data[[a_area]])) %>%
  filter(urban_cat %in% as.character(unlist(cfg$panels$urban_codes %||% 1)),
         !is.na(urban_area), !norm_txt(urban_area) %in% c("", "no urbano", "municipio no urbano")) %>%
  distinct(mun_key, .keep_all = TRUE) %>% select(mun_key, urban_area)
message(nrow(mun_area), " urban municipalities in ", n_distinct(mun_area$urban_area), " urban areas")

d <- d %>% left_join(mun_area, by = "mun_key")
mun_full <- d %>% group_by(mun_key, urban_area) %>% summarise(do_union = TRUE, .groups = "drop")
prov <- simplify(mun_full %>% mutate(prov = substr(mun_key, 1, 2)) %>% group_by(prov) %>% summarise(do_union = TRUE, .groups = "drop"))
mun <- simplify(mun_full)
d_s <- simplify(d)


# ==============================================================================
# 3. POPULATION (ADRH) AND AREA LAYERS
# ==============================================================================
step("3. Population and area layers")
demog <- s3_read_parquet(file.path(S3_INTER, "adrh_demog.parquet"))
POP_YEAR <- cfg$maps$population_year %||% max(demog$year[!is.na(demog$population)], na.rm = TRUE)
pop_mun <- demog %>% filter(year == POP_YEAR) %>%
  group_by(mun_key = substr(dist_key, 1, 5)) %>%
  summarise(population = sum(population, na.rm = TRUE), n_missing = sum(is.na(population)), .groups = "drop")
message("ADRH population ", POP_YEAR, ": ", format(round(sum(pop_mun$population)), big.mark = ","),
        " inhabitants; districts with missing population: ", sum(pop_mun$n_missing))

areas <- mun_full %>% filter(!is.na(urban_area)) %>% group_by(urban_area) %>% summarise(do_union = TRUE, .groups = "drop") %>%
  simplify() %>%
  left_join(mun_area %>% left_join(pop_mun, by = "mun_key") %>% group_by(urban_area) %>%
              summarise(population = sum(population, na.rm = TRUE), .groups = "drop"), by = "urban_area") %>%
  mutate(pop_year = POP_YEAR)
area_points <- areas %>% st_point_on_surface()
no_pop <- areas$urban_area[is.na(areas$population) | areas$population == 0]
if (length(no_pop)) warning("Urban areas without population: ", paste(no_pop, collapse = ", "))

# Frame around the moved Canary Islands.
can_d <- d_s %>% filter(substr(mun_key, 1, 2) %in% CANARY)
canary_box <- if (nrow(can_d)) {
  bb <- st_bbox(can_d); pad <- 25000
  st_sf(geometry = st_sfc(st_polygon(list(rbind(
    c(bb["xmin"] - pad, bb["ymin"] - pad), c(bb["xmax"] + pad, bb["ymin"] - pad),
    c(bb["xmax"] + pad, bb["ymax"] + pad), c(bb["xmin"] - pad, bb["ymax"] + pad),
    c(bb["xmin"] - pad, bb["ymin"] - pad)))), crs = CRS_MAP))
} else st_sf(geometry = st_sfc(crs = CRS_MAP))


# ==============================================================================
# 4. SAVE
# ==============================================================================
step("4. Save")
f <- file.path(TMP, "map_layers.gpkg"); if (file.exists(f)) file.remove(f)
st_write(d_s, f, layer = "districts", quiet = TRUE)
st_write(mun, f, layer = "municipalities", quiet = TRUE, append = TRUE)
st_write(prov, f, layer = "provinces", quiet = TRUE, append = TRUE)
st_write(areas, f, layer = "areas", quiet = TRUE, append = TRUE)
st_write(area_points, f, layer = "area_points", quiet = TRUE, append = TRUE)
st_write(canary_box, f, layer = "canary_box", quiet = TRUE, append = TRUE)
s3_upload(f, O_LAYERS)
log_source("map_layers", O_LAYERS, paste0("districts ", REF_YEAR, ", Atlas, ADRH population ", POP_YEAR,
                                          "; simplified ", SIMPLIFY, " m; Canary Islands moved"), nrow(d_s))
message("Saved ", O_LAYERS, " (", round(file.size(f) / 1e6, 1), " MB)")
