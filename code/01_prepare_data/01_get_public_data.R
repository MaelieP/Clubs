# ==============================================================================
# 01_get_public_data.R
# Downloads the public data of the Clubes project and prepares one clean table
# per source, with common keys (mun_key, dist_key, ccaa_code, year).
#
# Based on Alex's scripts (UGR MoViVes Lab):
#   CC_0_descargas_clubes.R : Atlas, CPI, district boundaries
#   CC_descargas.R          : ADRH, SIU
# Not included yet: zonas tensionadas (Ley 12/2023), see CC_Part6_A_datos.R.
# ==============================================================================
#
# WHAT IT PRODUCES (paths relative to the project folder in the bucket)
#
#   Step  Source                        raw/ (as downloaded)                    intermediate/ (clean)
#   ----  ----------------------------  --------------------------------------  ---------------------------------------
#    1    Atlas de las Áreas Urbanas    atlas/listado_..._2021.xlsx             atlas.parquet
#    2    CPI by autonomous community   cpi/ipc_ccaa_mensual_INE.csv            cpi_monthly.parquet, cpi_quarterly.parquet
#    3    Census district boundaries    districts/INE_distritos_<year>.gpkg     districts_<year>.parquet (no geometry)
#    4    ADRH (income, demog, gini)    adrh/<theme>.csv                        adrh_<theme>.parquet
#    5    SIU land classification       siu/siu_clases_suelo_municipio.csv      siu.parquet
#
# Every download is recorded in raw/SOURCES.csv (source URL and date).
#
# HOW IT RUNS
#   - Each step is skipped if its output already exists in the bucket, so the
#     script can be run again at any time. refresh: true in config.yml redoes
#     everything.
#   - Download and preparation are separate: if raw/ exists but intermediate/
#     does not, only the preparation runs (no new download).
#   - If a download fails, the script stops with a "MANUAL DOWNLOAD NEEDED"
#     box. Some networks block ine.es or the ministry servers from R: try
#     again later or from another network before downloading by hand.
#
# NEEDS IN config.yml
#   refresh: false
#   s3: bucket, raw, intermediate
#   districts: years (default 2011, 2015, 2021, 2025)
# ==============================================================================

source("code/00_setup.R")

for (p in c("httr", "jsonlite", "readxl"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

`%||%` <- function(a, b) if (is.null(a)) b else a

BOUNDARY_YEARS <- cfg$districts$years %||% c(2011, 2015, 2021, 2025)

# Local scratch folder for downloads before they go to S3 (deleted with the service).
TMP <- file.path(tempdir(), "public_data")
dir.create(TMP, showWarnings = FALSE, recursive = TRUE)

# Full S3 address, for messages.
s3_url <- function(object) paste0("s3://", BUCKET, "/", object)


# ==============================================================================
# 1. ATLAS DE LAS ÁREAS URBANAS (MIVAU)
# ==============================================================================
# Classifies every Spanish municipality and gives its urban area. Defines the
# sample (urban category 1 = large urban areas) and the metropolitan areas.
R_ATLAS   <- file.path(S3_RAW, "atlas", "listado_municipios_categoria_urbana_2021.xlsx")
I_ATLAS   <- file.path(S3_INTER, "atlas.parquet")
URL_ATLAS <- "https://atlasau.mivau.gob.es/documentos/listado_municipios_categoria_urbana_2021.xlsx"

# Reads the Atlas Excel. Keeps every column (names cleaned) and adds
# mun_key and urban_cat. Code and category columns are found by content.
prep_atlas <- function(path) {
  sh  <- readxl::excel_sheets(path)
  sh  <- c(sh[str_detect(norm_txt(sh), "listado")], sh)[1]
  raw <- readxl::read_excel(path, sheet = sh, col_types = "text")
  nm  <- names(raw)
  # Municipality code: the column where most values have 4-5 digits
  # (4 when Excel dropped a leading zero).
  share5 <- sapply(raw, function(v) mean(nchar(digits(v)) %in% 4:5 & !is.na(v)))
  c_code <- nm[which.max(share5)]
  c_cat  <- nm[str_detect(norm_txt(nm), "^cod(igo)? urban|categor")][1]
  if (max(share5) < 0.8 || is.na(c_cat))
    stop("Atlas: municipality code or urban category column not found. Columns: ",
         paste(nm, collapse = " | "))
  message("Atlas: code column '", c_code, "', urban category column '", c_cat, "'")
  out <- raw %>%
    rename_with(~ str_replace_all(norm_txt(.x), " ", "_")) %>%
    mutate(mun_key = make_mun_key(raw[[c_code]]),
           urban_cat = digits(raw[[c_cat]]), .before = 1)
  message("Columns kept: ", paste(names(out), collapse = ", "))
  print(table(urban_cat = out$urban_cat, useNA = "ifany"))
  if (anyDuplicated(out$mun_key)) warning("Atlas: duplicated mun_key")
  out
}

step("1. Atlas de las Áreas Urbanas")
if (need_s3(R_ATLAS)) {
  f  <- file.path(TMP, basename(R_ATLAS))
  ok <- tryCatch({
    download.file(URL_ATLAS, f, mode = "wb", quiet = TRUE)
    length(readxl::excel_sheets(f)) > 0      # a failed download can leave an HTML page
  }, error = function(e) FALSE)
  if (!ok)
    stop_manual("List of municipalities by urban category, Atlas de las Áreas Urbanas 2021 (Excel)",
                "https://atlasau.mivau.gob.es/ (section 'Descargas')",
                s3_url(R_ATLAS), "Upload it with the Onyxia file browser ('Mes fichiers').")
  s3_upload(f, R_ATLAS)
  log_source("atlas", R_ATLAS, URL_ATLAS)
}
if (need_s3(I_ATLAS)) {
  atlas <- prep_atlas(s3_local_copy(R_ATLAS))
  s3_write_parquet(atlas, I_ATLAS)
  message("Saved ", s3_url(I_ATLAS), " (", nrow(atlas), " municipalities)")
}


# ==============================================================================
# 2. CONSUMER PRICE INDEX BY AUTONOMOUS COMMUNITY (INE API)
# ==============================================================================
# To turn nominal prices into real prices with each region's inflation. INE
# changed the CPI base in January 2026 (base 2021 until Dec 2025, base 2025
# after), so two tables are downloaded and chain-linked into one series per
# region. The choice of base period for deflation is made later, in 05_merge.R.
R_CPI   <- file.path(S3_RAW, "cpi", "ipc_ccaa_mensual_INE.csv")
I_CPI_M <- file.path(S3_INTER, "cpi_monthly.parquet")
I_CPI_Q <- file.path(S3_INTER, "cpi_quarterly.parquet")
INE_API <- "https://servicios.ine.es/wstempus/js/ES/"

ine_get <- function(path) {
  r <- httr::GET(paste0(INE_API, path), httr::timeout(180)); httr::stop_for_status(r)
  jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
}
# INE region names -> official 2-digit codes (00 = Spain).
ccaa_code <- function(n) {
  pat <- c(`00` = "nacional", `01` = "andaluc", `02` = "aragon", `03` = "asturias",
           `04` = "balears|baleares", `05` = "canarias", `06` = "cantabria", `08` = "mancha",
           `07` = "castilla y leon", `09` = "cataluna", `10` = "valencia", `11` = "extremadura",
           `12` = "galicia", `13` = "madrid", `14` = "murcia", `15` = "navarra",
           `16` = "pais vasco", `17` = "rioja", `18` = "ceuta", `19` = "melilla")
  vapply(n, function(x) { h <- names(pat)[str_detect(x, pat)]; if (length(h)) h[1] else NA_character_ }, "")
}
# One INE table (JSON) -> rows; keeps the general index only.
cpi_rows <- function(js, tid) bind_rows(lapply(js, function(s) {
  parts <- norm_txt(str_split(s$Nombre, "\\.")[[1]])
  if (!("indice general" %in% parts && "indice" %in% parts) || !length(s$Data)) return(NULL)
  tibble(table_id = tid, ccaa = str_squish(str_split(s$Nombre, "\\.")[[1]][1]), ccaa_norm = parts[1],
         year  = vapply(s$Data, function(d) as.integer(d$Anyo), 1L),
         month = vapply(s$Data, function(d) as.integer(d$FK_Periodo), 1L),
         cpi   = vapply(s$Data, function(d) if (is.null(d$Valor)) NA_real_ else as.numeric(d$Valor), 1))
}))
# Chain-links the tables of each region: the older table is rescaled to match
# the newer one over the months they share.
chain_link <- function(series) {
  series %>% filter(month %in% 1:12, is.finite(cpi)) %>% mutate(ccaa_code = ccaa_code(ccaa_norm)) %>%
    filter(!is.na(ccaa_code)) %>% mutate(t = year * 12 + month) %>% group_by(ccaa_code) %>%
    group_modify(function(d, key) {
      ord <- d %>% group_by(table_id) %>% summarise(last = max(t), .groups = "drop") %>% arrange(desc(last))
      out <- d %>% filter(table_id == ord$table_id[1]) %>% select(t, ccaa, year, month, cpi)
      for (tid in ord$table_id[-1]) {
        old <- d %>% filter(table_id == tid) %>% select(t, ccaa, year, month, cpi)
        ov  <- inner_join(out, old, by = "t", suffix = c("", "_old"))
        if (!nrow(ov)) { warning("CPI ", key$ccaa_code, ": table ", tid, " has no months in common; not joined"); next }
        out <- bind_rows(out, old %>% filter(!t %in% out$t) %>% mutate(cpi = cpi * mean(ov$cpi / ov$cpi_old)))
      }
      arrange(out, t) %>% select(-t)
    }) %>% ungroup() %>% select(ccaa_code, ccaa, year, month, cpi)
}

step("2. CPI by autonomous community (INE)")
if (need_s3(R_CPI)) {
  cpi_err <- NA_character_
  cpi <- tryCatch({
    tabs <- ine_get("TABLAS_OPERACION/IPC")
    tabs <- tibble(id = vapply(tabs, function(t) as.character(t$Id), ""),
                   nombre = vapply(tabs, function(t) as.character(t$Nombre), ""))
    cand <- filter(tabs, str_detect(norm_txt(nombre), "indices por comunidades autonomas general y de grupos"))
    if (!nrow(cand)) stop("no 'Índices por comunidades autónomas' table found")
    message("INE tables used: ", paste0(cand$id, " (", cand$nombre, ")", collapse = "; "))
    chain_link(bind_rows(lapply(cand$id, function(tid)
      cpi_rows(ine_get(paste0("DATOS_TABLA/", tid, "?nult=400")), tid))))
  }, error = function(e) { cpi_err <<- conditionMessage(e); NULL })
  if (is.null(cpi) || !nrow(cpi))
    stop_manual("CPI by autonomous community, monthly (INE)",
                "Nothing to download by hand: the INE API failed. If the error mentions a connection, time-out or 403, try again from another network.",
                s3_url(R_CPI), paste0("Error: ", cpi_err, "."))
  f <- file.path(TMP, basename(R_CPI))
  write_csv(cpi, f)
  s3_upload(f, R_CPI)
  log_source("cpi", R_CPI, paste0(INE_API, "TABLAS_OPERACION/IPC + DATOS_TABLA"), nrow(cpi))
}
if (need_s3(I_CPI_M) || need_s3(I_CPI_Q)) {
  # Alex's copy is semicolon-separated (write_csv2); this script writes commas. Read either.
  f <- s3_local_copy(R_CPI)
  first_line <- readLines(f, n = 1)
  cpi <- if (grepl(";", first_line)) read_csv2(f, show_col_types = FALSE) else read_csv(f, show_col_types = FALSE)
  cpi <- cpi %>% mutate(ccaa_code = str_pad(as.character(ccaa_code), 2, pad = "0"),
                        year = as.integer(year), month = as.integer(month))
  cpi_q <- cpi %>%
    mutate(quarter = as.integer(ceiling(month / 3))) %>%
    group_by(ccaa_code, ccaa, year, quarter) %>%
    summarise(cpi = mean(cpi), n_months = n(), .groups = "drop") %>%
    filter(n_months == 3) %>% select(-n_months)       # complete quarters only
  s3_write_parquet(cpi, I_CPI_M)
  s3_write_parquet(cpi_q, I_CPI_Q)
  message("CPI: ", n_distinct(cpi$ccaa_code), " regions, ", min(cpi$year), "-", max(cpi$year))
}



# ==============================================================================
# 3. CENSUS DISTRICT BOUNDARIES (INE map service)
# ==============================================================================
# One map per edition (see BOUNDARY_YEARS). The INE layer holds census sections
# and districts, told apart by the column TIPO; only districts are kept.
# raw/: polygons (gpkg), for maps and spatial joins.
# intermediate/: attributes only (dist_key, mun_key, year, area), for joins.
r_district <- function(y) file.path(S3_RAW, "districts", paste0("INE_distritos_", y, ".gpkg"))
i_district <- function(y) file.path(S3_INTER, paste0("districts_", y, ".parquet"))

# Keeps the district features of one INE layer and builds the 7-digit code.
make_districts <- function(secc, y) {
  geo <- attr(secc, "sf_column")
  names(secc)[names(secc) != geo] <- toupper(names(secc)[names(secc) != geo])
  if (!"TIPO" %in% names(secc)) stop("layer has no TIPO column")
  print(table(TIPO = secc$TIPO, useNA = "ifany"))
  distr <- filter(secc, str_detect(toupper(TIPO), "DISTR"))
  if (!nrow(distr)) stop("no district features in the layer")
  distr$dist_key <-
    if ("CUDIS" %in% names(distr)) make_dist_key(distr$CUDIS)
  else if (all(c("CPRO", "CMUN", "CDIS") %in% names(distr)))
    make_dist_key(cpro = distr$CPRO, cmun = distr$CMUN, cdis = distr$CDIS)
  else substr(pad_code(distr$CUSEC, 10), 1, 7)
  distr %>% mutate(mun_key = substr(dist_key, 1, 5), year = y) %>%
    select(dist_key, mun_key, year, any_of(c("NMUN", "CCA", "NCA")))
}

# The whole of Spain in one request is too heavy for the INE server (HTTP 502),
# so the layer is downloaded province by province (52 small requests).
wfs_url <- function(y, extra = "", format = "application/json") {
  paste0("https://www.ine.es/geoserver/WMS_INE_SECCIONES_G01/ows?service=WFS&version=2.0.0",
         "&request=GetFeature&typeNames=WMS_INE_SECCIONES_G01:Secciones_", y,
         "&outputFormat=", utils::URLencode(format, reserved = TRUE), extra)
}
WFS_GML <- "application/gml+xml; version=3.2"

# Reads one WFS request, retrying a few times (the server sometimes fails once).
wfs_read <- function(url, tries = 3) {
  for (i in seq_len(tries)) {
    x <- tryCatch(st_read(url, quiet = TRUE), error = function(e) e)
    if (!inherits(x, "error")) return(x)
    if (i < tries) Sys.sleep(5 * i)
  }
  stop(conditionMessage(x))
}

# Downloads the features matching one filter, with fallbacks when the server
# fails (HTTP 502), which happens for some provinces even when they are small:
#   1. the whole province as JSON;
#   2. the whole province as GML (another output format);
#   3. pages of 50 features (JSON, then GML), to isolate the feature that breaks
#      the server. Pages that still fail are reported by their position.
fetch_filtered <- function(y, flt, label) {
  get <- function(extra, format) tryCatch(wfs_read(wfs_url(y, extra, format), tries = 2), error = function(e) NULL)
  ex <- paste0("&CQL_FILTER=", flt)
  x <- get(ex, "application/json"); if (!is.null(x) && nrow(x)) return(x)
  message("  ", label, ": JSON failed, trying GML")
  x <- get(ex, WFS_GML); if (!is.null(x) && nrow(x)) return(x)
  message("  ", label, ": GML failed, trying pages of 50 features")
  parts <- list(); bad <- integer(0); start <- 0; n <- 50
  repeat {
    pg <- paste0(ex, "&count=", n, "&startIndex=", start)
    x  <- get(pg, "application/json"); if (is.null(x)) x <- get(pg, WFS_GML)
    if (is.null(x)) {
      bad <- c(bad, start)
      if (length(bad) >= 5 && all(diff(tail(bad, 5)) == n)) break   # 5 failed pages in a row: probably past the end
    } else {
      if (nrow(x)) parts[[length(parts) + 1]] <- x
      if (nrow(x) < n) break
    }
    start <- start + n
  }
  if (length(bad)) warning(label, ": pages starting at features ", paste(bad, collapse = ", "),
                           " could not be downloaded (", n, " features each)")
  if (!length(parts)) return(NULL)
  do.call(rbind, parts)
}

# JSON and GML downloads can differ in column names (case), geometry column
# name, coordinate system and polygon type. Puts every piece in the same shape
# as the first feature downloaded (probe), so they can be stacked.
standardise_layer <- function(x, probe) {
  attrs <- setdiff(names(probe), attr(probe, "sf_column"))
  d <- sf::st_drop_geometry(x)
  hit <- match(toupper(names(d)), toupper(attrs))
  names(d)[!is.na(hit)] <- attrs[hit[!is.na(hit)]]
  for (a in setdiff(attrs, names(d))) d[[a]] <- NA
  d <- d[, attrs, drop = FALSE]
  for (a in attrs) if (is.numeric(probe[[a]])) d[[a]] <- as.numeric(d[[a]]) else d[[a]] <- as.character(d[[a]])
  g <- sf::st_cast(sf::st_transform(sf::st_geometry(x), sf::st_crs(probe)), "MULTIPOLYGON")
  sf::st_sf(d, geometry = g)
}

# Downloads the full sections + districts layer of one year, province by province
# (filter on the province code). Provinces already downloaded in this R session
# are kept in a local cache and not downloaded again. If the layer has no
# province column, falls back to paging (5,000 features per request).
get_sections_layer <- function(y) {
  cache <- file.path(TMP, "wfs_cache"); dir.create(cache, showWarnings = FALSE)
  probe <- wfs_read(wfs_url(y, "&count=1"))
  nm    <- names(probe)
  cpro  <- nm[toupper(nm) == "CPRO"][1]
  if (!is.na(cpro)) {
    is_num <- is.numeric(probe[[cpro]])
    parts  <- list(); failed <- character(0)
    for (p in sprintf("%02d", 1:52)) {
      fc <- file.path(cache, paste0(y, "_", p, ".rds"))
      if (file.exists(fc)) { parts[[p]] <- readRDS(fc); next }
      val <- if (is_num) as.integer(p) else paste0("'", p, "'")
      flt <- utils::URLencode(paste0(cpro, "=", val), reserved = TRUE)
      x <- fetch_filtered(y, flt, paste(y, "province", p))
      if (is.null(x) || !nrow(x)) { failed <- c(failed, p); next }
      x <- standardise_layer(x, probe)
      saveRDS(x, fc)
      parts[[p]] <- x
      message("  ", y, " province ", p, ": ", nrow(x), " features")
    }
    if (length(failed)) stop("no features downloaded for provinces ", paste(failed, collapse = ", "),
                             " (the others are cached: running again only retries these)")
  } else {
    message("  no province column: downloading by pages of 5,000 features")
    parts <- list(); start <- 0; n <- 5000
    repeat {
      x <- wfs_read(wfs_url(y, paste0("&count=", n, "&startIndex=", start)))
      if (nrow(x)) parts[[length(parts) + 1]] <- x
      message("  ", y, " features ", start + 1, "-", start + nrow(x))
      if (nrow(x) < n) break
      start <- start + n
    }
  }
  do.call(rbind, parts)
}

# From 2015 on, the INE map service fails (HTTP 502), so the boundaries come
# from ineAtlas.data (Pablo García Guzmán). His script
# data-raw/3. process_geometries_tracts.r (repository pablogguz/ineAtlas) reads
# INE's own census section files (seccionado_<year>.zip), keeps CUSEC, NMUN and
# NPRO, and only repairs invalid geometries (st_make_valid): no simplification,
# no reprojection (ETRS89 / UTM 30N, EPSG:25830). Years available: 2015-2025.
# These files hold census SECTIONS only: districts are rebuilt by merging the
# sections that share the first 7 digits of their code.
# The sections are also kept (raw/sections/), for the ADRH crosswalk.
INEATLAS_GEOM_URL <- "https://raw.githubusercontent.com/pablogguz/ineAtlas.data/main/data/geometries/census_tracts_%d.gpkg.zip"
r_sections <- function(y) file.path(S3_RAW, "sections", paste0("census_tracts_", y, ".gpkg"))

# Downloads the ineAtlas section file of one year; returns its local path.
get_ineatlas_sections <- function(y) {
  zf <- file.path(TMP, sprintf("census_tracts_%d.gpkg.zip", y))
  download.file(sprintf(INEATLAS_GEOM_URL, y), zf, mode = "wb", quiet = TRUE)
  td <- file.path(TMP, paste0("tracts_", y)); unlink(td, recursive = TRUE)
  utils::unzip(zf, exdir = td)
  f <- list.files(td, "\\.gpkg$", full.names = TRUE, recursive = TRUE)[1]
  if (is.na(f)) stop("no .gpkg in the ineAtlas zip for ", y)
  f
}

# Merges sections into districts (dist_key = first 7 digits of the section code).
sections_to_districts <- function(sec, y) {
  sec$dist_key <- substr(pad_code(sec$tract_code, 10), 1, 7)
  if (any(is.na(sec$dist_key))) warning(sum(is.na(sec$dist_key)), " sections with an invalid code dropped")
  sec <- sec[!is.na(sec$dist_key), ]
  out <- sec %>% group_by(dist_key) %>%
    summarise(NMUN = first(municipality), NPRO = first(province), n_sections = n(),
              do_union = TRUE, .groups = "drop") %>%
    mutate(mun_key = substr(dist_key, 1, 5), year = y) %>%
    relocate(dist_key, mun_key, year)
  st_cast(out, "MULTIPOLYGON")
}

step("3. Census district boundaries (INE)")
for (y in BOUNDARY_YEARS) {
  if (y >= 2015 && need_s3(r_district(y))) {
    message("Downloading section map ", y, " from ineAtlas.data and building districts")
    f   <- tryCatch(get_ineatlas_sections(y), error = function(e) { message("Error: ", conditionMessage(e)); NULL })
    if (is.null(f))
      stop_manual(paste0("Census section boundaries ", y, " (INE, via ineAtlas.data)"),
                  sprintf(INEATLAS_GEOM_URL, y), s3_url(r_sections(y)),
                  "Download the zip in the browser, unzip it and upload the .gpkg with the name above.")
    sec <- st_read(f, quiet = TRUE)
    message("  ", nrow(sec), " sections, CRS: ", st_crs(sec)$input)
    s3_upload(f, r_sections(y))
    log_source(paste0("sections_", y), r_sections(y), sprintf(INEATLAS_GEOM_URL, y), nrow(sec))
    distr <- sections_to_districts(sec, y)
    fd <- file.path(TMP, basename(r_district(y)))
    if (file.exists(fd)) file.remove(fd)
    st_write(distr, fd, quiet = TRUE)
    s3_upload(fd, r_district(y))
    log_source(paste0("districts_", y), r_district(y),
               paste0("built from ", r_sections(y), " (sections merged by first 7 digits of CUSEC)"), nrow(distr))
  }
  if (y < 2015 && need_s3(r_district(y))) {
    message("Downloading district map ", y)
    wfs <- wfs_url(y)
    wfs_err <- NA_character_
    distr <- tryCatch(make_districts(get_sections_layer(y), y),
                      error = function(e) { wfs_err <<- conditionMessage(e); NULL })
    if (is.null(distr))
      stop_manual(paste0("Census district boundaries ", y, " (INE)"),
                  "The INE map service failed. Try again later. If it keeps failing, download the census section boundaries for this year from the INE website (cartography section) and tell Claude: the script will be adapted to build districts from that file.",
                  s3_url(r_district(y)),
                  paste0("Error: ", wfs_err, ". To skip this year, remove it from districts: years in config.yml."))
    f <- file.path(TMP, basename(r_district(y)))
    if (file.exists(f)) file.remove(f)
    st_write(distr, f, quiet = TRUE)
    s3_upload(f, r_district(y))
    log_source(paste0("districts_", y), r_district(y), wfs, nrow(distr))
  }
  if (need_s3(i_district(y))) {
    d <- st_read(s3_local_copy(r_district(y)), quiet = TRUE)
    # Area in km2, computed in an equal-area projection (ETRS89-LAEA Europe).
    d$area_km2 <- as.numeric(st_area(st_transform(d, 3035))) / 1e6
    d <- st_drop_geometry(d)
    if (anyDuplicated(d$dist_key)) {
      warning("Districts ", y, ": ", sum(duplicated(d$dist_key)),
              " duplicated dist_key (several polygons per district); areas summed")
      d <- d %>% group_by(dist_key, mun_key, year) %>%
        summarise(across(any_of(c("NMUN", "CCA", "NCA")), first), area_km2 = sum(area_km2), .groups = "drop")
    }
    s3_write_parquet(d, i_district(y))
    message("Districts ", y, ": ", nrow(d), " districts in ", n_distinct(d$mun_key), " municipalities")
  }
}



# ==============================================================================
# 4. ADRH: INCOME, DEMOGRAPHICS AND INEQUALITY BY DISTRICT (INE)
# ==============================================================================
# Atlas de Distribución de Renta de los Hogares, yearly from 2015. Downloaded
# from ineAtlas.data, a GitHub repository that republishes the INE tables in
# a tidy format (to be cited as such in the paper).
ADRH_URL  <- "https://github.com/pablogguz/ineAtlas.data/raw/main/data/%s/%s_district.zip"
ADRH_SETS <- c(income = "income", demog = "demographics", gini = "gini_p80p20")
r_adrh <- function(k) file.path(S3_RAW, "adrh", paste0(k, ".csv"))
i_adrh <- function(k) file.path(S3_INTER, paste0("adrh_", k, ".parquet"))

# Reads one ADRH file: finds the district code column, builds dist_key and
# mun_key, turns numeric columns into numbers and leaves codes and names as text.
prep_adrh <- function(path, label) {
  x  <- read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE)
  nm <- names(x)
  # District code: a column whose values are 6-7 digit numbers (6 if a leading zero was lost),
  # preferring a column whose name mentions "dist".
  # Whole values only (no decimals), so that an income like 12000.5 is not taken for a code.
  share7 <- sapply(x, function(v) mean(grepl("^[0-9]{6,7}$", str_trim(v))))
  cand   <- nm[share7 > 0.9]
  c_key  <- c(cand[str_detect(tolower(cand), "dist")], cand)[1]
  c_year <- nm[tolower(nm) %in% c("year", "anyo", "ano", "periodo")][1]
  if (is.na(c_key) || is.na(c_year))
    stop("ADRH ", label, ": district code or year column not found. Columns: ", paste(nm, collapse = " | "))
  message("ADRH ", label, ": district code column '", c_key, "', year column '", c_year, "'")
  keep_text <- nm[str_detect(tolower(nm), "code|cod|key|name|nombre|^id")]
  is_num <- function(v) { p <- suppressWarnings(as.numeric(v)); any(!is.na(v)) && all(is.na(v) | !is.na(p)) }
  x %>%
    mutate(dist_key = make_dist_key(.data[[c_key]]),
           mun_key  = substr(dist_key, 1, 5),
           year     = as.integer(.data[[c_year]]), .before = 1) %>%
    mutate(across(-any_of(c("dist_key", "mun_key", "year", keep_text)),
                  ~ if (is_num(.x)) as.numeric(.x) else .x))
}

step("4. ADRH by district (INE, via ineAtlas.data)")
for (k in names(ADRH_SETS)) {
  if (need_s3(r_adrh(k))) {
    u  <- sprintf(ADRH_URL, ADRH_SETS[[k]], ADRH_SETS[[k]])
    f  <- file.path(TMP, paste0(k, ".csv"))
    ok <- tryCatch({
      zf <- tempfile(fileext = ".zip"); download.file(u, zf, mode = "wb", quiet = TRUE)
      nm <- unzip(zf, list = TRUE)$Name; nm <- nm[grepl("\\.csv$", nm)][1]
      td <- tempfile(); unzip(zf, files = nm, exdir = td)
      file.copy(file.path(td, nm), f, overwrite = TRUE)
    }, error = function(e) { message("Download error: ", conditionMessage(e)); FALSE })
    if (!isTRUE(ok))
      stop_manual(paste0("ADRH ", ADRH_SETS[[k]], " by census district"),
                  paste0(u, "  (opens a zip in the browser)"), s3_url(r_adrh(k)),
                  "Unzip it and upload the .csv inside with the name above.")
    s3_upload(f, r_adrh(k))
    log_source(paste0("adrh_", k), r_adrh(k), u)
  }
  if (need_s3(i_adrh(k))) {
    x <- prep_adrh(s3_local_copy(r_adrh(k)), k)
    s3_write_parquet(x, i_adrh(k))
    message("ADRH ", k, ": ", nrow(x), " rows, ", n_distinct(x$dist_key), " districts, years ",
            paste(range(x$year, na.rm = TRUE), collapse = "-"))
  }
}


# ==============================================================================
# 5. SIU: MUNICIPAL LAND CLASSIFICATION (MIVAU)
# ==============================================================================
# Share of each municipality's area classified as urban, developable or
# non-developable. Only the CURRENT situation is published (no history): it
# is an end-of-period variable, not a t0 one.
R_SIU   <- file.path(S3_RAW, "siu", "siu_clases_suelo_municipio.csv")
I_SIU   <- file.path(S3_INTER, "siu.parquet")
SIU_URL <- "https://mapas.fomento.gob.es/arcgis/rest/services/SIU/CLASES_DE_SUELO/MapServer/1/query"

arc_json <- function(url, body) {
  r <- httr::POST(url, body = c(body, f = "json"), encode = "form", httr::timeout(180))
  httr::stop_for_status(r)
  js <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  if (!is.null(js$error)) stop("ArcGIS: ", jsonlite::toJSON(js$error, auto_unbox = TRUE))
  js
}
arc_rows <- function(js) bind_rows(lapply(js$features, function(ft)
  as_tibble(lapply(ft$attributes, function(v) if (is.null(v)) NA else v))))

# Adds mun_key, gives the main fields English names (original columns kept),
# converts the update date.
prep_siu <- function(path) {
  x <- read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE)
  if (!"PROVINE" %in% names(x)) stop("SIU: no PROVINE column. Columns: ", paste(names(x), collapse = " | "))
  fields <- c(area_km2 = "MUNTOTSUE",
              urban_consolidated_pct = "MUNPRSUCON", urban_unconsolidated_pct = "MUNPRSUNOC",
              developable_delimited_pct = "MUNPRSUZDE", developable_undelimited_pct = "MUNPRSUZND",
              non_developable_pct = "MUNPRSNUZB", other_pct = "MUNPROTR")
  fields <- fields[fields %in% names(x)]
  out <- x %>% mutate(mun_key = make_mun_key(PROVINE), .before = 1)
  for (n in names(fields)) out[[n]] <- as.numeric(x[[fields[[n]]]])
  if ("FECHAACT" %in% names(x)) {
    v <- suppressWarnings(as.numeric(x$FECHAACT))      # ArcGIS dates are milliseconds since 1970
    out$last_update <- if (all(is.na(v))) as.Date(x$FECHAACT) else as.Date(as.POSIXct(v / 1000, origin = "1970-01-01", tz = "UTC"))
  }
  if (anyDuplicated(out$mun_key)) warning("SIU: duplicated mun_key")
  out %>% relocate(mun_key, any_of(c(names(fields), "last_update")))
}

step("5. SIU land classification (MIVAU)")
if (need_s3(R_SIU)) {
  siu_err <- NA_character_
  siu <- tryCatch({
    # The server returns at most ~1,000 records per request: get all IDs, then batches of 500.
    ids <- unlist(arc_json(SIU_URL, list(where = "1=1", returnIdsOnly = "true"))$objectIds)
    if (!length(ids)) stop("the service returned no records")
    batches <- split(sort(ids), ceiling(seq_along(ids) / 500))
    bind_rows(lapply(batches, function(b) arc_rows(arc_json(SIU_URL,
                                                            list(objectIds = paste(b, collapse = ","), outFields = "*", returnGeometry = "false")))))
  }, error = function(e) { siu_err <<- conditionMessage(e); NULL })
  if (is.null(siu) || !nrow(siu))
    stop_manual("SIU land classification by municipality (MIVAU)",
                "Nothing to download by hand in the same format: the ministry's map service failed. Try again from another network.",
                s3_url(R_SIU), paste0("Error: ", siu_err, "."))
  f <- file.path(TMP, basename(R_SIU))
  write_csv(siu, f)
  s3_upload(f, R_SIU)
  log_source("siu", R_SIU, SIU_URL, nrow(siu))
}
if (need_s3(I_SIU)) {
  siu <- prep_siu(s3_local_copy(R_SIU))
  s3_write_parquet(siu, I_SIU)
  message("SIU: ", nrow(siu), " municipalities")
}


# ==============================================================================
# 6. SUMMARY: what is now in intermediate/
# ==============================================================================
step("6. Summary")
outputs <- c(I_ATLAS, I_CPI_M, I_CPI_Q, i_district(BOUNDARY_YEARS),
             i_adrh(names(ADRH_SETS)), I_SIU)
print(data.frame(file = outputs, present = vapply(outputs, s3_exists, TRUE), row.names = NULL),
      right = FALSE)
message("Done. Sources and dates: ", s3_url(file.path(S3_RAW, "SOURCES.csv")))
