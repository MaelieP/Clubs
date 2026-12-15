# ==============================================================================
# 02_get_catastro.R
# Downloads, municipality by municipality, the cadastral buildings and parcels
# of the urban municipalities, places each building in a census district of
# the reference edition (2011), and builds a district x year-built table of
# dwellings.
#
# Based on steps 6-7 of Alex's CC_descargas.R (UGR MoViVes Lab).
# ==============================================================================
#
# WHAT IT PRODUCES (in the bucket)
#   raw/catastro/buildings/<mun_key>.parquet   one row per building with >= 1 dwelling:
#                                              ref, use, year built, dwellings, dist_key
#   raw/catastro/parcels/<mun_key>.gpkg        cadastral parcels (for vacant urban land, later)
#   intermediate/catastro_dwellings.parquet    dist_key x year_built: dwellings, buildings,
#                                              dwellings in single-dwelling buildings
#
# HOW IT RUNS
#   - About 700 municipalities: several hours. It can be stopped and run again
#     at any time: municipalities already in the bucket are skipped, so only
#     what is missing (or failed) is downloaded. This works across Onyxia
#     services, since "done" means "present in the bucket".
#   - For a test, set catastro: max_munis: 5 in config.yml.
#   - For a long run, launch it as a background job (RStudio: Background Jobs,
#     or in a terminal: Rscript code/01_prepare_data/02_get_catastro.R) so that
#     it keeps going if the browser tab is closed. The Onyxia service itself
#     must stay on.
#
# WHAT TO KNOW ABOUT THE DATA
#   - País Vasco (01, 20, 48) and Navarra (31) have their own cadastres, not in
#     the national service: they are skipped (Bilbao, San Sebastián, Vitoria and
#     Pamplona have no cadastral variables).
#   - Year built comes from TODAY's buildings: buildings demolished since are
#     missing, so past construction is slightly underestimated.
#   - Buildings are placed in districts with a point inside each building:
#     no crosswalk is needed, they go straight into the reference edition.
#
# NEEDS IN config.yml
#   refresh: false
#   districts: reference_year: 2011
#   catastro:              (all optional)
#     munis: null          # null = all urban municipalities (Atlas, category 1); or a list of 5-digit codes
#     max_munis: null      # null = no limit; e.g. 5 for a test
#     workers: 4           # municipalities downloaded in parallel
#     parcels: true        # also download parcels
# NEEDS IN THE BUCKET (from 01_get_public_data.R)
#   intermediate/atlas.parquet, raw/districts/INE_distritos_<reference_year>.gpkg
# ==============================================================================

source("code/00_setup.R")

if (!requireNamespace("CatastRo", quietly = TRUE)) install.packages("CatastRo")
# CatastRo needs httr2 1.1.0 or later; older versions fail on Catastro's server.
if (!requireNamespace("httr2", quietly = TRUE) || utils::packageVersion("httr2") < "1.1.0")
  install.packages("httr2")

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS AND PATHS
# ==============================================================================
CC         <- cfg$catastro %||% list()
REF_YEAR   <- cfg$districts$reference_year %||% 2011
MAX_MUNIS  <- CC$max_munis %||% Inf
WORKERS    <- CC$workers %||% 4
DO_PARCELS <- isTRUE(CC$parcels %||% TRUE)
FORAL_PROVINCES <- c("01", "20", "48", "31")   # own cadastres, not in the national service

S3_CAT <- file.path(S3_RAW, "catastro")
s3_bld <- function(mk) file.path(S3_CAT, "buildings", paste0(mk, ".parquet"))
s3_par <- function(mk) file.path(S3_CAT, "parcels", paste0(mk, ".gpkg"))
I_CAT  <- file.path(S3_INTER, "catastro_dwellings.parquet")

# Local scratch folders (deleted with the service): files go to S3 after each batch.
TMP     <- file.path(tempdir(), "catastro")
OUT_BLD <- file.path(TMP, "buildings"); OUT_PAR <- file.path(TMP, "parcels"); CACHE <- file.path(TMP, "cache")
for (d in c(OUT_BLD, OUT_PAR, CACHE)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

# Lists the objects under a prefix of the bucket (one request instead of one per file).
s3_list <- function(prefix) {
  x <- tryCatch(aws.s3::get_bucket_df(bucket = BUCKET, prefix = prefix, max = Inf, region = ""),
                error = function(e) NULL)
  if (is.null(x) || !nrow(x)) character(0) else as.character(x$Key)
}


# ==============================================================================
# 1. MUNICIPALITIES AND DISTRICT MAP
# ==============================================================================
step("1. Municipalities and district map")
munis <- if (!is.null(CC$munis)) make_mun_key(unlist(CC$munis)) else {
  atlas <- s3_read_parquet(file.path(S3_INTER, "atlas.parquet"))
  sort(unique(atlas$mun_key[atlas$urban_cat == "1"]))
}
skipped_foral <- munis[substr(munis, 1, 2) %in% FORAL_PROVINCES]
munis <- head(setdiff(munis, skipped_foral), MAX_MUNIS)
message(length(munis), " municipalities to cover; ", length(skipped_foral),
        " skipped in País Vasco and Navarra (own cadastres)")

distr <- st_read(s3_local_copy(file.path(S3_RAW, "districts", paste0("INE_distritos_", REF_YEAR, ".gpkg"))),
                 quiet = TRUE) %>%
  filter(mun_key %in% munis) %>% select(dist_key)
message("District map ", REF_YEAR, ": ", nrow(distr), " districts in these municipalities")

done_b <- sub("\\.parquet$", "", basename(s3_list(file.path(S3_CAT, "buildings/"))))
done_p <- sub("\\.gpkg$", "", basename(s3_list(file.path(S3_CAT, "parcels/"))))
todo_b <- if (isTRUE(cfg$refresh)) munis else setdiff(munis, done_b)
todo_p <- if (!DO_PARCELS) character(0) else if (isTRUE(cfg$refresh)) munis else setdiff(munis, done_p)
todo   <- sort(union(todo_b, todo_p))
message(length(munis) - length(todo), " municipalities already done; ", length(todo), " to download")


# ==============================================================================
# 2. DOWNLOAD, MUNICIPALITY BY MUNICIPALITY
# ==============================================================================
# One municipality. Runs inside parallel workers, so it uses only what is in P
# (no global objects) and writes LOCAL files; the main session sends them to S3.
# Errors are caught and returned as text, so one failure does not stop the rest.
catastro_one <- function(mk, P) {
  suppressPackageStartupMessages({ library(dplyr); library(sf) }); sf_use_s2(FALSE)
  fb <- file.path(P$out_bld, paste0(mk, ".parquet"))
  fp <- file.path(P$out_par, paste0(mk, ".gpkg"))
  do_b <- mk %in% P$todo_b; do_p <- mk %in% P$todo_p
  tryCatch({
    # INE municipality code -> cadastral code (they differ).
    code <- CatastRo::catr_ovc_get_cod_munic(cpro = as.integer(substr(mk, 1, 2)),
                                             cmun_ine = as.integer(substr(mk, 3, 5)))
    cc <- if ("catrcode" %in% names(code)) as.character(code$catrcode[1]) else {
      cand <- unlist(lapply(code, as.character)); cand <- cand[grepl("^[0-9]{4,5}$", cand)]
      cand <- sprintf("%05d", as.integer(cand)); x <- setdiff(cand, mk)[1]; if (is.na(x)) cand[1] else x
    }
    msg <- mk
    if (do_b) {
      bu <- CatastRo::catr_atom_get_buildings(munic = cc, what = "building", cache = TRUE, cache_dir = P$cache)
      nm <- names(bu); col <- function(p) nm[grepl(p, nm, ignore.case = TRUE)][1]
      for (v in c("currentUse", "^beginning", "numberOfDwellings"))
        if (is.na(col(v))) stop("Catastro file has no column ", v)
      ref <- col("^reference$|localId")
      # Every building with at least one dwelling, whatever its main use.
      b <- bu %>%
        transmute(ref = if (!is.na(ref)) as.character(.data[[ref]]) else NA_character_,
                  use = as.character(.data[[col("currentUse")]]),
                  year_built = as.integer(substr(as.character(.data[[col("^beginning")]]), 1, 4)),
                  dwellings  = as.numeric(.data[[col("numberOfDwellings")]])) %>%
        filter(!is.na(dwellings), dwellings > 0)
      # A point inside each building, then the district that contains it.
      b <- st_transform(st_point_on_surface(b), st_crs(P$distr))
      b <- st_join(b, P$distr, join = st_within) %>% st_drop_geometry() %>%
        mutate(mun_key = mk, cat_code = cc)
      arrow::write_parquet(b, fb)
      msg <- sprintf("%s: %d buildings with dwellings (%.0f%% placed in a district)",
                     msg, nrow(b), 100 * mean(!is.na(b$dist_key)))
    }
    if (do_p) {
      pa <- CatastRo::catr_atom_get_parcels(munic = cc, what = "parcel", cache = TRUE, cache_dir = P$cache)
      if (file.exists(fp)) file.remove(fp)
      st_write(pa, fp, quiet = TRUE)
      msg <- paste0(msg, "; ", nrow(pa), " parcels")
    }
    unlink(list.files(P$cache, full.names = TRUE, recursive = TRUE))   # keep the disk small
    msg
  }, error = function(e) paste(mk, "ERROR:", conditionMessage(e)))
}

# Sends the files produced by a batch to S3, then deletes them locally.
upload_batch <- function(batch) {
  for (mk in batch) {
    fb <- file.path(OUT_BLD, paste0(mk, ".parquet")); fp <- file.path(OUT_PAR, paste0(mk, ".gpkg"))
    if (file.exists(fb)) { s3_upload(fb, s3_bld(mk)); file.remove(fb) }
    if (file.exists(fp)) { s3_upload(fp, s3_par(mk)); file.remove(fp) }
  }
}

step("2. Catastro buildings and parcels")
res <- character(0)
if (length(todo)) {
  P <- list(out_bld = OUT_BLD, out_par = OUT_PAR, cache = CACHE, distr = distr,
            todo_b = todo_b, todo_p = todo_p)
  t0 <- Sys.time()
  cl <- if (WORKERS > 1) parallel::makeCluster(WORKERS) else NULL
  # Batches of 5 municipalities per worker; after each batch: upload, then progress.
  batches <- split(todo, ceiling(seq_along(todo) / (5 * max(1, WORKERS))))
  tryCatch(for (b in batches) {
    r <- if (is.null(cl)) vapply(b, catastro_one, "", P = P) else unlist(parallel::parLapplyLB(cl, b, catastro_one, P = P))
    upload_batch(b)
    res <- c(res, r); writeLines(r)
    message(sprintf(">> %d of %d municipalities, %d failed so far, %.0f min elapsed",
                    length(res), length(todo), sum(grepl("ERROR", res)),
                    as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }, finally = if (!is.null(cl)) parallel::stopCluster(cl))
  # Keep a log of this run in the bucket.
  flog <- file.path(TMP, paste0("catastro_log_", format(Sys.time(), "%Y%m%d_%H%M"), ".txt"))
  writeLines(res, flog); s3_upload(flog, file.path(S3_CAT, "logs", basename(flog)))
}
errs <- grep("ERROR", res, value = TRUE)


# ==============================================================================
# 3. DISTRICT x YEAR-BUILT TABLE
# ==============================================================================
# Recomputed when new buildings were added in this run, or when it is missing.
step("3. Dwellings by district and year built")
keys <- s3_list(file.path(S3_CAT, "buildings/"))
if (length(keys) && (length(todo_b) > 0 || need_s3(I_CAT))) {
  bld <- bind_rows(lapply(keys, s3_read_parquet))
  log_source("catastro_buildings", file.path(S3_CAT, "buildings/"),
             "Catastro INSPIRE buildings via CatastRo::catr_atom_get_buildings", nrow(bld))
  message("Buildings with dwellings: ", format(nrow(bld), big.mark = ","), "; not placed in a ",
          REF_YEAR, " district: ", sum(is.na(bld$dist_key)), " (", round(100 * mean(is.na(bld$dist_key)), 1), "%)")
  cat_dw <- bld %>% filter(!is.na(dist_key)) %>%
    group_by(dist_key, year_built) %>%
    summarise(dwellings = sum(dwellings), buildings = n(),
              single_dwelling_dw = sum(dwellings[dwellings == 1]), .groups = "drop") %>%
    mutate(mun_key = substr(dist_key, 1, 5), .after = dist_key)
  s3_write_parquet(cat_dw, I_CAT)
  message("Saved ", I_CAT, ": ", n_distinct(cat_dw$dist_key), " districts, ",
          format(sum(cat_dw$dwellings), big.mark = ","), " dwellings")
}
if (DO_PARCELS) log_source("catastro_parcels", file.path(S3_CAT, "parcels/"),
                           "Catastro INSPIRE parcels via CatastRo::catr_atom_get_parcels",
                           length(s3_list(file.path(S3_CAT, "parcels/"))))

if (length(errs)) {
  message("\nFailed municipalities:"); writeLines(head(errs, 30))
  stop_manual(paste0("Catastro data for ", length(errs), " municipalities (listed above)"),
              "Usually a time-out on Catastro's server: run the script again, only these are retried. If the same ones keep failing, check them in the INSPIRE download service: https://www.catastro.hacienda.gob.es/webinspire/index.html",
              paste0("s3://", BUCKET, "/", S3_CAT),
              "The district table above is built from the municipalities that worked; it is rebuilt on the next run.")
}
message("Done.")