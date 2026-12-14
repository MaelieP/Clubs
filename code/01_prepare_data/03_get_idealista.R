# ==============================================================================
# 03_get_idealista.R
# Reads the Idealista price files (licensed data, delivered by Alex), checks
# them and writes one clean table per market (sale, rent) with common keys.
#
# Idealista data are NOT public: they are never downloaded by a script. Upload
# the delivery files by hand to raw/idealista/ in the bucket (Onyxia file
# browser, 'Mes fichiers'), then fill in section 0 below.
#
# Idealista codes districts with the 2012 census district edition; the project
# uses the 2011 edition as its reference, treated as equivalent (decision of
# 14 December 2026). Section 3 checks that every Idealista code exists in the
# 2011 map and lists those that do not.
# ==============================================================================
#
# WHAT IT PRODUCES (in the bucket)
#   intermediate/idealista_sale.parquet   dist_key, mun_key, year, quarter, month, price, (n_obs)
#   intermediate/idealista_rent.parquet   same, for rents
#   intermediate/idealista_unmatched.csv  Idealista district codes absent from the 2011 map
#
# Prices stay NOMINAL here: deflation with the regional CPI is done in 05_merge.R.
# ==============================================================================

source("code/00_setup.R")

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS: describe the delivery files here
# ==============================================================================
# TO FILL IN once the files are in raw/idealista/ (CC_1_paneles_venta_alquiler.R
# from Alex gives the exact file names and columns).
#   file:   file name in raw/idealista/ (csv, xlsx or parquet). Several files
#           for one market: give a vector, they are stacked.
#   cols:   names of the columns in the file, for:
#             dist_code  census district code (7 digits, or anything whose
#                        digits form it)
#             period     date or period: "2015-03", "2015Q1", "2015-T1",
#                        "201503", "2015-03-31"... OR leave NA and give year +
#                        quarter (or month) instead
#             year, quarter, month   only if there is no single period column
#             price      price per m2 (sale: euros/m2; rent: euros/m2/month)
#             n_obs      number of listings behind the price, if delivered (else NA)
IDEALISTA <- list(
  sale = list(file = "TO_FILL_sale.csv",
              cols = c(dist_code = "TO_FILL", period = "TO_FILL", year = NA, quarter = NA, month = NA,
                       price = "TO_FILL", n_obs = NA)),
  rent = list(file = "TO_FILL_rent.csv",
              cols = c(dist_code = "TO_FILL", period = "TO_FILL", year = NA, quarter = NA, month = NA,
                       price = "TO_FILL", n_obs = NA))
)
REF_YEAR <- cfg$districts$reference_year %||% 2011

S3_IDEA <- file.path(S3_RAW, "idealista")
i_idea  <- function(m) file.path(S3_INTER, paste0("idealista_", m, ".parquet"))


# ==============================================================================
# 1. HELPERS
# ==============================================================================
# Reads one file from the bucket, whatever its format. All columns as text,
# so that codes keep their leading zeros.
read_any <- function(object) {
  f <- s3_local_copy(object)
  ext <- tolower(tools::file_ext(f))
  if (ext %in% c("csv", "txt")) {
    first <- readLines(f, n = 1, warn = FALSE)
    delim <- if (lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
    readr::read_delim(f, delim = delim, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  } else if (ext %in% c("xlsx", "xls")) {
    readxl::read_excel(f, col_types = "text")
  } else if (ext == "parquet") {
    dplyr::mutate(arrow::read_parquet(f), dplyr::across(dplyr::everything(), as.character))
  } else stop("Unknown file type: ", object)
}

# Numbers as text, possibly with a decimal comma or thousands separators.
to_num <- function(v) {
  v <- str_trim(as.character(v))
  v <- ifelse(str_detect(v, ",\\d{1,2}$"), str_replace_all(str_replace_all(v, "\\.", ""), ",", "."), v)  # 1.234,5 -> 1234.5
  suppressWarnings(as.numeric(str_replace_all(v, "[^0-9.eE+-]", "")))
}

# Turns a period column into year, quarter and month (month NA for quarterly data).
# Understands: 2015-03, 2015/03, 201503, 2015-03-31, 31/03/2015, 2015Q1, 2015-Q1, 2015T1, 2015-T1, 1T2015.
parse_period <- function(x) {
  x <- toupper(str_trim(as.character(x)))
  year <- quarter <- month <- rep(NA_integer_, length(x))
  q1 <- str_match(x, "^(\\d{4})\\s*[-/ ]?\\s*[QT](\\d)$")            # 2015Q1, 2015-T1
  q2 <- str_match(x, "^(\\d)\\s*[QT]\\s*[-/ ]?(\\d{4})$")            # 1T2015, 1Q 2015
  d1 <- str_match(x, "^(\\d{4})[-/]?(\\d{1,2})([-/]\\d{1,2})?$")     # 2015-03, 201503, 2015-03-31
  d2 <- str_match(x, "^(\\d{1,2})[-/](\\d{1,2})[-/](\\d{4})$")       # 31/03/2015
  i <- !is.na(q1[, 1]); year[i] <- as.integer(q1[i, 2]); quarter[i] <- as.integer(q1[i, 3])
  i <- !is.na(q2[, 1]); year[i] <- as.integer(q2[i, 3]); quarter[i] <- as.integer(q2[i, 2])
  i <- !is.na(d1[, 1]) & is.na(year); year[i] <- as.integer(d1[i, 2]); month[i] <- as.integer(d1[i, 3])
  i <- !is.na(d2[, 1]) & is.na(year); year[i] <- as.integer(d2[i, 4]); month[i] <- as.integer(d2[i, 3])
  month[!is.na(month) & (month < 1 | month > 12)] <- NA
  quarter[is.na(quarter) & !is.na(month)] <- as.integer(ceiling(month[is.na(quarter) & !is.na(month)] / 3))
  quarter[!is.na(quarter) & (quarter < 1 | quarter > 4)] <- NA
  tibble(year = year, quarter = quarter, month = month)
}

# Builds the clean table of one market from its raw file(s) and column names.
prep_idealista <- function(raw, cols, market) {
  cols <- cols[!is.na(cols)]
  miss <- setdiff(cols, names(raw))
  if (length(miss)) stop(market, ": columns not found in the file: ", paste(miss, collapse = ", "),
                         ". Columns are: ", paste(names(raw), collapse = " | "))
  per <- if ("period" %in% names(cols)) parse_period(raw[[cols[["period"]]]]) else {
    q <- if ("quarter" %in% names(cols)) as.integer(digits(raw[[cols[["quarter"]]]])) else NA_integer_
    m <- if ("month" %in% names(cols)) as.integer(digits(raw[[cols[["month"]]]])) else NA_integer_
    tibble(year = as.integer(digits(raw[[cols[["year"]]]])),
           quarter = ifelse(is.na(q) & !is.na(m), as.integer(ceiling(m / 3)), q), month = m)
  }
  out <- bind_cols(
    tibble(dist_key = make_dist_key(raw[[cols[["dist_code"]]]])),
    per,
    tibble(price = to_num(raw[[cols[["price"]]]]),
           n_obs = if ("n_obs" %in% names(cols)) to_num(raw[[cols[["n_obs"]]]]) else NA_real_)
  ) %>% mutate(mun_key = substr(dist_key, 1, 5), market = market, .after = dist_key)
  
  # Checks, reported rather than silently fixed.
  bad_code   <- sum(is.na(out$dist_key)); bad_period <- sum(is.na(out$year) | is.na(out$quarter))
  bad_price  <- sum(is.na(out$price) | out$price <= 0)
  message(sprintf("%s: %d rows | invalid district code: %d | unreadable period: %d | missing or <= 0 price: %d",
                  market, nrow(out), bad_code, bad_period, bad_price))
  if (bad_period > 0) message("  examples of unreadable periods: ",
                              paste(head(unique(raw[[cols[["period"]] %||% cols[["year"]]]][is.na(per$year) | is.na(per$quarter)]), 5), collapse = ", "))
  out <- out %>% filter(!is.na(dist_key), !is.na(year), !is.na(quarter))
  dup <- out %>% count(dist_key, year, quarter, month) %>% filter(n > 1)
  if (nrow(dup)) warning(market, ": ", nrow(dup), " district x period combinations appear more than once")
  freq <- if (all(is.na(out$month))) "quarterly" else "monthly"
  message(sprintf("  %s data, %d districts in %d municipalities, %d-%d",
                  freq, n_distinct(out$dist_key), n_distinct(out$mun_key), min(out$year), max(out$year)))
  # Price range: a sale price around 1-5 means "1.234" was read as 1.234 instead of 1234.
  message("  price quantiles (1%, 50%, 99%): ",
          paste(round(quantile(out$price, c(.01, .5, .99), na.rm = TRUE), 2), collapse = " / "))
  out
}


# ==============================================================================
# 2. READ AND PREPARE EACH MARKET
# ==============================================================================
step("1. Idealista files")
keys <- tryCatch(
  as.character(aws.s3::get_bucket_df(bucket = BUCKET, prefix = paste0(S3_IDEA, "/"), max = Inf, region = "")$Key),
  error = function(e) character(0))
present <- basename(keys)
message("Files in ", S3_IDEA, ": ", if (length(present)) paste(present, collapse = ", ") else "none")

if (any(grepl("TO_FILL", unlist(IDEALISTA))))
  stop("Fill in section 0 (IDEALISTA) with the file and column names first. Files found: ",
       if (length(present)) paste(present, collapse = ", ") else "none", call. = FALSE)

idea <- list()
for (m in names(IDEALISTA)) {
  files <- IDEALISTA[[m]]$file
  miss  <- setdiff(files, present)
  if (length(miss))
    stop_manual(paste0("Idealista ", m, " file(s): ", paste(miss, collapse = ", ")),
                "Licensed data: ask Alex for the delivery files", paste0("s3://", BUCKET, "/", S3_IDEA, "/"),
                "Upload them with the Onyxia file browser ('Mes fichiers'), with exactly these names.")
  raw <- bind_rows(lapply(file.path(S3_IDEA, files), read_any))
  idea[[m]] <- prep_idealista(raw, IDEALISTA[[m]]$cols, m)
}


# ==============================================================================
# 3. CHECK DISTRICT CODES AGAINST THE REFERENCE MAP (2011)
# ==============================================================================
step(paste0("2. Idealista district codes vs the ", REF_YEAR, " district map"))
ref <- s3_read_parquet(file.path(S3_INTER, paste0("districts_", REF_YEAR, ".parquet")))
unmatched <- list()
for (m in names(idea)) {
  chk <- check_join(distinct(idea[[m]], dist_key), ref, by = "dist_key", label = paste(m, "x districts", REF_YEAR))
  if (nrow(chk$only_x)) unmatched[[m]] <- mutate(chk$only_x, market = m)
}
if (length(unmatched)) {
  um <- bind_rows(unmatched) %>% mutate(mun_key = substr(dist_key, 1, 5))
  f <- file.path(tempdir(), "idealista_unmatched.csv"); write_csv(um, f)
  s3_upload(f, file.path(S3_INTER, "idealista_unmatched.csv"))
  message(nrow(um), " Idealista district codes are not in the ", REF_YEAR,
          " map (probably created or renumbered in 2012): see intermediate/idealista_unmatched.csv. ",
          "They are KEPT in the tables; decide in 04/05 how to handle them.")
} else message("All Idealista district codes exist in the ", REF_YEAR, " map.")


# ==============================================================================
# 4. SAVE
# ==============================================================================
step("3. Save")
for (m in names(idea)) {
  s3_write_parquet(idea[[m]], i_idea(m))
  log_source(paste0("idealista_", m), i_idea(m), paste("Idealista delivery (Alex):", paste(IDEALISTA[[m]]$file, collapse = ", ")),
             nrow(idea[[m]]))
  message("Saved ", i_idea(m))
}
message("Done.")