# ==============================================================================
# 01_build_panels.R   (code/02_clubs/)
# Builds the balanced quarterly panels of real prices by census district, for
# sale and rent, that the convergence club algorithm needs.
#
# Adapted from Alex's CC_1_paneles_venta_alquiler.R (UGR MoViVes Lab), steps
# 5.2 to 5.5. Steps 3 to 5.1 of his script (reading and merging the Idealista
# deliveries, sections -> districts) are done upstream by 09_idealista.R and
# 01_prepare_data/03_get_idealista.R.
# ==============================================================================
#
# WHAT IT DOES, for each market (sale, rent)
#   1. Keeps districts of urban municipalities (Atlas de las Áreas Urbanas,
#      urban code in panels: urban_codes) and attaches their urban area.
#   2. Reliability threshold: a district-quarter is valid only if its price
#      rests on at least panels: min_listings listings.
#   3. Start quarter: first quarter of the data, OR "auto" (first quarter in
#      which at least panels: start_share of the districts with data have a
#      valid price; used for rent, thin in the first years), OR a fixed
#      quarter such as "2015Q1". Optional end quarter.
#   4. Keeps districts with at least panels: min_valid_quarters valid quarters,
#      fills by linear interpolation the gaps inside the series of at most
#      panels: max_gap quarters (0 = no interpolation; a gap at the start or end
#      is never filled), keeps only complete series (balanced panel: required
#      by the Phillips & Sul algorithm), and drops series of which more than
#      panels: max_interp_share was interpolated.
#   5. Deflates with the quarterly CPI of the district's autonomous community,
#      to euros of panels: base_quarter.
#
# These are METHOD CHOICES, not neutral preparation: they are in config.yml so
# that they can be varied for robustness checks.
#
# INPUTS (bucket, from 01_prepare_data/)
#   intermediate/idealista_district_q.parquet   03_get_idealista.R
#   intermediate/atlas.parquet                  01_get_public_data.R
#   intermediate/cpi_quarterly.parquet          01_get_public_data.R
#
# OUTPUTS (bucket)
#   processed/panel_prices.parquet              market, dist_key, mun_key, municipality,
#                                               urban_area, ccaa_code, year, quarter,
#                                               price_nominal, price_real, ln_price_real,
#                                               n_listings, interpolated
#   output/panels/attrition_<market>.csv        districts kept at each step
#   output/panels/coverage_<market>.csv         share of districts with a valid price, by quarter
#   output/panels/sample_funnel.csv             districts left at each stage, one row per market
#
# NEEDS IN config.yml (defaults = Alex's values)
#   panels:
#     markets: [sale, rent]
#     urban_codes: [1]
#     min_listings: 5
#     min_valid_quarters: 20
#     start: {sale: null, rent: auto}    # null = first quarter; auto = coverage rule; or "2015Q1"
#     end: null                          # null = last quarter of the data; or e.g. "2026Q1"
#     start_share: 0.5
#     base_quarter: "2022Q1"
#     max_gap: null                      # null = any gap inside the series (Alex); 0 = none; 1, 2...
#     max_interp_share: null             # null = no limit (Alex); e.g. 0.1
# ==============================================================================

source("code/00_setup.R")

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS
# ==============================================================================
PN <- cfg$panels %||% list()
MARKETS <- unlist(PN$markets %||% c("sale", "rent"))
URBAN   <- as.character(unlist(PN$urban_codes %||% 1))
MIN_N   <- PN$min_listings %||% 5
MIN_Q   <- PN$min_valid_quarters %||% 20
START   <- PN$start %||% list(sale = NULL, rent = "auto")
END     <- PN$end %||% NULL
SHARE   <- PN$start_share %||% 0.5
BASE_Q  <- PN$base_quarter %||% "2022Q1"
MAX_GAP   <- PN$max_gap %||% Inf            # longest gap filled (quarters); 0 = no interpolation
MAX_SHARE <- PN$max_interp_share %||% 1     # largest share of a series that may be interpolated
MIN_DIST  <- cfg$clubs$min_dist_per_area %||% 5   # smallest urban area kept by 22_do_clubs.R
REF_YEAR  <- cfg$districts$reference_year %||% 2011

# Linear interpolation of the gaps inside a series (sorted, one value per
# quarter) that are at most max_gap long. Leading and trailing gaps, and longer
# gaps, stay NA.
fill_gaps <- function(v, max_gap) {
  ok <- !is.na(v)
  if (sum(ok) < 2 || max_gap < 1) return(v)
  r <- rle(is.na(v))
  ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  fill <- rep(FALSE, length(v))
  for (k in which(r$values)) {
    interior <- starts[k] > 1 && ends[k] < length(v)
    if (interior && r$lengths[k] <= max_gap) fill[starts[k]:ends[k]] <- TRUE
  }
  out <- v
  out[fill] <- approx(which(ok), v[ok], xout = which(fill))$y
  out
}

S3_OUT  <- cfg$s3$output %||% file.path(dirname(S3_INTER), "output")
O_PANEL <- file.path(S3_PROC, "panel_prices.parquet")

# Quarters as integers (year * 4 + quarter - 1), so that gaps are easy to see.
qnum   <- function(y, q) as.integer(y) * 4L + as.integer(q) - 1L
qlab   <- function(t) paste0(t %/% 4L, "Q", t %% 4L + 1L)
parse_q <- function(s) {
  m <- str_match(toupper(str_trim(s)), "^(\\d{4})\\s*[-]?\\s*[QT](\\d)$")
  if (is.na(m[1, 1])) stop("Quarter not understood: '", s, "' (expected e.g. 2015Q1)")
  qnum(m[1, 2], m[1, 3])
}

# Writes a small table as CSV to the bucket.
s3_write_csv <- function(x, object) {
  f <- file.path(tempdir(), basename(object)); write_csv(x, f); s3_upload(f, object)
}


# ==============================================================================
# 1. INPUTS
# ==============================================================================
step("1. Inputs")
idea <- s3_read_parquet(file.path(S3_INTER, "idealista_district_q.parquet"))
cpi  <- s3_read_parquet(file.path(S3_INTER, "cpi_quarterly.parquet")) %>%
  mutate(ccaa_code = str_pad(as.character(ccaa_code), 2, pad = "0"), t = qnum(year, quarter))
atlas_raw <- s3_read_parquet(file.path(S3_INTER, "atlas.parquet"))

# Atlas: urban municipalities, their name and urban area. Column names were
# cleaned in 01_get_public_data.R (lower case, underscores), as in Alex's script.
pick_col <- function(cands, label) {
  hit <- cands[cands %in% names(atlas_raw)][1]
  if (is.na(hit)) stop("Atlas: no ", label, " column. Columns: ", paste(names(atlas_raw), collapse = ", "))
  hit
}
a_name <- pick_col(c("municipio", "denominacion_municipio", "denominacion", "nombre_municipio"), "municipality name")
a_area <- pick_col(c("denominacion_urbana", "area_urbana", "nombre_area_urbana", "denominacion_area_urbana",
                     "gran_area_urbana", "ambito_urbano"), "urban area name")
# Removes the Atlas prefix "Municipio urbano perteneciente al Área Urbana de ..."
clean_area <- function(x) str_squish(str_remove(x, regex(
  "^municipio urbano pertenecient[ea] (al|a la) (gran )?[aá]rea urbana( (de|del)\\b)?\\s*[:.-]?\\s*", ignore_case = TRUE)))
atlas <- atlas_raw %>%
  transmute(mun_key, municipality = str_squish(.data[[a_name]]), urban_cat,
            urban_area = clean_area(.data[[a_area]])) %>%
  filter(urban_cat %in% URBAN, !is.na(urban_area), !norm_txt(urban_area) %in% c("", "no urbano", "municipio no urbano")) %>%
  distinct(mun_key, .keep_all = TRUE)
message("Atlas: ", nrow(atlas), " urban municipalities in ", n_distinct(atlas$urban_area), " urban areas")

# Province -> autonomous community (INE codes), for the CPI. From Alex's script (checked).
prov_to_ccaa <- tibble(prov = sprintf("%02d", 1:52), ccaa_code = c(
  "16","08","10","01","07","11","04","09","07","11","01","10","08","01","12","08","09","01","08","01","16","02","01","07",
  "09","17","12","13","01","14","15","12","03","07","05","12","07","05","06","07","01","07","09","02","08","10","07","16",
  "07","02","18","19"))

cpi_base <- cpi %>% filter(t == parse_q(BASE_Q)) %>% select(ccaa_code, cpi_base = cpi)
if (!nrow(cpi_base)) stop("The CPI has no complete ", BASE_Q, ": change panels: base_quarter or rerun 01_get_public_data.R")


# ==============================================================================
# 2. ONE PANEL PER MARKET
# ==============================================================================
build_panel <- function(m) {
  step(paste0("2. Panel: ", m))
  d <- idea %>%
    transmute(dist_key, mun_key, t = qnum(year, quarter),
              price = .data[[m]], n = .data[[paste0("n_", m)]]) %>%
    inner_join(atlas %>% select(mun_key, municipality, urban_area), by = "mun_key") %>%
    mutate(price_valid = if_else(!is.na(price) & price > 0 & coalesce(n, 0) >= MIN_N, price, NA_real_))
  n0 <- n_distinct(d$dist_key)
  
  # Coverage: among districts with at least one valid price, share priced in each quarter.
  with_any <- unique(d$dist_key[!is.na(d$price_valid)])
  cover <- d %>% filter(dist_key %in% with_any) %>% group_by(t) %>%
    summarise(n_valid = sum(!is.na(price_valid)), .groups = "drop") %>%
    mutate(share = n_valid / length(with_any), quarter = qlab(t)) %>% arrange(t)
  s3_write_csv(cover %>% select(quarter, n_valid, share), file.path(S3_OUT, "panels", paste0("coverage_", m, ".csv")))
  
  sq <- START[[m]]
  start <- if (is.null(sq) || is.na(sq)) min(d$t) else if (identical(sq, "auto")) {
    ok <- cover$t[cover$share >= SHARE]
    if (!length(ok)) stop(m, ": no quarter reaches the coverage rule; lower panels: start_share or set panels: start")
    min(ok)
  } else parse_q(sq)
  end <- if (is.null(END) || is.na(END)) max(d$t) else parse_q(END)
  message(m, ": series from ", qlab(start), " (", round(100 * cover$share[cover$t == start]), "% of districts priced) to ",
          qlab(end), " (", round(100 * cover$share[cover$t == end]), "%)")
  d <- d %>% filter(t >= start, t <= end)
  
  # Districts with enough valid quarters; complete grid; linear interpolation of
  # the gaps INSIDE the series that are at most MAX_GAP quarters long (gaps at
  # the start or end are never filled); then complete series only, and at most
  # MAX_SHARE of each series interpolated.
  allq <- seq(start, end)
  n_valid <- d %>% group_by(dist_key) %>% summarise(k = sum(!is.na(price_valid)), .groups = "drop")
  n_any <- sum(n_valid$k > 0)
  good  <- n_valid$dist_key[n_valid$k >= MIN_Q]
  bal <- d %>% filter(dist_key %in% good) %>%
    select(dist_key, mun_key, municipality, urban_area, t, price_valid, n) %>%
    group_by(dist_key, mun_key, municipality, urban_area) %>%
    complete(t = allq) %>% arrange(t, .by_group = TRUE) %>%
    mutate(price_nominal = fill_gaps(price_valid, MAX_GAP),
           interpolated  = is.na(price_valid) & !is.na(price_nominal),
           n = coalesce(n, 0)) %>%
    ungroup()
  shares <- bal %>% group_by(dist_key) %>%
    summarise(complete = all(!is.na(price_nominal)), share = mean(interpolated), .groups = "drop")
  n_complete <- sum(shares$complete)
  keep <- shares$dist_key[shares$complete & shares$share <= MAX_SHARE]
  bal <- bal %>% filter(dist_key %in% keep)
  
  # Deflation with the CPI of the autonomous community.
  out <- bal %>%
    mutate(prov = substr(dist_key, 1, 2)) %>% left_join(prov_to_ccaa, by = "prov") %>%
    left_join(cpi %>% select(ccaa_code, t, cpi), by = c("ccaa_code", "t")) %>%
    left_join(cpi_base, by = "ccaa_code") %>%
    mutate(market = m, year = t %/% 4L, quarter = t %% 4L + 1L,
           price_real = price_nominal * cpi_base / cpi, ln_price_real = log(price_real)) %>%
    select(market, dist_key, mun_key, municipality, urban_area, ccaa_code, year, quarter,
           price_nominal, price_real, ln_price_real, n_listings = n, interpolated)
  if (any(!is.finite(out$price_real))) {
    miss <- out %>% filter(!is.finite(price_real)) %>% distinct(ccaa_code, year, quarter)
    stop(m, ": CPI missing for ", nrow(miss), " region-quarters (e.g. ",
         paste(head(paste0(miss$ccaa_code, " ", miss$year, "Q", miss$quarter), 3), collapse = ", "),
         "). Rerun 01_get_public_data.R with refresh: true, or set panels: end earlier.")
  }
  
  attr_t <- tibble(step = c("Urban districts with Idealista data",
                            paste0("At least one valid quarter (>= ", MIN_N, " listings)"),
                            paste0(">= ", MIN_Q, " valid quarters"),
                            paste0("Complete series after filling gaps of <= ", MAX_GAP, " quarters"),
                            paste0("At most ", round(100 * MAX_SHARE), "% interpolated (final panel)")),
                   districts = c(n0, n_any, length(good), n_complete, n_distinct(out$dist_key))) %>%
    mutate(pct_initial = round(100 * districts / n0, 1))
  s3_write_csv(attr_t, file.path(S3_OUT, "panels", paste0("attrition_", m, ".csv")))
  print(as.data.frame(attr_t), row.names = FALSE)
  message(sprintf("%s: %d districts, %d urban areas, %s to %s (%d quarters), %.1f%% of prices interpolated",
                  m, n_distinct(out$dist_key), n_distinct(out$urban_area), qlab(start), qlab(end),
                  length(allq), 100 * mean(out$interpolated)))
  out
}

panels <- bind_rows(lapply(MARKETS, build_panel))

# ==============================================================================
# 2b. SAMPLE FUNNEL
# Districts left at each stage, one row per market. Each column is a subset of
# the previous one:
#   districts       all districts of the reference map (2011 edition)
#   with_listings   ... with at least one quarter with a price in Idealista
#   in_urban_area   ... in an urban municipality of the Atlas
#   final_sample    ... in the panel (all criteria) AND in an urban area with at
#                   least clubs: min_dist_per_area districts, i.e. the districts
#                   used by the club algorithm (same rule as 22_do_clubs.R)
# ==============================================================================
step("2b. Sample funnel")
ref_d <- s3_read_parquet(file.path(S3_INTER, paste0("districts_", REF_YEAR, ".parquet"))) %>%
  distinct(dist_key)

funnel_row <- function(m) {
  listed <- idea %>%
    filter(dist_key %in% ref_d$dist_key, !is.na(.data[[m]]), .data[[m]] > 0) %>%
    distinct(dist_key, mun_key)
  urban <- listed %>% filter(mun_key %in% atlas$mun_key)
  p     <- panels %>% filter(market == m) %>% distinct(dist_key, urban_area)
  big   <- p %>% count(urban_area) %>% filter(n >= MIN_DIST) %>% pull(urban_area)
  tibble(market        = m,
         districts     = nrow(ref_d),
         with_listings = n_distinct(listed$dist_key),
         in_urban_area = n_distinct(urban$dist_key),
         final_sample  = sum(p$urban_area %in% big))
}
funnel <- bind_rows(lapply(MARKETS, funnel_row))
s3_write_csv(funnel, file.path(S3_OUT, "panels", "sample_funnel.csv"))
print(as.data.frame(funnel), row.names = FALSE)

# ==============================================================================
# 3. SAVE
# ==============================================================================
step("3. Save")
s3_write_parquet(panels, O_PANEL)
log_source("panel_prices", O_PANEL,
           sprintf("built from idealista_district_q; min_listings=%s, min_valid_quarters=%s, start=%s, base=%s",
                   MIN_N, MIN_Q, paste(names(START), unlist(lapply(START, function(x) x %||% "first")), sep = ":", collapse = "/"), BASE_Q),
           nrow(panels))
message("Saved ", O_PANEL, ". Next: the convergence clubs.")
