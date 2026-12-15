# ==============================================================================
# 03_get_idealista.R
# Checks the Idealista base (census section x quarter, 2012-2026) and
# aggregates it to census districts, the unit of the convergence clubs.
#
# Input (built beforehand from the Idealista deliveries, licensed data):
#   raw/idealista/idealista_secQ.parquet
#   columns: sec, dist, mun (codes, text), year, quarter (int), period (date),
#            sale, rent (prices), n_sale, n_rent (number of listings), src (text)
#
# Idealista codes sections and districts with the 2012 edition; the project
# uses the 2011 edition as its reference, treated as equivalent (decision of
# 14 December 2026). Section 3 checks the codes against the 2011 map.
# ==============================================================================
#
# WHAT IT PRODUCES (in the bucket)
#   intermediate/idealista_district_q.parquet   dist_key x quarter: sale, rent (weighted
#                                               means of section prices), n_sale, n_rent,
#                                               n_sec_sale, n_sec_rent
#   intermediate/idealista_unmatched.csv        district codes absent from the 2011 map
#
# AGGREGATION RULE
#   District price = mean of its section prices, weighted by the number of
#   listings (n_sale, n_rent). Sections with a price but no count get weight 1
#   (reported). If section prices are medians, the result is a weighted mean of
#   medians, not a district median: to mention in the paper.
#
# Prices stay NOMINAL here: deflation with the regional CPI is done in 05_merge.R.
# ==============================================================================

source("code/00_setup.R")

`%||%` <- function(a, b) if (is.null(a)) b else a

REF_YEAR <- cfg$districts$reference_year %||% 2011
R_IDEA   <- file.path(S3_RAW, "idealista", "idealista_secQ.parquet")
I_IDEA   <- file.path(S3_INTER, "idealista_district_q.parquet")
I_UNM    <- file.path(S3_INTER, "idealista_unmatched.csv")


# ==============================================================================
# 1. READ AND SET THE KEYS
# ==============================================================================
step("1. Idealista base (sections x quarter)")
if (!s3_exists(R_IDEA))
  stop_manual("Idealista base by census section and quarter", "your own preparation of the Idealista deliveries",
              paste0("s3://", BUCKET, "/", R_IDEA))

sec <- s3_read_parquet(R_IDEA)
need_cols <- c("sec", "dist", "mun", "year", "quarter", "sale", "rent", "n_sale", "n_rent")
miss <- setdiff(need_cols, names(sec))
if (length(miss)) stop("Columns missing in ", R_IDEA, ": ", paste(miss, collapse = ", "))

sec <- sec %>%
  mutate(sec_key  = pad_code(sec, 10),
         dist_key = make_dist_key(dist),
         mun_key  = make_mun_key(mun),
         year = as.integer(year), quarter = as.integer(quarter))
message(format(nrow(sec), big.mark = ","), " rows, ", n_distinct(sec$sec_key), " sections, ",
        n_distinct(sec$dist_key), " districts, ", n_distinct(sec$mun_key), " municipalities, ",
        min(sec$year), "Q", min(sec$quarter[sec$year == min(sec$year)]), " to ",
        max(sec$year), "Q", max(sec$quarter[sec$year == max(sec$year)]))
if ("src" %in% names(sec)) { message("Values of src:"); print(count(sec, src)) }


# ==============================================================================
# 2. CHECKS (reported, not silently fixed)
# ==============================================================================
step("2. Checks")
chk <- c(
  invalid_section_code  = sum(is.na(sec$sec_key)),
  invalid_district_code = sum(is.na(sec$dist_key)),
  # The district code must be the first 7 digits of the section code.
  dist_not_prefix_of_sec = sum(!is.na(sec$sec_key) & !is.na(sec$dist_key) & substr(sec$sec_key, 1, 7) != sec$dist_key),
  mun_not_prefix_of_dist = sum(!is.na(sec$dist_key) & !is.na(sec$mun_key) & substr(sec$dist_key, 1, 5) != sec$mun_key),
  invalid_quarter        = sum(is.na(sec$quarter) | !sec$quarter %in% 1:4),
  duplicated_sec_quarter = sum(duplicated(sec[, c("sec_key", "year", "quarter")])),
  sale_le_0 = sum(sec$sale <= 0, na.rm = TRUE), rent_le_0 = sum(sec$rent <= 0, na.rm = TRUE),
  sale_without_n = sum(!is.na(sec$sale) & (is.na(sec$n_sale) | sec$n_sale <= 0)),
  rent_without_n = sum(!is.na(sec$rent) & (is.na(sec$n_rent) | sec$n_rent <= 0))
)
if ("period" %in% names(sec)) {
  p <- as.Date(sec$period)
  chk["period_not_matching_year_quarter"] <-
    sum(!is.na(p) & (as.integer(format(p, "%Y")) != sec$year | ceiling(as.integer(format(p, "%m")) / 3) != sec$quarter))
}
print(data.frame(check = names(chk), n = unname(chk)), row.names = FALSE)
for (m in c("sale", "rent"))
  message(m, " price quantiles (1%, 50%, 99%): ",
          paste(round(quantile(sec[[m]], c(.01, .5, .99), na.rm = TRUE), 2), collapse = " / "),
          " | non-missing: ", round(100 * mean(!is.na(sec[[m]])), 1), "% of rows")
if (chk[["duplicated_sec_quarter"]] > 0) stop("Duplicated section x quarter rows: fix the base before aggregating.")


# ==============================================================================
# 3. DISTRICT CODES AGAINST THE REFERENCE MAP (2011)
# ==============================================================================
step(paste0("3. Idealista districts vs the ", REF_YEAR, " district map"))
ref <- s3_read_parquet(file.path(S3_INTER, paste0("districts_", REF_YEAR, ".parquet")))
j <- check_join(distinct(filter(sec, !is.na(dist_key)), dist_key), ref, by = "dist_key",
                label = paste("Idealista x districts", REF_YEAR))
if (nrow(j$only_x)) {
  um <- j$only_x %>% mutate(mun_key = substr(dist_key, 1, 5)) %>%
    left_join(sec %>% group_by(dist_key) %>%
                summarise(n_quarters_sale = sum(!is.na(sale)), n_listings_sale = sum(n_sale, na.rm = TRUE), .groups = "drop"),
              by = "dist_key")
  f <- file.path(tempdir(), basename(I_UNM)); write_csv(um, f); s3_upload(f, I_UNM)
  message(nrow(um), " Idealista districts are not in the ", REF_YEAR, " map (see ", I_UNM,
          "). They are KEPT; decide later how to handle them.")
} else message("All Idealista districts exist in the ", REF_YEAR, " map.")


# ==============================================================================
# 4. AGGREGATE SECTIONS TO DISTRICTS
# ==============================================================================
step("4. Sections -> districts")
# Weighted mean of section prices; weight = number of listings, 1 if missing.
wmean <- function(price, n) {
  ok <- !is.na(price)
  if (!any(ok)) return(NA_real_)
  w <- ifelse(is.na(n[ok]) | n[ok] <= 0, 1, n[ok])
  sum(price[ok] * w) / sum(w)
}
dq <- sec %>% filter(!is.na(dist_key)) %>%
  group_by(dist_key, mun_key, year, quarter) %>%
  # New names first: summarise() would otherwise reuse the district value of
  # 'sale' in the following lines instead of the section values.
  summarise(sale_d = wmean(sale, n_sale), rent_d = wmean(rent, n_rent),
            n_sale_d = sum(n_sale[!is.na(sale)], na.rm = TRUE), n_rent_d = sum(n_rent[!is.na(rent)], na.rm = TRUE),
            n_sec_sale = sum(!is.na(sale)), n_sec_rent = sum(!is.na(rent)),
            .groups = "drop") %>%
  rename(sale = sale_d, rent = rent_d, n_sale = n_sale_d, n_rent = n_rent_d) %>%
  arrange(dist_key, year, quarter)

# Coverage: how many districts have a complete quarterly series (needed by Phillips & Sul).
n_q <- n_distinct(paste(sec$year, sec$quarter))
cov <- dq %>% group_by(dist_key) %>%
  summarise(q_sale = sum(!is.na(sale)), q_rent = sum(!is.na(rent)), .groups = "drop")
message(nrow(dq), " district x quarter rows, ", n_distinct(dq$dist_key), " districts, ", n_q, " quarters")
message("Districts with a price in every quarter: sale ", sum(cov$q_sale == n_q),
        ", rent ", sum(cov$q_rent == n_q))

s3_write_parquet(dq, I_IDEA)
log_source("idealista_district_q", I_IDEA, paste("aggregated from", R_IDEA, "(weights: n_sale / n_rent)"), nrow(dq))
message("Saved ", I_IDEA)
