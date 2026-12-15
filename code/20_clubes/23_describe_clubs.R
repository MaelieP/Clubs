# ==============================================================================
# 03_describe_clubs.R   (code/02_clubs/)
# Turns the raw clubs of 02_find_clubs.R into final, labelled clubs, and
# describes them: log t test of every final club, descriptive tables,
# transition-path figures, and comparisons between runs.
#
# Adapted from Alex's CC_2_clubes_metro_distrito.R (UGR MoViVes Lab),
# sections 2.1-2.5 and 3. The two-scale analysis (variance decomposition,
# sigma convergence, metro club x district club, maps) is in 04_two_scales.R.
# ==============================================================================
#
# FROM RAW CLUBS TO FINAL CLUBS (rules of Alex's script, settings in config.yml)
#   Which raw clubs: clubs: use = "found" (clubs of the algorithm) or "merged"
#   (after merging adjacent clubs). Merging can turn converging clubs into
#   groups with stable dispersion (b not different from 0): compare both.
#   Areas
#     - clubs with fewer than clubs: min_club_areas areas are "Atypical";
#     - divergent areas go to the club with the closest mean real growth
#       (clubs: area_divergent = "nearest") or are "Atypical" ("atypical");
#     - labels by mean real growth, highest first: "Metro 1 (+55% real)".
#   Districts
#     - clubs smaller than max(clubs: min_club_n, clubs: min_club_share x N)
#       are folded into the club with the closest final relative price;
#     - divergent districts go to the club with the closest final relative price;
#     - labels by final relative price, lowest first: "Club 1 (0.44)".
#   Start / end values = mean of the first / last clubs: edge_quarters quarters.
#
# LOG T TABLES
#   For all units and for every FINAL club, the log t test on the series that
#   entered the algorithm (HP-filtered), and, as a check, on the unfiltered
#   series. HP filtering makes the residuals of the log t regression very
#   small, so its t values overstate precision; if b keeps its sign on the
#   unfiltered series, the result does not hinge on the filter.
#   Verdicts: t < -1.65 convergence rejected; b >= 2 convergence in levels;
#   b - 1.65 se > 0 relative convergence; otherwise b not different from 0
#   (stable dispersion).
#
# INPUTS (bucket)
#   processed/clubs/membership_raw.parquet, area_prices_q.parquet,
#   district_relative_q.parquet, filtered_series.parquet   (02_find_clubs.R)
#   processed/panel_prices.parquet                         (01_build_panels.R)
#
# OUTPUTS (bucket)
#   processed/clubs_district.parquet   ONE ROW PER DISTRICT: club_<market>_<spec>
#                                      (final club number) and area_club_<market>_<spec>
#                                      (final club of its urban area; NA = atypical)
#   processed/clubs_area.parquet       one row per urban area: club_<market>_<spec>
#   processed/clubs/final_long.parquet every unit x run: raw club, final club,
#                                      label, divergent / folded / atypical flags,
#                                      start and end values
#   output/clubs/<market>_<spec>/      T11 area log t, T12 area descriptives,
#                                      T21 district log t, T22 district descriptives,
#                                      F11 / F21 transition paths (png)
#   output/clubs/comparison/           logs vs levels, sale vs rent: cross-tables
#                                      and adjusted Rand index (1 = same grouping)
#
# NEEDS IN config.yml (defaults = Alex's values; "use" has no equivalent in his script)
#   clubs:
#     use: merged                # or found
#     min_club_areas: 3
#     area_divergent: nearest    # or atypical
#     min_club_n: 10
#     min_club_share: 0.01
#     edge_quarters: 4
#     (trim_area, trim_district, hac: as in 02_find_clubs.R)
# ==============================================================================

source("code/00_setup.R")

if (!requireNamespace("ConvergenceClubs", quietly = TRUE)) install.packages("ConvergenceClubs")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
suppressPackageStartupMessages({ library(ConvergenceClubs); library(ggplot2) })

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS AND HELPERS
# ==============================================================================
CL <- cfg$clubs %||% list()
USE       <- CL$use %||% "merged"
MIN_AREAS <- CL$min_club_areas %||% 3
AREA_DIV  <- CL$area_divergent %||% "nearest"
MIN_N     <- CL$min_club_n %||% 10
MIN_SHARE <- CL$min_club_share %||% 0.01
EDGE      <- CL$edge_quarters %||% 4
TRIM      <- c(area = CL$trim_area %||% 0.5, district = CL$trim_district %||% (1 / 3))
HAC       <- CL$hac %||% "AQSB"
if (!USE %in% c("found", "merged")) stop("clubs: use must be 'found' or 'merged'")

S3_CLUBS <- file.path(S3_PROC, "clubs")
S3_OUTC  <- file.path(cfg$s3$output %||% file.path(dirname(S3_PROC), "output"), "clubs")
TMP <- file.path(tempdir(), "describe_clubs"); dir.create(TMP, showWarnings = FALSE, recursive = TRUE)

tq <- function(y, q) as.integer(y) * 4L + as.integer(q) - 1L
fmt <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, digits = d, format = "f"))
pct <- function(x, d = 0) paste0(ifelse(round(x, d) > 0, "+", ""), formatC(x, digits = d, format = "f"), "%")
s3_csv <- function(x, object) { f <- file.path(TMP, basename(object)); write_csv(x, f); s3_upload(f, object) }
s3_png <- function(p, object, w, h) {
  f <- file.path(TMP, basename(object)); ggsave(f, p, width = w, height = h, dpi = 200, bg = "white"); s3_upload(f, object)
}

# Mean of the first / last EDGE values of a series ordered in time.
edge_vals <- function(d, unit, v) d %>% arrange(t) %>% group_by(.data[[unit]]) %>%
  summarise(v0 = mean(head(.data[[v]], EDGE)), v1 = mean(tail(.data[[v]], EDGE)), .groups = "drop")

# Units x quarters matrix from a long table (rownames = units).
to_mat <- function(d, unit, v) {
  w <- d %>% select(all_of(c(unit, "t", v))) %>% arrange(t) %>%
    pivot_wider(names_from = t, values_from = all_of(v)) %>% as.data.frame()
  m <- as.matrix(w[, -1, drop = FALSE]); rownames(m) <- as.character(w[[1]]); m[complete.cases(m), , drop = FALSE]
}

# Log t test (ConvergenceClubs: the same test the club algorithm uses).
logt <- function(H, trim) {
  if (is.null(H) || nrow(H) < 2) return(tibble(b = NA_real_, se = NA_real_, t = NA_real_))
  r <- tryCatch(estimateMod(computeH(H, quantity = "H"), time_trim = trim, HACmethod = HAC), error = function(e) NULL)
  if (is.null(r)) return(tibble(b = NA_real_, se = NA_real_, t = NA_real_))
  tibble(b = unname(r[["beta"]]), se = unname(r[["std.err"]]), t = unname(r[["tvalue"]]))
}
verdict <- function(b, se, t) case_when(is.na(t) ~ "not estimable", t < -1.65 ~ "rejected",
                                        b >= 2 ~ "in levels (b >= 2)", b - 1.65 * se > 0 ~ "relative (b > 0)",
                                        TRUE ~ "b not different from 0 (stable dispersion)")
# Log t table: all units, then each group; filtered and unfiltered series.
logt_table <- function(Hf, Hr, groups, levels_, trim, all_label) {
  one <- function(lab, keep) {
    f <- logt(Hf[keep, , drop = FALSE], trim); r <- logt(Hr[intersect(rownames(Hr), rownames(Hf)[keep]), , drop = FALSE], trim)
    tibble(group = lab, units = sum(keep), b = f$b, se = f$se, t = f$t, verdict = verdict(f$b, f$se, f$t),
           b_unfiltered = r$b, se_unfiltered = r$se, t_unfiltered = r$t,
           verdict_unfiltered = verdict(r$b, r$se, r$t))
  }
  g <- groups[rownames(Hf)]
  bind_rows(one(all_label, rep(TRUE, nrow(Hf))),
            bind_rows(lapply(levels_, function(l) if (sum(g == l, na.rm = TRUE) >= 2) one(l, !is.na(g) & g == l))))
}
fmt_logt <- function(d) d %>% mutate(across(c(b, se, b_unfiltered, se_unfiltered), ~ fmt(.x, 3)),
                                     across(c(t, t_unfiltered), ~ fmt(.x, 2)))

# Adjusted Rand index: agreement between two groupings of the same units
# (1 = identical, about 0 = no more than chance). Club numbers do not matter.
ari <- function(a, b) {
  ok <- !is.na(a) & !is.na(b); tab <- table(a[ok], b[ok]); n <- sum(tab)
  if (n < 2) return(NA_real_)
  c2 <- function(x) sum(choose(x, 2)); sij <- c2(tab); sa <- c2(rowSums(tab)); sb <- c2(colSums(tab))
  e <- sa * sb / choose(n, 2); if ((sa + sb) / 2 == e) return(NA_real_)
  (sij - e) / ((sa + sb) / 2 - e)
}

th <- theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))


# ==============================================================================
# 1. INPUTS
# ==============================================================================
step("1. Inputs")
memb  <- s3_read_parquet(file.path(S3_CLUBS, "membership_raw.parquet")) %>%
  mutate(club_raw = if (USE == "found") club_found else club_merged)
areaq <- s3_read_parquet(file.path(S3_CLUBS, "area_prices_q.parquet")) %>% mutate(t = tq(year, quarter))
relq  <- s3_read_parquet(file.path(S3_CLUBS, "district_relative_q.parquet")) %>% mutate(t = tq(year, quarter))
filt  <- s3_read_parquet(file.path(S3_CLUBS, "filtered_series.parquet")) %>% mutate(t = tq(year, quarter))
pan   <- s3_read_parquet(file.path(S3_PROC, "panel_prices.parquet")) %>% mutate(t = tq(year, quarter))
runs  <- distinct(memb, market, spec)
message("Raw clubs used: ", USE, " | runs: ", paste(runs$market, runs$spec, collapse = ", "))


# ==============================================================================
# 2. ONE RUN (market x spec): final clubs, log t, descriptives, figures
# ==============================================================================
describe_run <- function(m, sp) {
  tag <- paste(m, sp, sep = "_"); step(paste0("2. ", tag))
  OUT <- file.path(S3_OUTC, tag)
  sub_t <- sprintf("Idealista, %s, %s; raw clubs: %s; HAC %s", m, sp, USE, HAC)
  
  # ---------- 2.1 Area clubs ----------
  aq <- areaq %>% filter(market == m)
  ag <- edge_vals(aq, "urban_area", "p_area") %>% transmute(unit = urban_area, p0 = v0, p1 = v1, g = 100 * (v1 / v0 - 1))
  ma <- memb %>% filter(market == m, spec == sp, scale == "area") %>% select(unit, club_raw) %>%
    left_join(ag, by = "unit") %>% mutate(divergent = is.na(club_raw))
  cs <- ma %>% filter(!divergent) %>% group_by(club_raw) %>% summarise(n = n(), g = mean(g), .groups = "drop") %>%
    filter(n >= MIN_AREAS)
  if (!nrow(cs)) {
    message("No area club with >= ", MIN_AREAS, " areas: all areas treated as one group")
    ma <- ma %>% mutate(club_final = 1L, label = "All areas", atypical = FALSE)
  } else {
    near_g <- function(x) cs$club_raw[which.min(abs(cs$g - x))]
    ma <- ma %>% mutate(club_use = ifelse(divergent & AREA_DIV == "nearest", vapply(g, near_g, numeric(1)), club_raw))
    lab <- ma %>% filter(club_use %in% cs$club_raw) %>% group_by(club_use) %>% summarise(g = mean(g), .groups = "drop") %>%
      arrange(desc(g)) %>% mutate(club_final = row_number(), label = sprintf("Metro %d (%s real)", club_final, pct(g)))
    ma <- ma %>% left_join(select(lab, club_use, club_final, label), by = "club_use") %>%
      mutate(atypical = is.na(club_final), label = ifelse(atypical, "Atypical", label)) %>% select(-club_use)
  }
  a_lv <- ma %>% filter(!atypical) %>% distinct(club_final, label) %>% arrange(club_final) %>% pull(label)
  if (any(ma$divergent)) message(sum(ma$divergent), " divergent areas (", AREA_DIV, ")")
  
  # ---------- 2.2 District clubs ----------
  rq <- relq %>% filter(market == m)
  re <- edge_vals(rq, "dist_key", "rel") %>% rename(unit = dist_key, r0 = v0, r1 = v1)
  dd <- memb %>% filter(market == m, spec == sp, scale == "district") %>% select(unit, club_raw) %>%
    left_join(re, by = "unit") %>% mutate(divergent = is.na(club_raw))
  cd <- dd %>% filter(!divergent) %>% group_by(club_raw) %>% summarise(n = n(), r1 = mean(r1), .groups = "drop")
  min_size <- max(MIN_N, ceiling(MIN_SHARE * nrow(dd)))
  big <- cd %>% filter(n >= min_size) %>% arrange(r1) %>% mutate(club_final = row_number())
  if (nrow(big) < 1) { message(tag, ": no district club with >= ", min_size, " districts: skipped"); return(NULL) }
  near_r <- function(r) big$club_final[which.min(abs(big$r1 - r))]
  cd <- cd %>% mutate(club_final = vapply(r1, near_r, integer(1)))
  dd <- dd %>% left_join(select(cd, club_raw, club_final), by = "club_raw") %>%
    mutate(folded = !divergent & !club_raw %in% big$club_raw,
           club_final = ifelse(divergent, vapply(r1, near_r, integer(1)), club_final))
  dlab <- dd %>% group_by(club_final) %>% summarise(r1 = mean(r1), .groups = "drop") %>%
    mutate(label = sprintf("Club %d (%s)", club_final, fmt(r1, 2)))
  dd <- dd %>% left_join(select(dlab, club_final, label), by = "club_final")
  d_lv <- dlab$label
  message(sprintf("Districts: %d raw clubs -> %d final clubs (min size %d); %d folded, %d divergent assigned",
                  nrow(cd), nrow(big), min_size, sum(dd$folded), sum(dd$divergent)))
  
  # ---------- 2.3 Log t tables ----------
  fa <- filt %>% filter(market == m, spec == sp, scale == "area")
  fd <- filt %>% filter(market == m, spec == sp, scale == "district")
  Hfa <- to_mat(fa, "unit", "h"); Hfd <- to_mat(fd, "unit", "h")
  # Unfiltered series: log area price (logs) or area price (levels); relative price for districts.
  Hra <- to_mat(aq %>% mutate(v = if (sp == "logs") log(p_area) else p_area), "urban_area", "v")
  Hrd <- to_mat(rq, "dist_key", "rel")
  T11 <- logt_table(Hfa, Hra, setNames(ma$label, ma$unit), c(a_lv, "Atypical"), TRIM[["area"]], "All areas")
  T21 <- logt_table(Hfd, Hrd, setNames(dd$label, dd$unit), d_lv, TRIM[["district"]], "All districts")
  s3_csv(fmt_logt(T11), file.path(OUT, "T11_logt_area.csv"))
  s3_csv(fmt_logt(T21), file.path(OUT, "T21_logt_district.csv"))
  print(as.data.frame(T21 %>% select(group, units, b, t, verdict, b_unfiltered, verdict_unfiltered) %>%
                        mutate(across(c(b, t, b_unfiltered), ~ round(.x, 3)))), row.names = FALSE)
  
  # ---------- 2.4 Descriptives ----------
  pm <- pan %>% filter(market == m)
  n_by_area <- pm %>% distinct(dist_key, urban_area) %>% count(urban_area, name = "n_dist")
  T12 <- ma %>% left_join(n_by_area, by = c(unit = "urban_area")) %>%
    group_by(label = factor(label, levels = c(a_lv, "Atypical", "All areas"))) %>%
    summarise(areas = n(), districts = sum(n_dist, na.rm = TRUE), divergent_assigned = sum(divergent & !atypical),
              price_start = fmt(mean(p0)), price_end = fmt(mean(p1)),
              real_growth_mean_pct = fmt(mean(g), 1), real_growth_sd_pp = fmt(sd(g), 1),
              real_growth_min_max = paste0(fmt(min(g), 0), "; ", fmt(max(g), 0)),
              areas_with_real_loss_pct = fmt(100 * mean(g < 0), 0),
              largest_areas = paste(head(unit[order(-n_dist)], 5), collapse = ", "), .groups = "drop")
  s3_csv(T12, file.path(OUT, "T12_area_descriptives.csv"))
  
  pg <- edge_vals(pm, "dist_key", "price_real") %>% transmute(unit = dist_key, p0 = v0, p1 = v1, g = 100 * (v1 / v0 - 1))
  muni <- pm %>% distinct(dist_key, municipality, urban_area)
  dd <- dd %>% left_join(pg, by = "unit") %>% left_join(muni, by = c(unit = "dist_key"))
  topm <- dd %>% count(label, municipality) %>% group_by(label) %>% slice_max(n, n = 5, with_ties = FALSE) %>%
    summarise(top_municipalities = paste(sprintf("%s (%d)", municipality, n), collapse = ", "), .groups = "drop")
  T22 <- dd %>% group_by(label = factor(label, levels = d_lv)) %>%
    summarise(districts = n(), share_pct = fmt(100 * n() / nrow(dd), 1), areas = n_distinct(urban_area),
              divergent_assigned = sum(divergent), from_folded_clubs = sum(folded),
              rel_price_start = fmt(mean(r0), 3), rel_price_end = fmt(mean(r1), 3),
              rel_price_change_log100 = fmt(mean(100 * log(r1 / r0)), 1),
              price_start = fmt(mean(p0, na.rm = TRUE)), price_end = fmt(mean(p1, na.rm = TRUE)),
              real_growth_mean_pct = fmt(mean(g, na.rm = TRUE), 1), real_growth_median_pct = fmt(median(g, na.rm = TRUE), 1),
              real_growth_sd_pp = fmt(sd(g, na.rm = TRUE), 1), districts_with_real_loss_pct = fmt(100 * mean(g < 0, na.rm = TRUE), 1),
              .groups = "drop") %>%
    left_join(topm, by = "label")
  s3_csv(T22, file.path(OUT, "T22_district_descriptives.csv"))
  
  # ---------- 2.5 Figures: transition paths ----------
  # h = filtered series / cross-sectional mean of all units at each quarter.
  ha <- fa %>% group_by(t) %>% mutate(h_rel = h / mean(h)) %>% ungroup() %>%
    left_join(select(ma, unit, label, atypical), by = "unit") %>% filter(!atypical) %>%
    mutate(date = as.Date(sprintf("%d-%02d-01", year, 3L * quarter - 2L)), label = factor(label, levels = a_lv))
  p <- ggplot(ha, aes(date, h_rel, group = unit, colour = label)) + geom_hline(yintercept = 1, linetype = 2, colour = "grey60") +
    geom_line(alpha = 0.3, linewidth = 0.3) + stat_summary(aes(group = label), fun = mean, geom = "line", linewidth = 1.2) +
    facet_wrap(~ label, nrow = 1) + scale_colour_viridis_d(end = 0.85, guide = "none") +
    labs(x = NULL, y = "h (filtered series / mean of all areas)", title = "Area clubs: transition paths",
         subtitle = paste0(sub_t, ". Thick line: club mean.")) + th
  s3_png(p, file.path(OUT, "F11_area_transition.png"), 3 + 2.5 * length(a_lv), 5)
  
  hd <- fd %>% group_by(t) %>% mutate(h_rel = h / mean(h)) %>% ungroup() %>%
    left_join(select(dd, unit, label), by = "unit") %>%
    mutate(date = as.Date(sprintf("%d-%02d-01", year, 3L * quarter - 2L)), label = factor(label, levels = d_lv))
  p <- ggplot(hd, aes(date, h_rel)) + geom_hline(yintercept = 1, linetype = 2, colour = "grey60") +
    stat_summary(aes(fill = label), fun.data = function(v) data.frame(y = mean(v), ymin = quantile(v, .25), ymax = quantile(v, .75)),
                 geom = "ribbon", alpha = 0.25, colour = NA) +
    stat_summary(aes(colour = label), fun = mean, geom = "line", linewidth = 1.1) +
    facet_wrap(~ label, nrow = 1) + scale_colour_viridis_d(end = 0.85, guide = "none") + scale_fill_viridis_d(end = 0.85, guide = "none") +
    labs(x = NULL, y = "h (filtered relative price / mean of all districts)", title = "District clubs: transition paths",
         subtitle = paste0(sub_t, ". Club mean and interquartile range.")) + th
  s3_png(p, file.path(OUT, "F21_district_transition.png"), 3 + 2.5 * length(d_lv), 5)
  
  bind_rows(
    ma %>% transmute(market = m, spec = sp, scale = "area", unit, club_raw, club_final, label,
                     divergent, folded = FALSE, atypical, start = p0, end = p1),
    dd %>% transmute(market = m, spec = sp, scale = "district", unit, club_raw, club_final, label,
                     divergent, folded, atypical = FALSE, start = r0, end = r1))
}

final <- bind_rows(lapply(seq_len(nrow(runs)), function(i) describe_run(runs$market[i], runs$spec[i]))) %>%
  mutate(raw_clubs_used = USE)


# ==============================================================================
# 3. ONE-ROW-PER-UNIT TABLES
# ==============================================================================
step("3. Tables with one row per district / area")
s3_write_parquet(final, file.path(S3_CLUBS, "final_long.parquet"))

wide_clubs <- function(sc) final %>% filter(scale == sc) %>%
  transmute(unit, col = paste("club", market, spec, sep = "_"), club_final) %>%
  pivot_wider(names_from = col, values_from = club_final)

area_w <- wide_clubs("area") %>% rename(urban_area = unit)
s3_write_parquet(area_w, file.path(S3_PROC, "clubs_area.parquet"))

# Districts: every district of the panels, its clubs, and the final club of its area.
dist_info <- pan %>% distinct(dist_key, mun_key, municipality, urban_area)
area_long <- final %>% filter(scale == "area") %>%
  transmute(urban_area = unit, col = paste("area_club", market, spec, sep = "_"), club_final)
dist_w <- dist_info %>%
  left_join(wide_clubs("district") %>% rename(dist_key = unit), by = "dist_key") %>%
  left_join(area_long %>% pivot_wider(names_from = col, values_from = club_final), by = "urban_area")
s3_write_parquet(dist_w, file.path(S3_PROC, "clubs_district.parquet"))
message("clubs_district: ", nrow(dist_w), " districts; columns: ", paste(names(dist_w), collapse = ", "))
log_source("clubs_district", file.path(S3_PROC, "clubs_district.parquet"),
           paste0("03_describe_clubs.R; raw clubs: ", USE, "; min_club_n=", MIN_N, ", min_club_share=", MIN_SHARE,
                  ", min_club_areas=", MIN_AREAS, ", area_divergent=", AREA_DIV), nrow(dist_w))


# ==============================================================================
# 4. COMPARISONS BETWEEN RUNS
# ==============================================================================
step("4. Comparisons between runs")
compare <- function(a, b, sc, name) {
  x <- final %>% filter(scale == sc, market == a$market, spec == a$spec) %>% select(unit, A = label)
  y <- final %>% filter(scale == sc, market == b$market, spec == b$spec) %>% select(unit, B = label)
  j <- inner_join(x, y, by = "unit"); if (!nrow(j)) return(NULL)
  s3_csv(j %>% count(A, B) %>% pivot_wider(names_from = B, values_from = n, values_fill = 0) %>%
           rename(!!paste(a$market, a$spec, "\\", b$market, b$spec) := A),
         file.path(S3_OUTC, "comparison", paste0(name, "_", sc, ".csv")))
  tibble(comparison = name, scale = sc, common_units = nrow(j), adjusted_rand_index = ari(j$A, j$B))
}
cmp <- list()
for (mk in unique(runs$market)) if (all(c("logs", "levels") %in% runs$spec[runs$market == mk]))
  for (sc in c("area", "district"))
    cmp[[length(cmp) + 1]] <- compare(list(market = mk, spec = "logs"), list(market = mk, spec = "levels"), sc, paste0(mk, "_logs_vs_levels"))
for (sp in unique(runs$spec)) if (all(c("sale", "rent") %in% runs$market[runs$spec == sp]))
  for (sc in c("area", "district"))
    cmp[[length(cmp) + 1]] <- compare(list(market = "sale", spec = sp), list(market = "rent", spec = sp), sc, paste0("sale_vs_rent_", sp))
cmp <- bind_rows(cmp)
if (nrow(cmp)) {
  s3_csv(cmp %>% mutate(adjusted_rand_index = fmt(adjusted_rand_index, 3)), file.path(S3_OUTC, "comparison", "adjusted_rand_index.csv"))
  print(as.data.frame(cmp %>% mutate(adjusted_rand_index = round(adjusted_rand_index, 3))), row.names = FALSE)
}

# Summary of every run.
summ <- final %>% group_by(market, spec, scale) %>%
  summarise(units = n(), final_clubs = n_distinct(club_final[!is.na(club_final)]), divergent_assigned = sum(divergent & !atypical),
            folded = sum(folded), atypical = sum(atypical), .groups = "drop")
s3_csv(summ, file.path(S3_OUTC, "summary_runs.csv"))
print(as.data.frame(summ), row.names = FALSE)
message("Done. Tables and figures in ", S3_OUTC)