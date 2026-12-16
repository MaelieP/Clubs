# ==============================================================================
# 03_describe_clubs.R   (code/02_clubs/)
# Turns the raw clubs of 02_find_clubs.R into final, labelled clubs, tests
# every final club (log t), writes the one-row-per-unit tables, and compares
# runs. CALCULATION ONLY: descriptive tables, figures and comments are in the
# Quarto report reports/clubs.qmd, which reads what this script writes.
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
#   Assigning a unit to a club after the algorithm, two rules:
#     "test"     (default) the unit joins a club only if the club with it still
#                passes the log t test (von Lyncker and Thoennessen 2017: the pair
#                unit x club with the highest t above -1.65 first, then repeat);
#                units that pass with no club are left out. Same criterion as the
#                algorithm, so final clubs keep passing the test. With use: merged,
#                ConvergenceClubs has already done this for divergent units
#                (mergeDivergent = TRUE in 02_find_clubs.R).
#     "nearest"  Alex's rule: closest mean real growth (areas) or closest final
#                relative price (districts). Final clubs may then FAIL the test.
#   Areas
#     - clubs with fewer than clubs: min_club_areas areas are "Atypical";
#     - divergent areas: clubs: area_divergent = "test", "nearest" or "atypical"
#       (left out); areas left out are "Atypical";
#     - labels by mean real growth, highest first: "Metro 1 (+55% real)".
#   Districts
#     - clubs smaller than max(clubs: min_club_n, clubs: min_club_share x N),
#       and divergent districts: clubs: district_assign = "test" (left
#       "Unassigned" if they pass with no club) or "nearest";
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
#   output/clubs/<market>_<spec>/      T11 area log t, T21 district log t
#   output/clubs/comparison/           logs vs levels, sale vs rent: cross-tables
#                                      and adjusted Rand index (1 = same grouping)
#
# NEEDS IN config.yml (defaults = Alex's values, except the assignment rules)
#   clubs:
#     use: merged                # or found
#     min_club_areas: 3
#     area_divergent: test       # or nearest (Alex), atypical
#     district_assign: test      # or nearest (Alex)
#     min_club_n: 10
#     min_club_share: 0.01
#     edge_quarters: 4
#     (trim_area, trim_district, hac: as in 02_find_clubs.R)
# ==============================================================================

source("code/00_setup.R")

if (!requireNamespace("ConvergenceClubs", quietly = TRUE)) install.packages("ConvergenceClubs")
suppressPackageStartupMessages(library(ConvergenceClubs))

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS AND HELPERS
# ==============================================================================
CL <- cfg$clubs %||% list()
USE       <- CL$use %||% "merged"
MIN_AREAS <- CL$min_club_areas %||% 3
AREA_DIV  <- CL$area_divergent %||% "test"
DIST_ASSIGN <- CL$district_assign %||% "test"
if (!AREA_DIV %in% c("test", "nearest", "atypical")) stop("clubs: area_divergent must be test, nearest or atypical")
if (!DIST_ASSIGN %in% c("test", "nearest")) stop("clubs: district_assign must be test or nearest")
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

# Assigns units to clubs with the log t test (von Lyncker and Thoennessen 2017,
# the rule ConvergenceClubs applies to divergent units when merging):
#   1. for every unit to assign and every candidate club, t of the log t test on
#      the club plus that unit;
#   2. the pair with the highest t above -1.65 is accepted: the unit joins the club;
#   3. repeat until no pair passes. Units left are not assigned (NA).
# club: named vector (names = units), club id or NA for the units to assign.
assign_by_test <- function(H, club, cand, trim) {
  todo <- names(club)[is.na(club)]
  if (!length(todo) || !length(cand)) return(club)
  tval <- function(d, k) {
    u <- c(names(club)[!is.na(club) & club == k], d)
    if (!all(u %in% rownames(H))) return(NA_real_)
    logt(H[u, , drop = FALSE], trim)$t
  }
  tm <- matrix(NA_real_, length(todo), length(cand), dimnames = list(todo, as.character(cand)))
  for (k in cand) for (d in todo) tm[d, as.character(k)] <- tval(d, k)
  repeat {
    if (!nrow(tm) || all(is.na(tm)) || max(tm, na.rm = TRUE) <= -1.65) break
    ij <- which(tm == max(tm, na.rm = TRUE), arr.ind = TRUE)[1, ]
    d <- rownames(tm)[ij[1]]; k <- colnames(tm)[ij[2]]
    club[d] <- as.integer(k)
    tm <- tm[-ij[1], , drop = FALSE]
    for (dd in rownames(tm)) tm[dd, k] <- tval(dd, as.integer(k))   # only the club that changed
  }
  club
}

# Adjusted Rand index: agreement between two groupings of the same units
# (1 = identical, about 0 = no more than chance). Club numbers do not matter.
ari <- function(a, b) {
  ok <- !is.na(a) & !is.na(b); tab <- table(a[ok], b[ok]); n <- sum(tab)
  if (n < 2) return(NA_real_)
  c2 <- function(x) sum(choose(x, 2)); sij <- c2(tab); sa <- c2(rowSums(tab)); sb <- c2(colSums(tab))
  e <- sa * sb / choose(n, 2); if ((sa + sb) / 2 == e) return(NA_real_)
  (sij - e) / ((sa + sb) / 2 - e)
}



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
  
  # Series that entered the algorithm (filtered), used by the log t tests below.
  fa <- filt %>% filter(market == m, spec == sp, scale == "area")
  fd <- filt %>% filter(market == m, spec == sp, scale == "district")
  Hfa <- to_mat(fa, "unit", "h"); Hfd <- to_mat(fd, "unit", "h")
  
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
    if (AREA_DIV == "test") {
      # Divergent areas join a club only if the club with them passes the log t test.
      # Areas of clubs that are too small stay Atypical.
      cand <- ma %>% filter(divergent | club_raw %in% cs$club_raw)
      res  <- assign_by_test(Hfa, setNames(cand$club_raw, cand$unit), cs$club_raw, TRIM[["area"]])
      ma <- ma %>% mutate(club_use = unname(res[unit]))
      message(sum(ma$divergent), " divergent areas: ", sum(ma$divergent & !is.na(ma$club_use)),
              " joined a club by the log t test, ", sum(ma$divergent & is.na(ma$club_use)), " left Atypical")
    } else {
      near_g <- function(x) cs$club_raw[which.min(abs(cs$g - x))]
      ma <- ma %>% mutate(club_use = ifelse(divergent & AREA_DIV == "nearest", vapply(g, near_g, numeric(1)), club_raw))
    }
    lab <- ma %>% filter(club_use %in% cs$club_raw) %>% group_by(club_use) %>% summarise(g = mean(g), .groups = "drop") %>%
      arrange(desc(g)) %>% mutate(club_final = row_number(), label = sprintf("Metro %d (%s real)", club_final, pct(g)))
    ma <- ma %>% left_join(select(lab, club_use, club_final, label), by = "club_use") %>%
      mutate(atypical = is.na(club_final), label = ifelse(atypical, "Atypical", label)) %>% select(-club_use)
  }
  a_lv <- ma %>% filter(!atypical) %>% distinct(club_final, label) %>% arrange(club_final) %>% pull(label)
  if (any(ma$divergent) && AREA_DIV != "test") message(sum(ma$divergent), " divergent areas (", AREA_DIV, ")")
  
  # ---------- 2.2 District clubs ----------
  rq <- relq %>% filter(market == m)
  re <- edge_vals(rq, "dist_key", "rel") %>% rename(unit = dist_key, r0 = v0, r1 = v1)
  dd <- memb %>% filter(market == m, spec == sp, scale == "district") %>% select(unit, club_raw) %>%
    left_join(re, by = "unit") %>% mutate(divergent = is.na(club_raw))
  cd <- dd %>% filter(!divergent) %>% group_by(club_raw) %>% summarise(n = n(), r1 = mean(r1), .groups = "drop")
  min_size <- max(MIN_N, ceiling(MIN_SHARE * nrow(dd)))
  big <- cd %>% filter(n >= min_size) %>% arrange(r1) %>% mutate(club_final = row_number())
  if (nrow(big) < 1) { message(tag, ": no district club with >= ", min_size, " districts: skipped"); return(NULL) }
  dd <- dd %>% mutate(folded = !divergent & !club_raw %in% big$club_raw)
  if (DIST_ASSIGN == "test") {
    # Districts of small clubs and divergent districts join a big club only if
    # the club with them passes the log t test; otherwise they stay Unassigned.
    res <- assign_by_test(Hfd, setNames(ifelse(dd$club_raw %in% big$club_raw, dd$club_raw, NA), dd$unit),
                          big$club_raw, TRIM[["district"]])
    dd <- dd %>% mutate(club_final = big$club_final[match(unname(res[unit]), big$club_raw)])
  } else {
    near_r <- function(r) big$club_final[which.min(abs(big$r1 - r))]
    cd <- cd %>% mutate(club_final = vapply(r1, near_r, integer(1)))
    dd <- dd %>% left_join(select(cd, club_raw, club_final), by = "club_raw") %>%
      mutate(club_final = ifelse(divergent, vapply(r1, near_r, integer(1)), club_final))
  }
  dlab <- dd %>% filter(!is.na(club_final)) %>% group_by(club_final) %>% summarise(r1 = mean(r1), .groups = "drop") %>%
    mutate(label = sprintf("Club %d (%s)", club_final, fmt(r1, 2)))
  dd <- dd %>% left_join(select(dlab, club_final, label), by = "club_final") %>%
    mutate(label = ifelse(is.na(club_final), "Unassigned", label))
  d_lv <- dlab$label
  to_assign <- dd$folded | dd$divergent
  message(sprintf("Districts: %d raw clubs -> %d final clubs (min size %d); %d districts of small clubs, %d divergent; %s: %d assigned, %d unassigned",
                  nrow(cd), nrow(big), min_size, sum(dd$folded), sum(dd$divergent), DIST_ASSIGN,
                  sum(to_assign & !is.na(dd$club_final)), sum(to_assign & is.na(dd$club_final))))
  
  # ---------- 2.3 Log t tables ----------
  # Unfiltered series: log area price (logs) or area price (levels); relative price for districts.
  Hra <- to_mat(aq %>% mutate(v = if (sp == "logs") log(p_area) else p_area), "urban_area", "v")
  Hrd <- to_mat(rq, "dist_key", "rel")
  T11 <- logt_table(Hfa, Hra, setNames(ma$label, ma$unit), c(a_lv, "Atypical"), TRIM[["area"]], "All areas")
  T21 <- logt_table(Hfd, Hrd, setNames(dd$label, dd$unit), c(d_lv, "Unassigned"), TRIM[["district"]], "All districts")
  
  # Table 3: composition of every final club. Units come from
  #   - the initial clubs of the algorithm (initial_clubs: their numbers);
  #   - divergent units joined by the log t test during merging (vLT,
  #     mergeDivergent; only with use: merged);
  #   - units assigned in THIS script (divergent units still left after
  #     merging, districts of small clubs), with the rule given in assigned_rule.
  mm <- memb %>% filter(market == m, spec == sp) %>%
    transmute(scale, unit, club_found, club_m = if (USE == "merged") club_merged else club_found)
  compo <- function(x, sc, assigned, rule) x %>% mutate(assigned_here = assigned) %>%
    left_join(mm %>% filter(scale == sc) %>% select(-scale), by = "unit") %>%
    mutate(joined_by_test = is.na(club_found) & !is.na(club_m)) %>%
    group_by(group = label) %>%
    summarise(merged_club = paste(sort(unique(club_m[!is.na(club_m) & !assigned_here])), collapse = "+"),
              initial_clubs = paste(sort(unique(club_found[!is.na(club_found) & !assigned_here])), collapse = "+"),
              from_initial_clubs = sum(!is.na(club_found) & !assigned_here),
              divergent_joined_by_test = sum(joined_by_test & !assigned_here),
              assigned_after = sum(assigned_here),
              assigned_units = paste(unit[assigned_here], collapse = ", "), .groups = "drop") %>%
    mutate(assigned_rule = ifelse(assigned_after > 0, rule, ""))
  rule_a <- c(nearest = "closest mean real growth", test = "log t test", atypical = "")[[AREA_DIV]]
  rule_d <- c(nearest = "closest final relative price", test = "log t test")[[DIST_ASSIGN]]
  T11 <- T11 %>% left_join(compo(ma, "area", ma$divergent & !ma$atypical, rule_a), by = "group")
  T21 <- T21 %>% left_join(compo(dd, "district", (dd$divergent | dd$folded) & !is.na(dd$club_final), rule_d), by = "group")
  ps_final[[tag]] <<- bind_rows(mutate(T11, scale = "area"), mutate(T21, scale = "district")) %>%
    mutate(market = m, spec = sp, .before = 1)
  
  s3_csv(fmt_logt(T11), file.path(OUT, "T11_logt_area.csv"))
  s3_csv(fmt_logt(T21), file.path(OUT, "T21_logt_district.csv"))
  print(as.data.frame(T21 %>% select(group, units, b, t, verdict, b_unfiltered, verdict_unfiltered) %>%
                        mutate(across(c(b, t, b_unfiltered), ~ round(.x, 3)))), row.names = FALSE)
  
  bind_rows(
    ma %>% transmute(market = m, spec = sp, scale = "area", unit, club_raw, club_final, label,
                     divergent, folded = FALSE, atypical, start = p0, end = p1),
    dd %>% transmute(market = m, spec = sp, scale = "district", unit, club_raw, club_final, label,
                     divergent, folded, atypical = FALSE, start = r0, end = r1))
}
ps_final <- list()
final <- bind_rows(lapply(seq_len(nrow(runs)), function(i) describe_run(runs$market[i], runs$spec[i]))) %>%
  mutate(raw_clubs_used = USE)

# Table 3 of the Phillips & Sul procedure: final clubs, with their composition.
s3_write_parquet(bind_rows(ps_final), file.path(S3_CLUBS, "ps_final.parquet"))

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
  summarise(units = n(), final_clubs = n_distinct(club_final[!is.na(club_final)]),
            divergent = sum(divergent), from_small_clubs = sum(folded),
            assigned_after_algorithm = sum((divergent | folded) & !is.na(club_final)),
            left_out = sum(is.na(club_final)), .groups = "drop")
s3_csv(summ, file.path(S3_OUTC, "summary_runs.csv"))
print(as.data.frame(summ), row.names = FALSE)
message("Done. Tables and figures in ", S3_OUTC)