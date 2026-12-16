# ==============================================================================
# 22_do_clubs.R   (code/20_clubes/)
# Runs the Phillips & Sul club algorithm at two scales (urban areas, census
# districts within them), for each market (sale, rent) and each specification
# (logs, levels). Saves what the algorithm finds, WITHOUT any relabelling:
# assigning divergent units, folding small clubs and naming clubs are done in
# 03_describe_clubs.R.
#
# Adapted from Alex's CC_2_clubes_metro_distrito.R (UGR MoViVes Lab), section 1.
# ==============================================================================
#
# METHOD (Phillips and Sul 2007, 2009; R package ConvergenceClubs)
#   The log t test asks whether a group of series converges. The club algorithm
#   (findClubs) splits units into the largest groups that pass the test; then
#   adjacent clubs that pass together are merged (mergeClubs, von Lyncker and
#   Thoennissen 2017 rule, "vLT"). Units in no club are "divergent".
#
# TWO SCALES
#   area      unit = urban area. Area price = real prices of its districts,
#             weighted by their mean number of listings.
#   district  unit = census district, in areas with at least
#             clubs: min_dist_per_area districts. Series = district price
#             RELATIVE to its area (p_district / p_area): the common cycle of
#             the area is removed. ONE national run: a club groups districts
#             that converge to the same relative position, whatever their area.
#
# TWO SPECIFICATIONS
#   logs      Hodrick-Prescott trend of the log price (area) or of the log
#             relative price, back-transformed so that series are positive
#             (district).
#   levels    HP trend of the price (area) or of the relative price (district).
#
# INPUT (bucket)
#   processed/panel_prices.parquet    from 01_build_panels.R
#
# OUTPUTS (bucket, processed/clubs/)
#   membership_raw.parquet      market, spec, scale, unit, club_found (findClubs),
#                               club_merged (after mergeClubs); NA = divergent
#   runs/<run>.rds              full ConvergenceClubs objects (raw and merged),
#                               with b and t of each club; reused if present
#   area_prices_q.parquet       market, urban_area, year, quarter, p_area, n_dist
#   district_relative_q.parquet market, dist_key, urban_area, year, quarter, rel
#   filtered_series.parquet     market, spec, scale, unit, year, quarter, h
#                               (the series that entered the algorithm)
#   ps_initial.parquet          table 1: log t on all units, each initial club,
#                               the divergent units
#   ps_merging.parquet          table 2: every merging test, in order, with its
#                               decision (clubs, then divergent units)
#
# RUN TIME
#   Area runs: seconds. District runs: minutes to hours each; they run in
#   parallel and each is saved to the bucket as soon as it is done, so the
#   script can be stopped and run again (finished runs are not redone, unless
#   refresh: true or a setting changes: the settings are in the run name).
#
# NEEDS IN config.yml (defaults = Alex's values)
#   clubs:
#     markets: [sale, rent]
#     specs: [logs, levels]
#     hp_lambda: 1600            # quarterly data
#     hac: AQSB
#     cstar: 0.3
#     cstar_method: incremental
#     cstar_increment: 0.1
#     cstar_cap: 1
#     merge: vLT
#     trim_area: 0.5             # share of the first periods discarded by the log t test
#     trim_district: 0.3333
#     min_dist_per_area: 5
#     cores: 4
# ==============================================================================

source("code/00_setup.R")

if (!requireNamespace("ConvergenceClubs", quietly = TRUE)) install.packages("ConvergenceClubs")
suppressPackageStartupMessages(library(ConvergenceClubs))

`%||%` <- function(a, b) if (is.null(a)) b else a


# ==============================================================================
# 0. SETTINGS
# ==============================================================================
CL <- cfg$clubs %||% list()
SET <- list(
  hp_lambda = CL$hp_lambda %||% 1600, hac = CL$hac %||% "AQSB",
  cstar = CL$cstar %||% 0.3, cstar_method = CL$cstar_method %||% "incremental",
  cstar_increment = CL$cstar_increment %||% 0.1, cstar_cap = CL$cstar_cap %||% 1,
  merge = CL$merge %||% "vLT",
  trim = c(area = CL$trim_area %||% 0.5, district = CL$trim_district %||% (1 / 3))
)
MARKETS  <- unlist(CL$markets %||% c("sale", "rent"))
SPECS    <- unlist(CL$specs %||% c("logs", "levels"))
MIN_DIST <- CL$min_dist_per_area %||% 5
CORES    <- CL$cores %||% 4

S3_CLUBS <- file.path(S3_PROC, "clubs")
TMP <- file.path(tempdir(), "clubs"); dir.create(TMP, showWarnings = FALSE, recursive = TRUE)

# The run name carries every setting that changes the result: changing a
# setting gives a new name, so the run is redone instead of read from cache.
run_name <- function(m, sp, scale) {
  n <- sprintf("%s_%s_%s_lambda%s_%s_cstar%s-%s-%s-%s_%s_trim%.3f",
               m, sp, scale, SET$hp_lambda, SET$hac, SET$cstar, SET$cstar_method,
               SET$cstar_increment, SET$cstar_cap, SET$merge, SET$trim[[scale]])
  gsub("[^A-Za-z0-9._-]", "", n)
}
run_object <- function(name) file.path(S3_CLUBS, "runs", paste0(name, ".rds"))

s3_save_rds <- function(x, object) { f <- file.path(TMP, basename(object)); saveRDS(x, f); s3_upload(f, object) }
s3_read_rds <- function(object) readRDS(s3_local_copy(object))


# ==============================================================================
# 1. INPUT SERIES
# ==============================================================================
step("1. Input series")
pan <- s3_read_parquet(file.path(S3_PROC, "panel_prices.parquet")) %>%
  mutate(t = as.integer(year) * 4L + as.integer(quarter) - 1L)

# HP smoother matrix: trend = S %*% series.
hp_S <- function(n, lambda) {
  D <- diff(diag(n), differences = 2)
  solve(diag(n) + lambda * crossprod(D))
}
# Wide matrix: first column = unit, then one column per quarter (in order).
to_wide <- function(d, id, v) {
  w <- d %>% select(all_of(c(id, "t", v))) %>% arrange(t) %>%
    pivot_wider(names_from = t, values_from = all_of(v)) %>% as.data.frame()
  incomplete <- !complete.cases(w)
  if (any(incomplete)) warning(sum(incomplete), " units with missing quarters dropped (", id, ")")
  w[!incomplete, ]
}
# Applies the HP filter to each row of a wide matrix.
hp_rows <- function(W, S, fun = identity, back = identity) {
  H <- W; H[, -1] <- back(t(S %*% t(fun(as.matrix(W[, -1]))))); H
}

prep <- list(); area_long <- list(); rel_long <- list(); filt_long <- list()
for (m in MARKETS) {
  p <- filter(pan, market == m)
  if (!nrow(p)) { warning("No panel for market ", m); next }
  # Area price: district prices weighted by their mean number of listings.
  w <- p %>% group_by(dist_key) %>% summarise(w = pmax(mean(n_listings, na.rm = TRUE), 1e-6), .groups = "drop")
  area_q <- p %>% left_join(w, by = "dist_key") %>% group_by(urban_area, t) %>%
    summarise(p_area = weighted.mean(price_real, w), n_dist = n(), .groups = "drop")
  big <- p %>% distinct(dist_key, urban_area) %>% count(urban_area) %>% filter(n >= MIN_DIST) %>% pull(urban_area)
  rel <- p %>% filter(urban_area %in% big) %>%
    left_join(select(area_q, urban_area, t, p_area), by = c("urban_area", "t")) %>%
    mutate(rel = price_real / p_area) %>% select(dist_key, urban_area, t, rel)
  
  S  <- hp_S(n_distinct(p$t), SET$hp_lambda)
  Wa <- to_wide(area_q, "urban_area", "p_area")
  Wd <- to_wide(rel, "dist_key", "rel")
  mats <- list()
  for (sp in SPECS) {
    Ha <- if (sp == "logs") hp_rows(Wa, S, log) else hp_rows(Wa, S)
    Hd <- if (sp == "logs") hp_rows(Wd, S, log, exp) else hp_rows(Wd, S)
    if (any(as.matrix(Ha[, -1]) <= 0) || any(as.matrix(Hd[, -1]) <= 0))
      stop(m, " ", sp, ": filtered series must be positive for the log t test")
    mats[[sp]] <- list(area = Ha, district = Hd)
    for (scale in c("area", "district")) {
      H <- mats[[sp]][[scale]]
      filt_long[[paste(m, sp, scale)]] <- H %>% rename(unit = 1) %>% mutate(unit = as.character(unit)) %>%
        pivot_longer(-unit, names_to = "t", values_to = "h") %>%
        mutate(t = as.integer(t), market = m, spec = sp, scale = scale)
    }
  }
  prep[[m]] <- mats
  area_long[[m]] <- mutate(area_q, market = m)
  rel_long[[m]]  <- mutate(rel, market = m)
  message(sprintf("%s: %d urban areas; %d districts in %d areas with >= %d districts; %d quarters",
                  m, nrow(Wa), nrow(Wd), length(big), MIN_DIST, n_distinct(p$t)))
}

# Quarter index back to year and quarter.
add_yq <- function(d) d %>% mutate(year = t %/% 4L, quarter = t %% 4L + 1L) %>% select(-t)
s3_write_parquet(add_yq(bind_rows(area_long)) %>% relocate(market), file.path(S3_CLUBS, "area_prices_q.parquet"))
s3_write_parquet(add_yq(bind_rows(rel_long)) %>% relocate(market), file.path(S3_CLUBS, "district_relative_q.parquet"))
s3_write_parquet(add_yq(bind_rows(filt_long)) %>% relocate(market, spec, scale), file.path(S3_CLUBS, "filtered_series.parquet"))


# ==============================================================================
# 2. CLUB RUNS
# ==============================================================================
step("2. Club runs")
# One run, self-contained (it is sent to parallel workers): everything it needs is in j.
run_job <- function(j) {
  suppressPackageStartupMessages(library(ConvergenceClubs))
  W <- j$W
  raw <- findClubs(X = W, dataCols = 2:ncol(W), unit_names = 1, refCol = ncol(W),
                   time_trim = j$trim, HACmethod = j$set$hac, cstar = j$set$cstar,
                   cstar_method = j$set$cstar_method, cstar_increment = j$set$cstar_increment,
                   cstar_cap = j$set$cstar_cap)
  merged <- mergeClubs(clubs = raw, time_trim = j$trim, mergeMethod = j$set$merge,
                       mergeDivergent = TRUE, threshold = -1.65, estar = -1.65)
  list(name = j$name, raw = raw, merged = merged, units = as.character(W[[1]]),
       settings = c(j$set, trim_used = j$trim), built = Sys.time())
}

jobs <- list()
for (m in names(prep)) for (sp in SPECS) for (scale in c("area", "district")) {
  nm <- run_name(m, sp, scale)
  if (!isTRUE(cfg$refresh) && s3_exists(run_object(nm))) { message("Already done: ", nm); next }
  jobs[[nm]] <- list(name = nm, W = prep[[m]][[sp]][[scale]], trim = SET$trim[[scale]], set = SET,
                     scale = scale)
}

save_run <- function(r) { s3_save_rds(r, run_object(r$name)); message("Saved run ", r$name) }

if (length(jobs)) {
  t0 <- Sys.time()
  # Area runs are fast: one after the other.
  for (j in Filter(function(j) j$scale == "area", jobs)) save_run(run_job(j))
  # District runs are slow: in parallel. Each result is saved as soon as its batch returns.
  dj <- Filter(function(j) j$scale == "district", jobs)
  if (length(dj)) {
    message(length(dj), " district runs: ", paste(names(dj), collapse = ", "))
    k <- min(CORES, length(dj))
    if (k > 1) {
      cl <- parallel::makeCluster(k)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      for (b in split(dj, ceiling(seq_along(dj) / k))) {
        # run_job is passed as an argument so that the workers receive it.
        res <- parallel::parLapply(cl, b, function(j, runner) tryCatch(runner(j), error = function(e) conditionMessage(e)),
                                   runner = run_job)
        for (i in seq_along(res)) if (is.list(res[[i]])) save_run(res[[i]]) else message("Run ", names(b)[i], " FAILED: ", res[[i]])
      }
      parallel::stopCluster(cl); on.exit()
    } else for (j in dj) {
      r <- tryCatch(run_job(j), error = function(e) conditionMessage(e))
      if (is.list(r)) save_run(r) else message("Run ", j$name, " FAILED: ", r)
    }
  }
  message(sprintf("Runs done in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}


# ==============================================================================
# 3. RAW MEMBERSHIP TABLE
# ==============================================================================
step("3. Raw club membership")
# Club of each unit in a ConvergenceClubs result (units in no club are absent).
# Units are identified by their row in the input matrix ($id), because the
# package returns row numbers instead of names in some cases (e.g. when all
# units form a single club).
members <- function(cl, units) {
  cn <- grep("^club[0-9]+$", names(cl), value = TRUE)
  out <- bind_rows(lapply(cn, function(k) tibble(unit = units[cl[[k]]$id], club = as.integer(sub("club", "", k)))))
  if (!nrow(out)) out <- tibble(unit = character(0), club = integer(0))
  out
}

memb <- list()
for (m in names(prep)) for (sp in SPECS) for (scale in c("area", "district")) {
  nm <- run_name(m, sp, scale)
  if (!s3_exists(run_object(nm))) { warning("No run for ", nm); next }
  r <- s3_read_rds(run_object(nm))
  memb[[nm]] <- tibble(market = m, spec = sp, scale = scale, unit = r$units) %>%
    left_join(rename(members(r$raw, r$units), club_found = club), by = "unit") %>%
    left_join(rename(members(r$merged, r$units), club_merged = club), by = "unit") %>%
    mutate(run = nm)
}
membership <- bind_rows(memb)
s3_write_parquet(membership, file.path(S3_CLUBS, "membership_raw.parquet"))

# ==============================================================================
# 4. PHILLIPS & SUL PROCEDURE, STEP BY STEP (tables 1 and 2 of the paper)
# ==============================================================================
# Table 1  ps_initial.parquet: log t test on all units, then each INITIAL club
#          found by the algorithm (findClubs), then the divergent units.
# Table 2  ps_merging.parquet: every test made by the merging step, in order,
#          with its decision:
#   stage "clubs"      vLT merging of adjacent clubs, exactly as mergeClubs()
#                      does it: starting from club i, add club k if
#                      t(group + k) > -1.65 AND t(group + k) > t(k + next club)
#                      (for the last club, only t > -1.65); when a condition
#                      fails, start again from club k;
#   stage "divergent"  then each divergent unit is tested with each club; the
#                      pair with the highest t above -1.65 is merged, and so on
#                      (mergeDivergent = TRUE). Units left stay divergent.
# The steps are recomputed here (the package does not report them) and the
# result is CHECKED against the package's merged clubs.
# Table 3 (final clubs, including the divergent units assigned afterwards) is
# written by the describe script, which applies the assignment rules.
step("4. Phillips & Sul procedure: initial clubs and merging path")
logt_m <- function(M, trim) {
  r <- tryCatch(estimateMod(computeH(M, quantity = "H"), time_trim = trim, HACmethod = SET$hac), error = function(e) NULL)
  if (is.null(r)) return(c(b = NA_real_, se = NA_real_, t = NA_real_))
  c(b = unname(r[["beta"]]), se = unname(r[["std.err"]]), t = unname(r[["tvalue"]]))
}
club_lab <- function(v) paste0("Club ", paste(sub("club", "", v), collapse = "+"))

# vLT merging of adjacent clubs, replicating ConvergenceClubs::mergeClubs().
trace_vlt <- function(raw, M, trim, threshold = -1.65) {
  cn <- grep("^club[0-9]+$", names(raw), value = TRUE); ll <- length(cn)
  ids <- lapply(cn, function(k) raw[[k]]$id)
  steps <- list(); groups <- list()
  if (ll < 2) return(list(steps = tibble(), groups = lapply(seq_len(ll), function(i) list(clubs = cn[i], id = ids[[i]]))))
  i <- 1; append_last <- FALSE
  while (i < ll) {
    units <- ids[[i]]; cnm <- cn[i]
    for (k in (i + 1):ll) {
      s <- logt_m(M[c(units, ids[[k]]), , drop = FALSE], trim)
      row <- tibble(tested = club_lab(c(cnm, cn[k])), units = length(units) + length(ids[[k]]),
                    b = s[["b"]], se = s[["se"]], t = s[["t"]], next_pair = NA_character_, t_next = NA_real_)
      if (s[["t"]] > threshold) {
        if (k <= ll - 1) {
          s2 <- logt_m(M[c(ids[[k]], ids[[k + 1]]), , drop = FALSE], trim)
          row$next_pair <- club_lab(cn[c(k, k + 1)]); row$t_next <- s2[["t"]]
          if (s[["t"]] > s2[["t"]]) {
            row$decision <- "merged"; steps[[length(steps) + 1]] <- row
            units <- c(units, ids[[k]]); cnm <- c(cnm, cn[k])
          } else {
            row$decision <- "not merged: the next pair has a higher t"; steps[[length(steps) + 1]] <- row; break
          }
        } else {
          row$decision <- "merged"; steps[[length(steps) + 1]] <- row
          units <- c(units, ids[[k]]); cnm <- c(cnm, cn[k])
        }
      } else {
        row$decision <- "not merged: t < -1.65"; steps[[length(steps) + 1]] <- row
        if (k == ll) append_last <- TRUE
        break
      }
    }
    i <- k
    groups[[length(groups) + 1]] <- list(clubs = cnm, id = units)
    if (append_last) groups[[length(groups) + 1]] <- list(clubs = cn[ll], id = ids[[ll]])
  }
  list(steps = bind_rows(steps), groups = groups)
}

# Divergent units, replicating ConvergenceClubs::mergeDivergent().
trace_div <- function(groups, div, M, trim, units_names, estar = -1.65) {
  steps <- list()
  while (length(div)) {
    tm <- matrix(NA_real_, length(groups), length(div))
    for (g in seq_along(groups)) for (j in seq_along(div))
      tm[g, j] <- logt_m(M[c(groups[[g]]$id, div[j]), , drop = FALSE], trim)[["t"]]
    best <- max(tm, na.rm = TRUE)
    if (best > estar) {
      ij <- which(tm == best, arr.ind = TRUE)[1, ]
      steps[[length(steps) + 1]] <- tibble(tested = units_names[div[ij[2]]], club = paste0("merged club ", ij[1]),
                                           t = best, decision = "joined the club (highest t above -1.65)")
      groups[[ij[1]]]$id <- c(groups[[ij[1]]]$id, div[ij[2]])
      div <- div[-ij[2]]
    } else {
      for (j in seq_along(div)) steps[[length(steps) + 1]] <- tibble(
        tested = units_names[div[j]], club = paste0("merged club ", which.max(tm[, j])), t = max(tm[, j], na.rm = TRUE),
        decision = "stays divergent: no club with t above -1.65")
      break
    }
  }
  list(steps = bind_rows(steps), groups = groups)
}

ps_init <- list(); ps_merge <- list()
for (m in names(prep)) for (sp in SPECS) for (scale in c("area", "district")) {
  nm <- run_name(m, sp, scale)
  if (!s3_exists(run_object(nm))) next
  r <- s3_read_rds(run_object(nm)); W <- prep[[m]][[sp]][[scale]]
  M <- as.matrix(W[, -1]); un <- as.character(W[[1]]); trim <- SET$trim[[scale]]
  key <- tibble(market = m, spec = sp, scale = scale)
  # Table 1: all units, initial clubs, divergent units
  cn <- grep("^club[0-9]+$", names(r$raw), value = TRUE)
  all <- logt_m(M, trim)
  div <- r$raw$divergent$id
  dv <- if (length(div) >= 2) logt_m(M[div, , drop = FALSE], trim) else c(b = NA_real_, se = NA_real_, t = NA_real_)
  ps_init[[nm]] <- bind_cols(key, bind_rows(
    tibble(group = "All units", units = nrow(M), b = all[["b"]], se = all[["se"]], t = all[["t"]]),
    bind_rows(lapply(cn, function(k) tibble(group = club_lab(k), units = length(r$raw[[k]]$id),
                                            b = unname(r$raw[[k]]$model["beta"]), se = unname(r$raw[[k]]$model["std.err"]),
                                            t = unname(r$raw[[k]]$model["tvalue"])))),
    tibble(group = "Divergent", units = length(div), b = dv[["b"]], se = dv[["se"]], t = dv[["t"]])))
  # Table 2: merging path, then divergent units
  tv <- trace_vlt(r$raw, M, trim)
  td <- trace_div(tv$groups, div, M, trim, un)
  ps_merge[[nm]] <- bind_rows(
    if (nrow(tv$steps)) bind_cols(key, tibble(stage = "clubs", step = seq_len(nrow(tv$steps))), tv$steps),
    if (nrow(td$steps)) bind_cols(key, tibble(stage = "divergent", step = seq_len(nrow(td$steps))), td$steps))
  # Check: same final clubs as the package
  pk <- lapply(grep("^club[0-9]+$", names(r$merged), value = TRUE), function(k) sort(un[r$merged[[k]]$id]))
  mine <- lapply(td$groups, function(g) sort(un[g$id]))
  same <- length(pk) == length(mine) && all(mapply(identical, pk, mine))
  message(sprintf("%s: %d initial clubs, %d divergent -> %d final clubs; replication of the package: %s",
                  nm, length(cn), length(div), length(mine), if (same) "IDENTICAL" else "DIFFERENT (check!)"))
}
s3_write_parquet(bind_rows(ps_init), file.path(S3_CLUBS, "ps_initial.parquet"))
s3_write_parquet(bind_rows(ps_merge), file.path(S3_CLUBS, "ps_merging.parquet"))


# ==============================================================================
# 5. SUMMARY
# ==============================================================================
summary_runs <- membership %>% group_by(market, spec, scale) %>%
  summarise(units = n(), clubs_found = n_distinct(na.omit(club_found)), divergent_found = sum(is.na(club_found)),
            clubs_merged = n_distinct(na.omit(club_merged)), divergent_merged = sum(is.na(club_merged)), .groups = "drop")
print(as.data.frame(summary_runs), row.names = FALSE)
log_source("clubs_membership_raw", file.path(S3_CLUBS, "membership_raw.parquet"),
           paste("ConvergenceClubs on processed/panel_prices.parquet;", paste(names(SET), sapply(SET, paste, collapse = "/"), sep = "=", collapse = "; ")),
           nrow(membership))

message("Done. Next: 03_describe_clubs.R")