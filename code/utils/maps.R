# ==============================================================================
# maps.R   (code/utils/)
# Map functions for the convergence clubs. Layers come from
# processed/geo/map_layers.gpkg (built by 24_map_layers.R).
#   load_map_layers()                       reads the layers (once per session)
#   map_areas(final, spec)                  Spain, urban areas coloured by
#                                           metropolitan club, sale and rent
#   map_districts(final, area, spec)        one urban area, districts coloured
#                                           by district club, sale and rent
#   district_map_areas(final, spec)         urban areas that have district clubs
# `final` = processed/clubs/final_long.parquet (03_describe_clubs.R).
# Clubs are coloured by NUMBER, so that sale and rent share one legend:
#   metropolitan clubs: 1 = highest real growth; district clubs: 1 = lowest
#   relative price (same numbering as the labels).
# ==============================================================================

.map_cache <- new.env()

load_map_layers <- function(object = file.path(S3_PROC, "geo", "map_layers.gpkg")) {
  if (!is.null(.map_cache$layers)) return(.map_cache$layers)
  f <- s3_local_copy(object)
  lay <- c("districts", "municipalities", "provinces", "areas", "area_points", "canary_box")
  .map_cache$layers <- setNames(lapply(lay, function(l) sf::st_read(f, layer = l, quiet = TRUE)), lay)
  .map_cache$layers
}

.market_lab <- c(sale = "Sale", rent = "Rent")

# Palettes by club number, used by the maps AND the report figures, so that a
# club has the same colour everywhere. No grey: grey is kept for units
# without a club.
#   areas:     green (1 = highest real growth) -> gold -> red (lowest growth)
#   districts: red (1 = lowest relative price) -> gold -> blue (highest)
pal_area <- function(k) colorRampPalette(c("#1a9850", "#66bd63", "#e0b000", "#f46d43", "#d73027"))(k)
pal_dist <- function(k) colorRampPalette(c("#d73027", "#f46d43", "#e0b000", "#74add1", "#4575b4"))(k)

.map_theme <- ggplot2::theme_void(base_size = 10) +
  ggplot2::theme(legend.position = "bottom", strip.text = ggplot2::element_text(face = "bold", size = 11),
                 plot.title = ggplot2::element_text(face = "bold"))

# Club of each unit, one row per unit x market (club number, or a category).
.club_table <- function(final, scale, spec, markets) {
  final %>% dplyr::filter(scale == !!scale, spec == !!spec, market %in% markets) %>%
    dplyr::transmute(market, unit,
                     club = dplyr::case_when(!is.na(club_final) ~ as.character(club_final),
                                             label == "Atypical" ~ "Atypical", TRUE ~ "No club"))
}

# ------------------------------------------------------------------------------
# Spain: urban areas by metropolitan club.
# Areas are drawn with their real shape (light) and a circle whose AREA is
# proportional to their population.
# ------------------------------------------------------------------------------
map_areas <- function(final, spec = "logs", markets = c("sale", "rent"), layers = load_map_layers()) {
  cl <- .club_table(final, "area", spec, markets)
  k  <- suppressWarnings(max(as.integer(cl$club), na.rm = TRUE))
  lv <- c(as.character(seq_len(k)), "Atypical")
  cols <- c(setNames(pal_area(k), seq_len(k)), Atypical = "grey75")
  rep_m <- function(x) dplyr::bind_rows(lapply(markets, function(m) dplyr::mutate(x, market = m)))
  ar <- rep_m(layers$areas) %>% dplyr::inner_join(cl, by = c("market", urban_area = "unit"))
  pt <- rep_m(layers$area_points) %>% dplyr::inner_join(cl, by = c("market", urban_area = "unit"))
  pr <- rep_m(layers$provinces); bx <- rep_m(layers$canary_box)
  for (x in c("ar", "pt", "pr", "bx")) assign(x, dplyr::mutate(get(x), market = factor(.market_lab[market], levels = .market_lab[markets])))
  ar$club <- factor(ar$club, levels = lv); pt$club <- factor(pt$club, levels = lv)
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = pr, fill = "grey96", colour = "grey75", linewidth = 0.15) +
    ggplot2::geom_sf(data = bx, fill = NA, colour = "grey60", linewidth = 0.3) +
    ggplot2::geom_sf(data = ar, ggplot2::aes(fill = club), colour = NA, alpha = 0.45) +
    ggplot2::geom_sf(data = pt %>% dplyr::arrange(dplyr::desc(population)),
                     ggplot2::aes(size = population, fill = club), shape = 21, colour = "white", stroke = 0.3, alpha = 0.9) +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE, name = "Metropolitan club (1 = highest real growth)") +
    ggplot2::scale_size_area(max_size = 12, labels = function(x) paste0(format(x / 1e6, trim = TRUE), " M"),
                             name = paste0("Population (", unique(layers$areas$pop_year), ")")) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 4, alpha = 1), order = 1)) +
    ggplot2::facet_wrap(~ market) +
    ggplot2::labs(caption = "Circle area proportional to population.") +
    .map_theme
}

# Urban areas that have district clubs (in at least one market).
district_map_areas <- function(final, spec = "logs", layers = load_map_layers()) {
  ds <- final %>% dplyr::filter(scale == "district", spec == !!spec) %>% dplyr::distinct(unit)
  layers$districts %>% sf::st_drop_geometry() %>% dplyr::filter(dist_key %in% ds$unit, !is.na(urban_area)) %>%
    dplyr::count(urban_area, sort = TRUE) %>% dplyr::pull(urban_area)
}

# ------------------------------------------------------------------------------
# One urban area: districts by district club, one panel per market.
# Districts without a club (no Idealista panel, area below the minimum size,
# unassigned) are grey; thin lines are municipal borders.
# ------------------------------------------------------------------------------
map_districts <- function(final, area, spec = "logs", markets = c("sale", "rent"), layers = load_map_layers()) {
  cl <- .club_table(final, "district", spec, markets)
  k  <- suppressWarnings(max(as.integer(cl$club), na.rm = TRUE))
  lv <- c(as.character(seq_len(k)), "No club")
  cols <- c(setNames(pal_dist(k), seq_len(k)), `No club` = "grey88")
  dd <- layers$districts %>% dplyr::filter(urban_area == area)
  if (!nrow(dd)) stop("No district for urban area '", area, "'")
  mm <- layers$municipalities %>% dplyr::filter(urban_area == area)
  x <- dplyr::bind_rows(lapply(markets, function(m) dplyr::mutate(dd, market = m))) %>%
    dplyr::left_join(cl, by = c("market", dist_key = "unit")) %>%
    dplyr::mutate(club = factor(ifelse(is.na(club) | club == "Atypical", "No club", club), levels = lv),
                  market = factor(.market_lab[market], levels = .market_lab[markets]))
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = x, ggplot2::aes(fill = club), colour = "white", linewidth = 0.08) +
    ggplot2::geom_sf(data = mm, fill = NA, colour = "grey30", linewidth = 0.25) +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE, name = "District club (1 = lowest relative price)") +
    ggplot2::facet_wrap(~ market) +
    ggplot2::labs(title = area) +
    .map_theme
}

# ------------------------------------------------------------------------------
# One-row context table for an urban area, shown under its district map: its
# number of districts (reference edition) and, for each market, the districts
# with a district club, the metropolitan club of the area (with its label) and
# the area's OWN real price growth (mean of the last / first quarters used for
# the labels). † = area left divergent by the procedure and assigned afterwards.
# Returns a tibble (the report formats it).
# ------------------------------------------------------------------------------
area_context <- function(final, area, spec = "logs", markets = c("sale", "rent"), layers = load_map_layers()) {
  x <- final %>% dplyr::filter(scale == "area", spec == !!spec, market %in% markets, unit == area)
  dist_area <- layers$districts$dist_key[layers$districts$urban_area %in% area]
  out <- dplyr::tibble(`Urban area` = area, Districts = length(dist_area))
  for (m in markets) {
    r <- x %>% dplyr::filter(market == m); lab <- .market_lab[[m]]
    out[[paste0(lab, ": districts with a club")]] <- final %>%
      dplyr::filter(scale == "district", spec == !!spec, market == m, unit %in% dist_area, !is.na(club_final)) %>% nrow()
    if (!nrow(r)) { club <- "-"; g <- "-" } else {
      gr <- 100 * (r$end[1] / r$start[1] - 1)
      club <- paste0(r$label[1], ifelse(isTRUE(r$divergent[1] & !r$atypical[1]), " †", ""))
      g <- paste0(ifelse(gr > 0, "+", ""), formatC(gr, format = "f", digits = 0), "%")
    }
    out[[paste0(lab, ": metropolitan club")]] <- club
    out[[paste0(lab, ": real growth of the area")]] <- g
  }
  out
}
