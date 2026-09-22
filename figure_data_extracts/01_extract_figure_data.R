# 01_extract_figure_data.R
# ---------------------------------------------------------------------------
# Pulls the original inputs that feed five paper figures and writes, for each,
# the SIMPLEST final version of the data that the figure actually plots
# (a CSV or a shapefile). The five figures are:
#
#   1. figures/fig-detail_spatial_diff_with_gradient.png
#   2. figures/fig-scenario_diff_map.png
#   3. figures/fig-harbour_change_report_table_boxplot.png
#   4. figures/fig-metier_change_report_table_boxplot.png
#   5. figures/figS-lease_area_adjustments.png
#
# Strategy
# --------
# To guarantee the extracts match the published figures bit-for-bit, this
# script runs the *same* figure-generating functions the pipeline uses. Those
# functions were copied VERBATIM into ./copied_functions.R (the repo's
# r/functions_paper.R is left untouched). We then read the final plotted
# objects straight out of the returned ggplot/list structures and write the
# minimal data slice for each layer.
#
# Inputs are read from the repo's data/ folder via paths relative to this
# script, so it can be run from anywhere.
#
# Outputs are written to ./extracted_data/ next to this script.
#
# Run:  Rscript figure_data_extracts/01_extract_figure_data.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf)
  library(lwgeom)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(readr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(rlang)
  library(mgcv)
  library(broom)
  library(gratia)
  library(cowplot)
  library(scales)
  library(ggrepel)
  library(ggnewscale)
  library(paletteer)
  library(data.table)
  library(maps)
})

sf::sf_use_s2(FALSE)

# ---- Locate folders -------------------------------------------------------
# this_dir = figure_data_extracts/ ; repo_root = its parent.
this_dir <- tryCatch(
  dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
  error = function(e) NA_character_
)
if (is.na(this_dir) || length(this_dir) == 0) {
  # Fallback for interactive use: assume working dir is the repo root.
  this_dir <- file.path(getwd(), "figure_data_extracts")
}
repo_root <- normalizePath(file.path(this_dir, ".."))
data_dir  <- file.path(repo_root, "data")
out_dir   <- file.path(this_dir, "extracted_data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

dp <- function(...) file.path(data_dir, ...)            # data path helper
op <- function(...) file.path(out_dir, ...)             # output path helper

message("repo_root: ", repo_root)
message("out_dir:   ", out_dir)

# ---- Load the verbatim-copied figure functions ----------------------------
source(file.path(this_dir, "copied_functions.R"))

# ---- Shared input paths (mirror targets_R/_targets_02_paper.R) -------------
closure_areas_file <- dp("from_analysis", "shp", "ca_lease_areas_2024.shp")
spatial_grid_path  <- dp("from_analysis", "shp", "blocks_shore_eez.shp")
land_map_file      <- dp("repo_native", "NE_10m_Land", "ne_10m_land.shp")

vmslike_baseline_file <- dp("from_analysis", "displace_outputs", "vmslike_baseline.rds")
vmslike_closure_file  <- dp("from_analysis", "displace_outputs", "vmslike_closure.rds")
loglike_baseline_file <- dp("from_analysis", "displace_outputs", "loglike_baseline.rds")
loglike_closure_file  <- dp("from_analysis", "displace_outputs", "loglike_closure.rds")

names_harbours_file <- dp("from_analysis", "displace_raw_inputs", "names_harbours.dat")
metier_names_file   <- dp("from_analysis", "displace_raw_inputs", "metier_names.dat")

mask_3rule_file        <- dp("from_analysis", "pipeline_objects", "mask_3rule.rds")
harbors_oi_file        <- dp("from_analysis", "pipeline_objects", "generate_harbors_oi.rds")
general_directories_f  <- dp("from_analysis", "pipeline_objects", "general_directories.rds")
dis_grap_shp_file      <- dp("from_analysis", "pipeline_objects", "dis_grap_shp.rds")
lease_area_versions_f  <- dp("repo_native", "lease_areas", "lease_area_versions.shp")

direction_palette <- list(
  positive = list(color = "#bb4949", alpha = 0.45),
  negative = list(color = "#2166AC", alpha = 0.20)
)

st_write_clean <- function(x, path) {
  suppressWarnings(sf::st_write(x, path, quiet = TRUE, delete_dsn = TRUE,
                                delete_layer = TRUE))
  message("  wrote ", basename(path), " (", nrow(x), " features)")
}
csv_write <- function(x, path) {
  readr::write_csv(x, path)
  message("  wrote ", basename(path), " (", nrow(x), " rows)")
}

# ===========================================================================
# Build the shared upstream objects (the gridded effort surfaces).
# ===========================================================================
message("\n[1/5] Building gridded effort surfaces (vmslike -> sf) ...")
vmslike_baseline_sf <- generate_vmslike_sf(readRDS(vmslike_baseline_file), spatial_grid_path)
vmslike_closure_sf  <- generate_vmslike_sf(readRDS(vmslike_closure_file),  spatial_grid_path)
mask_3rule <- readRDS(mask_3rule_file)
harbors_oi <- readRDS(harbors_oi_file)

# ===========================================================================
# FIGURE 2: fig-scenario_diff_map.png
#   Plotted object: scenario_diff_maps$full_spatial_diff_figure
#   Core plotted layer = per-grid-cell effort difference (closure - baseline),
#   clipped to Q1/Q99, plus the closure-area outline and labelled ports.
# ===========================================================================
message("\n[2/5] FIGURE: scenario_diff_map ...")
# Recompute the exact same clipped per-cell difference surface the function
# plots (identical lines to generate_scenario_diff_maps' internal avg_over_sims
# + diff pipeline, kept minimal here). This is the core layer of every panel.
avg_over_sims <- function(x, scenario_label) {
  geom_lookup <- x[!duplicated(x$Index), c("Index", "geometry")]
  vals <- sf::st_drop_geometry(x) |>
    dplyr::group_by(Index) |>
    dplyr::summarise(tdiff_h = mean(fe, na.rm = TRUE), .groups = "drop") |>
    dplyr::filter(tdiff_h > 0) |>
    dplyr::mutate(tdiff_h = tdiff_h / 10, scenario = scenario_label)
  dplyr::left_join(vals, geom_lookup, by = "Index") |> sf::st_as_sf()
}
fe_all <- dplyr::bind_rows(
  avg_over_sims(vmslike_closure_sf, "closure"),
  avg_over_sims(vmslike_baseline_sf, "baseline")
) |>
  dplyr::select(Index, geometry, scenario, tdiff_h)
keep_idx <- unique(mask_3rule$Index)
fe_all <- fe_all |> dplyr::filter(Index %in% keep_idx)
geom_lookup <- fe_all |> dplyr::select(Index, geometry) |> dplyr::distinct()
vals <- fe_all |>
  sf::st_drop_geometry() |>
  dplyr::group_by(Index, scenario) |>
  dplyr::summarise(tdiff_h = sum(tdiff_h, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = scenario, values_from = tdiff_h, values_fill = 0)
if (!("baseline" %in% names(vals))) vals$baseline <- 0
if (!("closure"  %in% names(vals))) vals$closure  <- 0
diff_df <- vals |> dplyr::mutate(fe_diff = closure - baseline) |>
  dplyr::select(Index, baseline, closure, fe_diff)
diff_sf <- geom_lookup |> dplyr::left_join(diff_df, by = "Index") |> sf::st_as_sf()
q <- stats::quantile(diff_sf$fe_diff, probs = c(0.01, 0.99), na.rm = TRUE)
diff_sf_q <- diff_sf |>
  dplyr::mutate(fe_diff_clipped = pmax(q[[1]], pmin(q[[2]], fe_diff)))

# The simplest plotted object: one polygon per grid cell with the difference.
# Use short (<=10 char) field names so the shapefile DBF doesn't mangle them.
#   base = baseline effort, clos = closure effort,
#   fe_diff = closure - baseline, fe_diff_cl = display-clipped (Q1..Q99).
st_write_clean(
  diff_sf_q |>
    dplyr::transmute(Index, base = baseline, clos = closure,
                     fe_diff, fe_diff_cl = fe_diff_clipped),
  op("fig-scenario_diff_map__effort_difference_grid.shp")
)
# Store the display quantile cut-offs used by the colour scale.
csv_write(
  tibble::tibble(quantile = c("Q1", "Q99"), value = c(q[[1]], q[[2]])),
  op("fig-scenario_diff_map__quantile_caps.csv")
)
# Closure-area outline (the blue polygons drawn on every panel).
closure_outline <- sf::st_read(closure_areas_file, quiet = TRUE) |>
  sf::st_zm() |> sf::st_transform(4326)
st_write_clean(closure_outline, op("fig-spatial__closure_areas.shp"))
# Labelled ports drawn on the maps.
primary_port_names <- c("Crescent_City","Eureka","Fort_Bragg","Bodega_Bay",
  "San_Francisco","Moss_Landing","Monterey","Morro_Bay","Santa_Barbara",
  "Oxnard","Newport_Beach","Oceanside")
ports_sf <- harbors_oi |>
  dplyr::filter(port_name %in% primary_port_names) |>
  dplyr::mutate(lon = as.numeric(lon), lat = as.numeric(lat),
                label = gsub("_", " ", port_name)) |>
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)
st_write_clean(ports_sf, op("fig-spatial__ports.shp"))

# ===========================================================================
# FIGURE 1: fig-detail_spatial_diff_with_gradient.png
#   Panel A = zoomed Humboldt + Morro Bay maps of the SAME effort-difference
#             grid above (reused via fig-scenario_diff_map__*.shp).
#   Panel B = GAM-derived fishing-effort response vs distance from each lease.
# ===========================================================================
message("\n[3/5] FIGURE: detail_spatial_diff_with_gradient (panel B gradients) ...")
gradient_fe_plots <- generate_gradient_fe_plots(
  vmslike_baseline_sf,
  vmslike_closure_sf,
  closure_areas_file,
  land_map_file
)
# Each response_* is a ggplot whose layer data is the per-distance fitted
# response (closure relative to baseline) with a 95% CI ribbon and a
# significance flag. Pull the plotted data frame straight from the object.
extract_response_df <- function(p, site) {
  d <- p$data
  tibble::tibble(
    site        = site,
    distance    = d$distance,
    diff        = d$.diff,
    baseline    = d$.baseline,
    se          = d$.se,
    response    = exp(d$.diff) / exp(d$.baseline),
    response_lo = exp(d$.diff - 1.96 * d$.se) / exp(d$.baseline),
    response_hi = exp(d$.diff + 1.96 * d$.se) / exp(d$.baseline),
    significant = d$.significant
  ) |> dplyr::arrange(distance)
}
gradient_df <- dplyr::bind_rows(
  extract_response_df(gradient_fe_plots$response_humboldt, "Humboldt"),
  extract_response_df(gradient_fe_plots$response_morrobay, "Morro Bay")
)
csv_write(gradient_df, op("fig-detail_spatial_diff_with_gradient__gradient_response.csv"))

# ===========================================================================
# FIGURES 3 & 4: harbour / metier change-report boxplots
#   Plotted objects (per facet "metric"):
#     - boxplots of per-simulation percent change (closure vs baseline)
#     - a point = percent change of the means
#     - an asterisk flag for significant groups
# ===========================================================================
message("\n[4/5] FIGURES: harbour & metier change-report boxplots ...")
metiers_names <- read.table(metier_names_file, header = TRUE)
vmslike_scenarios <- list(
  baseline = readRDS(vmslike_baseline_file),
  closure  = readRDS(vmslike_closure_file)
)
vessels_fishing_in_closures <- select_vessels_fishing_in_closures(
  vmslike_scenarios, closure_areas_file
)
loglike_by_metier <- generate_metier_disagregated_loglike_scenarios_outputs(
  list(
    baseline = readRDS(loglike_baseline_file),
    closure  = readRDS(loglike_closure_file)
  ),
  metiers_names,
  names_harbours_file,
  vessels_fishing_in_closures
)

# The boxplot's change_plot is wrapped in cowplot::ggdraw when the facet count
# is odd (it is here: 13 metric facets), which hides the plotted data frames.
# The copied function therefore also returns $plot_data with the three frames
# the figure draws (boxplots / mean-change points / significance asterisks).
# We write each to its simplest tabular form, keeping only plotted columns.
harvest_box <- function(boxplot_obj, grouping_by, prefix) {
  pd <- boxplot_obj$plot_data

  # The function assigns the plotted x-axis order via the factor LEVELS of the
  # grouping column (ports geographically, metiers/leases by mean change).
  # Capture that order so the extracts and the redraw match the figure exactly.
  grp_levels <- levels(pd$per_simulation_change[[grouping_by]])
  metric_levels <- levels(pd$per_simulation_change$metric)
  order_rows <- function(df) {
    df <- as.data.frame(df)
    if (!is.null(grp_levels) && grouping_by %in% names(df)) {
      df[[grouping_by]] <- factor(as.character(df[[grouping_by]]), levels = grp_levels)
    }
    if (!is.null(metric_levels) && "metric" %in% names(df)) {
      df$metric <- factor(as.character(df$metric), levels = metric_levels)
    }
    if (grouping_by %in% names(df) && "metric" %in% names(df)) {
      df <- df[order(df[[grouping_by]], df$metric), ]
    }
    df
  }

  # Persist the plotted axis orders alongside the data so the redraw is exact.
  readr::write_csv(
    tibble::tibble(grouping = grouping_by, axis_order = grp_levels),
    op(sprintf("%s__group_order.csv", prefix))
  )

  # Boxplot layer: per-simulation percent change (percent_change_plot is the
  # whisker-clipped value actually drawn; percent_change is the raw value).
  per_sim <- order_rows(pd$per_simulation_change)
  keep_cols <- function(df, cols) {
    df <- df[, intersect(cols, names(df)), drop = FALSE]
    # store factors as plain character so the CSV holds readable labels
    dplyr::mutate(tibble::as_tibble(df), dplyr::across(where(is.factor), as.character))
  }

  per_sim <- keep_cols(per_sim,
    c(grouping_by, "metric", "baseline", "closure", "percent_change",
      "percent_change_plot", "direction", "significant", "whisk_low", "whisk_high"))
  csv_write(per_sim, op(sprintf("%s__per_simulation_change.csv", prefix)))

  # Point layer: percent change of the means (one value per group x metric).
  pm <- keep_cols(order_rows(pd$percent_change_of_means),
    c(grouping_by, "metric", "mean_baseline", "mean_closure",
      "pct_of_means", "direction"))
  csv_write(pm, op(sprintf("%s__percent_change_of_means.csv", prefix)))

  # Asterisk layer: groups flagged as significant (drawn at panel top).
  sg <- order_rows(pd$significant_groups)
  sg <- keep_cols(sg,
    c(grouping_by, "metric", "significant", "whisk_low", "whisk_high"))
  csv_write(sg, op(sprintf("%s__significant_groups.csv", prefix)))
  invisible(NULL)
}

harbour_box <- generate_change_report_table_disaggregated_boxplot(
  loglike_by_metier, grouping_by = "harbour", palette = direction_palette
)
harvest_box(harbour_box, "harbour", "fig-harbour_change_report_table_boxplot")

metier_box <- generate_change_report_table_disaggregated_boxplot(
  loglike_by_metier, grouping_by = "metier", palette = direction_palette
)
harvest_box(metier_box, "metier", "fig-metier_change_report_table_boxplot")

# ===========================================================================
# FIGURE 5: figS-lease_area_adjustments.png
#   Core plotted object: lease-area polygons across three versions
#   (2016-Trident, 2018, 2021-Final), plus DISPLACE graph mesh, study-area
#   boundary, and ports.
# ===========================================================================
message("\n[5/5] FIGURE: lease_area_adjustments ...")
# The lease-version polygons ARE the figure's data; copy them out directly
# (re-projected to 4326 for a clean standalone shapefile).
lease_versions <- sf::st_read(lease_area_versions_f, quiet = TRUE) |>
  sf::st_zm() |> sf::st_transform(4326)
st_write_clean(lease_versions, op("figS-lease_area_adjustments__lease_versions.shp"))

# DISPLACE graph mesh (segments), parsed exactly as the figure function does.
general <- readRDS(general_directories_f)
general$main.path.param.gis <- dp("from_analysis", "displace_raw_inputs")
coord <- unlist(read.table(file.path(general$main.path.param.gis, "GRAPH", "coord2.dat")))
graph <- unlist(read.table(file.path(general$main.path.param.gis, "GRAPH", "graph2.dat")))
pl <- length(coord) %/% 3
coord <- cbind(x = as.numeric(coord[1:pl]), y = as.numeric(coord[(pl + 1):(2 * pl)]))
pl <- length(graph) %/% 3
graph <- cbind(x = as.numeric(graph[1:pl]), y = as.numeric(graph[(pl + 1):(2 * pl)]))
segments_sf <- sf::st_sfc(
  mapply(function(i, j) sf::st_linestring(rbind(coord[i + 1, ], coord[j + 1, ])),
         graph[, 1], graph[, 2], SIMPLIFY = FALSE),
  crs = 4326
) |> sf::st_zm() |> sf::st_sf(geometry = _)
st_write_clean(segments_sf, op("figS-lease_area_adjustments__graph_segments.shp"))

# Study-area outer boundary used as the blue contour.
dis_graph_area_sf <- readRDS(dis_grap_shp_file)$dis_graph_area_sf |> sf::st_transform(4326)
st_write_clean(sf::st_sf(geometry = sf::st_geometry(dis_graph_area_sf)),
               op("figS-lease_area_adjustments__study_area.shp"))

# Ports (full harbors_oi set used in this figure).
ports_all <- harbors_oi |>
  dplyr::mutate(lon = as.numeric(lon), lat = as.numeric(lat)) |>
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)
st_write_clean(ports_all, op("figS-lease_area_adjustments__ports.shp"))

message("\nDone. Extracted data written to: ", out_dir)
