# 02_plot_from_extracts.R
# ---------------------------------------------------------------------------
# Reads the CSV/shapefile extracts written by 01_extract_figure_data.R and
# redraws the five paper figures from them alone. The ONLY thing that changed
# relative to the published figures is the starting-point data: here we start
# from the simplified extracts instead of the full DISPLACE outputs.
#
# This script does NOT use copied_functions.R or any repo function -- it is a
# standalone re-draw, so it doubles as a check that the extracts carry
# everything the figures need.
#
# Outputs (PNG) are written next to the inputs, in ./figures/.
#
# Run:  Rscript figure_data_extracts/02_plot_from_extracts.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(cowplot)
  library(scales)
  library(ggrepel)
  library(ggnewscale)
  library(readr)
  library(tibble)
  library(rnaturalearth)
  library(paletteer)
  library(patchwork)
  library(classInt)
  library(ggallin)
})

sf::sf_use_s2(FALSE)

# ---- Locate folders -------------------------------------------------------
this_dir <- tryCatch(
  dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
  error = function(e) NA_character_
)
if (is.na(this_dir) || length(this_dir) == 0) {
  this_dir <- file.path(getwd(), "figure_data_extracts")
}
in_dir  <- file.path(this_dir, "extracted_data")
fig_dir <- file.path(this_dir, "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

ip <- function(...) file.path(in_dir, ...)
fp <- function(...) file.path(fig_dir, ...)

save_png <- function(plot, file, w, h) {
  ggplot2::ggsave(fp(file), plot, width = w, height = h, dpi = 300, bg = "white")
  message("  wrote figures/", file)
}

# Shared direction palette (matches r/config.R direction_palette).
direction_palette <- list(
  positive = list(color = "#bb4949", alpha = 0.45),
  negative = list(color = "#2166AC", alpha = 0.20)
)

# ===========================================================================
# Shared spatial layers (read once)
# ===========================================================================
diff_grid  <- sf::st_read(ip("fig-scenario_diff_map__effort_difference_grid.shp"), quiet = TRUE)
closure_sf <- sf::st_read(ip("fig-spatial__closure_areas.shp"), quiet = TRUE) |> sf::st_union()
ports_sf   <- sf::st_read(ip("fig-spatial__ports.shp"), quiet = TRUE)
caps       <- readr::read_csv(ip("fig-scenario_diff_map__quantile_caps.csv"), show_col_types = FALSE)
q1  <- caps$value[caps$quantile == "Q1"]
q99 <- caps$value[caps$quantile == "Q99"]

# Restore the friendly names from the short shapefile field names.
diff_grid <- dplyr::rename(diff_grid,
  fe_diff_clipped = fe_diff_cl, baseline = base, closure = clos)

# Shared diverging colour scale used by the spatial figures (same as paper).
mid_raw  <- min(abs(q1), q99) / 2
mid_step <- 10^floor(log10(mid_raw))
mid      <- round(mid_raw / mid_step) * mid_step
shared_scale <- ggplot2::scale_fill_gradient2(
  low = "black", mid = "white", high = "red", midpoint = 0,
  name = "Δ Average annual\nfishing effort (h) OWF - BAU",
  trans = "identity",
  breaks = c(q1, -mid, 0, mid, q99),
  labels = c("Q1", as.character(-mid), "0", as.character(mid), "Q99"),
  limits = c(q1, q99), na.value = "transparent",
  guide = ggplot2::guide_colourbar(
    title.position = "left", title.vjust = 1, label.position = "bottom",
    barwidth = grid::unit(12, "lines"), barheight = grid::unit(0.8, "lines"),
    title.theme = ggplot2::element_text(size = 9, margin = ggplot2::margin(r = 10)),
    frame.colour = "black", frame.linewidth = 0.1,
    ticks.colour = "black", ticks.linewidth = 0.1
  )
)

# Basemaps from Natural Earth (same source as the paper functions).
ca_sf <- rnaturalearth::ne_states(country = "United States of America", returnclass = "sf") |>
  dplyr::filter(name == "California") |> sf::st_transform(4326)
land_states <- rnaturalearth::ne_states(
  country = c("United States of America", "Mexico"), returnclass = "sf"
) |> sf::st_transform(4326)

ports_sf <- ports_sf |> dplyr::mutate(label = gsub("_", " ", port_name))

# ===========================================================================
# FIGURE 2: fig-scenario_diff_map.png  (full CA extent)
# ===========================================================================
message("\n[1] fig-scenario_diff_map.png ...")
states <- ggplot2::map_data("state", region = "california")
sb <- list(xmin = min(states$long), xmax = max(states$long),
           ymin = min(states$lat),  ymax = max(states$lat))

# Shared plot window covering the FULL effort extent (the grid reaches offshore
# past the California state bbox; using the state bbox alone clips effort on the
# left/bottom). Used by both the diff map and the actual-effort maps so they
# share the exact same framing.
eff_nonzero <- diff_grid |> dplyr::filter(baseline > 0 | closure > 0) |>
  sf::st_transform(4326)
eff_bb <- sf::st_bbox(eff_nonzero)
eff_win <- list(
  xmin = as.numeric(eff_bb["xmin"]) - 0.15,
  xmax = sb$xmax,
  ymin = as.numeric(eff_bb["ymin"]) - 0.15,
  ymax = max(sb$ymax, as.numeric(eff_bb["ymax"])) + 0.1
)

# Diverging Δ-effort scale, but formatted like the actual-effort colorbar
# (bottom, horizontal, framed) so the two map families share their styling.
diff_scale_bottom <- shared_scale
diff_scale_bottom$guide <- ggplot2::guide_colourbar(
  barwidth = grid::unit(6, "cm"), barheight = grid::unit(0.3, "cm"),
  title.position = "left", title.vjust = 1,
  title.theme = ggplot2::element_text(size = 9, margin = ggplot2::margin(r = 10)),
  frame.colour = "black", frame.linewidth = 0.1,
  ticks.colour = "black", ticks.linewidth = 0.1)

# Build the diff map with the SAME elements as the actual-effort maps
# (only the fill gradient differs): grey90/white CA, blue closure outlines,
# black port points + ggrepel labels, full effort window, bottom legend.
fe_map_full <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = diff_grid, ggplot2::aes(fill = fe_diff_clipped), color = NA) +
  ggplot2::geom_sf(data = ca_sf, fill = "grey90", color = "white", linewidth = 0.1) +
  diff_scale_bottom +
  ggplot2::geom_sf(data = closure_sf, fill = "white", color = "blue", alpha = 0.1) +
  ggplot2::geom_sf(data = ports_sf, color = "black", size = 0.9) +
  ggrepel::geom_text_repel(data = ports_sf,
    ggplot2::aes(label = label, geometry = geometry), stat = "sf_coordinates",
    nudge_x = 0.2, nudge_y = ifelse(ports_sf$port_name == "Crescent_City", -0.1, 0.1),
    direction = "y", hjust = 0, segment.color = NA, box.padding = 0.2,
    point.padding = 0.05, force = 1, force_pull = 5, max.iter = 10000,
    size = 2.4, bg.color = scales::alpha("white", 0.6), bg.r = 0.1) +
  ggplot2::labs(title = "OWF - BAU (difference)") +
  ggplot2::coord_sf(xlim = c(eff_win$xmin, eff_win$xmax),
                    ylim = c(eff_win$ymin, eff_win$ymax), crs = 4326) +
  ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank(),
    plot.title = ggplot2::element_text(size = 12, face = "bold"),
    legend.title = ggplot2::element_text(size = 9), legend.text = ggplot2::element_text(size = 8),
    legend.key.size = grid::unit(0.5, "cm"), legend.position = "bottom",
    legend.background = ggplot2::element_rect(fill = scales::alpha("white", 0.6), color = NA),
    legend.direction = "horizontal")

# Violin distribution inset (unclipped fe_diff, Q1/Q99 red ticks).
diff_distribution <- ggplot2::ggplot(diff_grid, ggplot2::aes(x = "", y = fe_diff)) +
  ggplot2::geom_violin(fill = "gray80", color = "black", linewidth = 0.1) +
  ggplot2::geom_segment(data = data.frame(y = c(q1, q99)),
    ggplot2::aes(x = 0.8, xend = 1.2, y = y, yend = y), color = "red", linewidth = 0.3) +
  ggplot2::annotate("text", x = 1.25, y = q1, label = "Q1", hjust = 1, vjust = 4,
                    size = 2.5, color = "red") +
  ggplot2::annotate("text", x = 1.25, y = q99, label = "Q99", hjust = 0, vjust = 4,
                    size = 2.5, color = "red") +
  ggplot2::facet_grid(. ~ "Full distribution of Δ average annual effort (h)") +
  ggplot2::coord_flip() + ggplot2::labs(y = "", x = NULL) +
  ggplot2::theme_bw(base_size = 8) +
  ggplot2::theme(
    axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
    axis.title = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
    plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = "black", linewidth = 0.05),
    strip.background = ggplot2::element_rect(fill = "white", color = "black", linewidth = 0.2),
    strip.text = ggplot2::element_text(hjust = 0, vjust = 1, face = "bold", size = 6.5))

scenario_diff_map <- cowplot::ggdraw(fe_map_full) +
  cowplot::draw_plot(diff_distribution, x = 0.45, y = 0.68, width = 0.42, height = 0.16)
save_png(scenario_diff_map, "fig-scenario_diff_map.png", 6, 6)

# ===========================================================================
# NEW FIGURES: actual OWF and BAU fishing effort (not the difference)
#   Same display style as fig-spatial_validation.png panel A: a choropleth of
#   average annual fishing effort on the shared teal->red pseudo-log
#   sequential scale, with ports + closure outlines. The two maps (OWF =
#   closure run, BAU = baseline run) use the SAME colour scale, derived from
#   the combined OWF+BAU effort distribution so they are directly comparable.
# The per-cell actual effort levels are already in the extracted grid:
#   `base` = BAU (baseline) effort, `clos` = OWF (closure) effort.
# ===========================================================================
message("\n[1b] actual OWF & BAU fishing effort maps ...")

# Long form: one row per (cell, scenario) with non-zero effort.
effort_long <- dplyr::bind_rows(
  diff_grid |> dplyr::transmute(Index, fe = baseline, scenario = "BAU"),
  diff_grid |> dplyr::transmute(Index, fe = closure, scenario = "OWF")
) |>
  dplyr::filter(fe > 0)

# (eff_win, the full-effort-extent plot window, is defined above and reused.)

# Shared breaks/palette (same construction as the validation panel A):
# 6 quantile bins over [min, Q99] + a darker outlier bin over (Q99, max].
custom_palette <- c("#d9d9d9", "#b2e2e2", "#66c2a4", "#fecc5c",
                    "#fd8d3c", "#f03b20", "#a3001a")
q99_eff <- as.numeric(stats::quantile(effort_long$fe, probs = 0.99, na.rm = TRUE))
max_eff <- max(effort_long$fe, na.rm = TRUE)
main_vals <- effort_long$fe[effort_long$fe <= q99_eff]
main_breaks <- classInt::classIntervals(main_vals, n = length(custom_palette) - 1,
                                         style = "quantile")$brks
main_breaks[length(main_breaks)] <- q99_eff
eff_breaks <- c(main_breaks, max_eff)

stops_breaks <- c(0, eff_breaks[-1])
pl_breaks <- ggallin::pseudolog10_trans$transform(stops_breaks)
fill_stops <- (pl_breaks - pl_breaks[1]) / (pl_breaks[length(pl_breaks)] - pl_breaks[1])
decade_breaks <- 10^seq(1, ceiling(log10(eff_breaks[length(eff_breaks)])))
decade_breaks <- decade_breaks[decade_breaks <= eff_breaks[length(eff_breaks)]]
legend_breaks <- c(0, decade_breaks)

effort_fill_scale <- ggplot2::scale_fill_gradientn(
  colours = custom_palette, values = fill_stops,
  trans = ggallin::pseudolog10_trans,
  limits = c(0, eff_breaks[length(eff_breaks)]),
  breaks = legend_breaks, labels = as.character(legend_breaks),
  name = "Average annual\nfishing effort (h)", na.value = "transparent")

draw_effort_map <- function(scenario_label, title_txt) {
  cells <- diff_grid |>
    dplyr::mutate(fe = if (scenario_label == "BAU") baseline else closure) |>
    dplyr::filter(fe > 0)
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = cells, ggplot2::aes(fill = fe), color = NA) +
    ggplot2::geom_sf(data = ca_sf, fill = "grey90", color = "white", linewidth = 0.1) +
    effort_fill_scale +
    ggplot2::guides(fill = ggplot2::guide_colorbar(
      barwidth = grid::unit(6, "cm"), barheight = grid::unit(0.3, "cm"),
      title.position = "left", title.vjust = 1,
      title.theme = ggplot2::element_text(size = 9, margin = ggplot2::margin(r = 10)),
      frame.colour = "black", frame.linewidth = 0.1,
      ticks.colour = "black", ticks.linewidth = 0.1)) +
    ggplot2::geom_sf(data = closure_sf, fill = "white", color = "blue", alpha = 0.1) +
    ggplot2::geom_sf(data = ports_sf, color = "black", size = 0.9) +
    ggrepel::geom_text_repel(data = ports_sf,
      ggplot2::aes(label = label, geometry = geometry), stat = "sf_coordinates",
      nudge_x = 0.2, nudge_y = ifelse(ports_sf$port_name == "Crescent_City", -0.1, 0.1),
      direction = "y", hjust = 0, segment.color = NA, box.padding = 0.2,
      point.padding = 0.05, force = 1, force_pull = 5, max.iter = 10000,
      size = 2.4, bg.color = scales::alpha("white", 0.6), bg.r = 0.1) +
    ggplot2::labs(title = title_txt) +
    ggplot2::coord_sf(xlim = c(eff_win$xmin, eff_win$xmax),
                      ylim = c(eff_win$ymin, eff_win$ymax), crs = 4326) +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 9), legend.text = ggplot2::element_text(size = 8),
      legend.key.size = grid::unit(0.5, "cm"), legend.position = "bottom",
      legend.background = ggplot2::element_rect(fill = scales::alpha("white", 0.6), color = NA),
      legend.direction = "horizontal")
}

save_png(draw_effort_map("OWF", "OWF (closure)"),
         "fig-actual_effort_OWF.png", 6, 6)
save_png(draw_effort_map("BAU", "BAU (baseline)"),
         "fig-actual_effort_BAU.png", 6, 6)

# ===========================================================================
# FIGURE 1: fig-detail_spatial_diff_with_gradient.png
#   Panel A = zoomed Humboldt + Morro Bay maps of the effort-difference grid.
#   Panel B = GAM gradient responses (read from CSV).
# ===========================================================================
message("\n[2] fig-detail_spatial_diff_with_gradient.png ...")
bb_h <- c(xmin = -125.4661629, xmax = -123.5338371, ymin = 39.7, ymax = 42.0)
bb_m <- c(xmin = -122.5,       xmax = -120.7,       ymin = 34.555, ymax = 36.855)

# Custom label positions for the zoomed panels (same as the paper function).
humboldt_custom_labels <- data.frame(
  label = c("Crescent City", "Eureka"),
  label_x_custom = c(-123.87, -123.85), label_y_custom = c(41.9, 40.75))
morro_custom_labels <- data.frame(
  label = c("Moss Landing", "Monterey", "Morro Bay"),
  label_x_custom = c(-121.3, -121.6, -120.95), label_y_custom = c(36.75, 36.5, 35.7))

zoom_map <- function(title_txt, bb, port_labels) {
  bb_box <- sf::st_as_sfc(sf::st_bbox(c(xmin = bb[["xmin"]], xmax = bb[["xmax"]],
    ymin = bb[["ymin"]], ymax = bb[["ymax"]]), crs = 4326))
  ports_in <- ports_sf[sf::st_intersects(ports_sf, bb_box, sparse = FALSE), ]

  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = diff_grid, ggplot2::aes(fill = fe_diff_clipped), color = NA) +
    ggplot2::geom_sf(data = land_states, fill = "grey90", color = "black", linewidth = 0.15) +
    ggplot2::geom_sf(data = closure_sf, fill = NA, color = "blue", linewidth = 0.5)

  if (nrow(ports_in) > 0) {
    pc <- sf::st_coordinates(ports_in) |> as.data.frame() |>
      dplyr::mutate(label = ports_in$label) |> dplyr::arrange(dplyr::desc(Y)) |>
      dplyr::left_join(port_labels, by = "label") |>
      dplyr::mutate(label_x = label_x_custom, label_y = label_y_custom)
    p <- p +
      ggplot2::geom_sf(data = ports_in, shape = 21, fill = "white", color = "black",
                       size = 2, stroke = 0.8) +
      ggrepel::geom_text_repel(data = pc, ggplot2::aes(x = X, y = Y, label = label),
        nudge_x = pc$label_x - pc$X, nudge_y = pc$label_y - pc$Y, size = 4.2,
        segment.size = 0.3, segment.color = "black", min.segment.length = 0,
        box.padding = 0.4, point.padding = 0.3, force = 0, force_pull = 0,
        max.overlaps = Inf, seed = 1)
  }

  p + shared_scale +
    ggplot2::coord_sf(xlim = c(bb[["xmin"]], bb[["xmax"]]),
                      ylim = c(bb[["ymin"]], bb[["ymax"]]), expand = FALSE, crs = 4326) +
    ggplot2::labs(title = title_txt) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 14, hjust = 0.15),
      legend.position = "none"
    )
}
p_h <- zoom_map("Humboldt", bb_h, humboldt_custom_labels)
p_m <- zoom_map("Morro Bay", bb_m, morro_custom_labels)

legend_src <- p_h + shared_scale +
  ggplot2::theme(legend.position = "bottom", legend.direction = "horizontal")
shared_legend <- cowplot::get_legend(legend_src)
maps_row <- cowplot::plot_grid(p_h, p_m, nrow = 1, align = "hv")
panelA <- cowplot::plot_grid(maps_row, shared_legend, ncol = 1, rel_heights = c(1, 0.18))

# Panel B: gradient response vs distance (significant solid, else dotted).
grad <- readr::read_csv(ip("fig-detail_spatial_diff_with_gradient__gradient_response.csv"),
                        show_col_types = FALSE)
make_gradient_panel <- function(df, site) {
  d <- df |> dplyr::filter(site == !!site) |> dplyr::arrange(distance) |>
    dplyr::mutate(segment_id = cumsum(significant != dplyr::lag(significant,
                  default = dplyr::first(significant))))
  ggplot2::ggplot(d, ggplot2::aes(x = distance, y = response)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = response_lo, ymax = response_hi), alpha = 0.2) +
    ggplot2::geom_line(ggplot2::aes(linetype = significant, group = segment_id), linewidth = 0.8) +
    ggplot2::geom_hline(yintercept = 1, alpha = 0.5) +
    ggplot2::scale_linetype_manual(
      values = c("Significant" = "solid", "Non-significant" = "dotted"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(0, 30, 5), limits = c(0, 30), expand = c(0, 0)) +
    ggplot2::labs(title = site, x = "Distance from lease area (km)", y = NULL) +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   legend.position = "bottom")
}
g_h <- make_gradient_panel(grad, "Humboldt")
g_m <- make_gradient_panel(grad, "Morro Bay")
grad_legend <- cowplot::get_legend(g_h)
shared_y <- cowplot::ggdraw() +
  cowplot::draw_label("Fishing effort (proportion of reference level)", angle = 90, size = 10)
plots_col <- cowplot::plot_grid(
  g_h + ggplot2::theme(legend.position = "none"),
  g_m + ggplot2::theme(legend.position = "none"),
  ncol = 1, align = "v")
panelB <- cowplot::plot_grid(
  cowplot::plot_grid(shared_y, plots_col, ncol = 2, rel_widths = c(0.08, 1)),
  grad_legend, ncol = 1, rel_heights = c(1, 0.06))

detail_fig <- cowplot::plot_grid(panelA, panelB, labels = c("A", "B"),
  label_size = 12, ncol = 2, rel_widths = c(0.7, 0.3))
save_png(detail_fig, "fig-detail_spatial_diff_with_gradient.png", 12, 8)

# ===========================================================================
# FIGURES 3 & 4: harbour / metier change-report boxplots
# ===========================================================================
message("\n[3] change-report boxplots (harbour + metier) ...")
custom_order_plot <- c(
  "Fishing effort (%)", "Steaming effort (%)", "Total time at sea (%)",
  "Distance traveled (%)", "Total catch (%)", "Total revenue (%)",
  "Catch of DTS species (%)", "Revenue from DTS species (%)",
  "Catch of non-DTS species (%)", "Revenue from non-DTS species (%)",
  "Net profit (%)", "Net profit (M USD)")

draw_boxplot_fig <- function(prefix, grouping_by) {
  per_sim <- readr::read_csv(ip(sprintf("%s__per_simulation_change.csv", prefix)),
                             show_col_types = FALSE)
  pmeans  <- readr::read_csv(ip(sprintf("%s__percent_change_of_means.csv", prefix)),
                             show_col_types = FALSE)
  sig_f <- ip(sprintf("%s__significant_groups.csv", prefix))
  sigs <- if (file.exists(sig_f)) readr::read_csv(sig_f, show_col_types = FALSE) else NULL

  grp <- grouping_by
  # Plotted x-axis order was saved by the extract step; fall back to row order.
  order_f <- ip(sprintf("%s__group_order.csv", prefix))
  grp_levels <- if (file.exists(order_f)) {
    readr::read_csv(order_f, show_col_types = FALSE)$axis_order
  } else {
    unique(as.character(per_sim[[grp]]))
  }
  metric_levels <- intersect(custom_order_plot, unique(per_sim$metric))

  per_sim <- per_sim |>
    dplyr::mutate(!!grp := factor(.data[[grp]], levels = grp_levels),
                  metric = factor(metric, levels = metric_levels))
  pmeans <- pmeans |>
    dplyr::mutate(!!grp := factor(.data[[grp]], levels = grp_levels),
                  metric = factor(metric, levels = metric_levels))
  if (!is.null(sigs) && nrow(sigs) > 0) {
    sigs <- sigs |>
      dplyr::mutate(!!grp := factor(.data[[grp]], levels = grp_levels),
                    metric = factor(metric, levels = metric_levels))
  }

  x_label <- if (grp == "harbour") "Ports" else "Métier"

  # Harbour: superscript footnotes + bold for the two lease-adjacent ports;
  # plus the extra legend caption lines. Metier: plain labels.
  if (grp == "harbour") {
    box_x_labels <- function(x) {
      x <- gsub("_", " ", x)
      dplyr::case_when(x == "Eureka" ~ "Eureka¹",
                       x == "Morro Bay" ~ "Morro Bay²", TRUE ~ x)
    }
    box_caption <- "✱ Significant differences\n¹ Closest port to Humboldt area\n² Closest port to Morro Bay area"
    box_legend_guide <- ggplot2::guide_legend(title.position = "right", ncol = 1)
    x_levels <- levels(per_sim[[grp]])
    x_face <- ifelse(x_levels %in% c("Eureka", "Morro_Bay"), "bold", "plain")
    x_axis_text <- ggplot2::element_text(angle = 45, hjust = 1, size = 12, face = x_face)
  } else {
    box_x_labels <- function(x) gsub("_", " ", x)
    box_caption <- "✱ Significant differences"
    box_legend_guide <- ggplot2::guide_legend(nrow = 1)
    x_axis_text <- ggplot2::element_text(angle = 45, hjust = 1, size = 12)
  }

  p <- ggplot2::ggplot(per_sim, ggplot2::aes(x = .data[[grp]], y = percent_change_plot)) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.2) +
    ggplot2::geom_boxplot(ggplot2::aes(fill = direction), width = 0.7,
                          outlier.shape = NA, linewidth = 0.25) +
    ggplot2::scale_fill_manual(
      breaks = c("positive", "negative"),
      values = c(positive = scales::alpha(direction_palette$positive$color, direction_palette$positive$alpha),
                 negative = scales::alpha(direction_palette$negative$color, direction_palette$negative$alpha)),
      labels = c(positive = "Positive change", negative = "Negative change"),
      name = box_caption, na.value = "grey70", guide = box_legend_guide) +
    ggnewscale::new_scale_fill() +
    ggplot2::geom_point(data = pmeans,
      ggplot2::aes(x = .data[[grp]], y = pct_of_means, fill = direction),
      inherit.aes = FALSE, size = 2.5, shape = 21) +
    ggplot2::scale_fill_manual(
      values = c(positive = direction_palette$positive$color,
                 negative = direction_palette$negative$color),
      guide = "none", na.value = "grey70")

  if (!is.null(sigs) && nrow(sigs) > 0) {
    p <- p + ggplot2::geom_text(data = sigs,
      ggplot2::aes(x = .data[[grp]], label = "*"), y = Inf,
      inherit.aes = FALSE, vjust = 1.5, size = 7)
  }

  p <- p +
    ggplot2::scale_y_continuous(
      labels = function(x) ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x)),
      expand = ggplot2::expansion(mult = c(0.1, 0.15))) +
    ggplot2::scale_x_discrete(labels = box_x_labels) +
    ggplot2::labs(x = x_label, y = "Change (closure vs baseline)") +
    ggplot2::facet_wrap(~metric, scales = "free_y", ncol = 2) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = x_axis_text,
      strip.text = ggplot2::element_text(size = 12, face = "bold"),
      axis.title = ggplot2::element_text(size = 12, face = "bold"),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top", legend.justification = "center",
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9))

  # Original blanks the lone bottom-left x-axis when facet count is odd (13).
  n_facets <- length(unique(stats::na.omit(per_sim$metric)))
  if (n_facets %% 2 == 1) {
    gt <- ggplot2::ggplotGrob(p)
    panels <- gt$layout[grepl("^panel", gt$layout$name), ]
    last_row_t <- max(panels$t)
    lone_l <- min(panels$l[panels$t == last_row_t])
    axes_b <- gt$layout[grepl("^axis-b", gt$layout$name), ]
    target <- axes_b[axes_b$l == lone_l & axes_b$t > last_row_t, ]
    if (nrow(target) > 0) {
      target <- target[which.min(target$t), ]
      gt$grobs[[which(gt$layout$name == target$name[1])]] <- grid::nullGrob()
    }
    p <- cowplot::ggdraw() + cowplot::draw_grob(gt)
  }
  p
}

save_png(draw_boxplot_fig("fig-harbour_change_report_table_boxplot", "harbour"),
         "fig-harbour_change_report_table_boxplot.png", 8, 12)
save_png(draw_boxplot_fig("fig-metier_change_report_table_boxplot", "metier"),
         "fig-metier_change_report_table_boxplot.png", 8, 12)

# ===========================================================================
# FIGURE 5: figS-lease_area_adjustments.png
# ===========================================================================
message("\n[4] figS-lease_area_adjustments.png ...")
lease_versions <- sf::st_read(ip("figS-lease_area_adjustments__lease_versions.shp"), quiet = TRUE)
graph_seg      <- sf::st_read(ip("figS-lease_area_adjustments__graph_segments.shp"), quiet = TRUE)
study_area     <- sf::st_read(ip("figS-lease_area_adjustments__study_area.shp"), quiet = TRUE)
ports_all      <- sf::st_read(ip("figS-lease_area_adjustments__ports.shp"), quiet = TRUE)

okabe <- paletteer::paletteer_d("colorblindr::OkabeIto")
version_palette <- c("2016-Trident" = okabe[[3]], "2018" = okabe[[7]], "2021-Final" = okabe[[1]])

trident <- dplyr::filter(lease_versions, version == "2016-Trident")
data18  <- dplyr::filter(lease_versions, version == "2018")
data22b <- dplyr::filter(lease_versions, version == "2021-Final")

final_leases_labelled <- data22b |> sf::st_union() |> sf::st_cast("POLYGON") |>
  sf::st_sf(geometry = _) |>
  dplyr::mutate(lease_area = c("Morro Bay \nlease area", "Humboldt \nlease area"))

base_theme <- ggplot2::theme(
  axis.text = ggplot2::element_text(size = 7), axis.title = ggplot2::element_blank(),
  axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
  legend.text = ggplot2::element_text(size = 8), legend.title = ggplot2::element_text(size = 9),
  panel.grid = ggplot2::element_blank(), panel.background = ggplot2::element_blank(),
  axis.line = ggplot2::element_line(colour = "black"))

california <- ggplot2::map_data("state", region = "california")
ca_bbox <- sf::st_bbox(sf::st_as_sf(california, coords = c("long", "lat"), crs = 4326))
seg_bbox <- sf::st_bbox(graph_seg)
panel_a_xlim <- c(as.numeric(seg_bbox["xmin"]) - 1.0, as.numeric(ca_bbox["xmax"]))
panel_a_ylim <- c(as.numeric(ca_bbox["ymin"]) - 0.4, as.numeric(ca_bbox["ymax"]) + 0.4)

# Zoom bboxes (identical-size square windows), as in the paper function.
all_versions <- dplyr::bind_rows(trident, data18, data22b)
hum_union <- sf::st_union(dplyr::filter(all_versions,
  sf::st_coordinates(sf::st_centroid(geometry))[, 2] > 38))
morro_union <- sf::st_union(dplyr::filter(all_versions,
  sf::st_coordinates(sf::st_centroid(geometry))[, 2] < 38))
raw_bboxes <- list(humboldt = as.list(sf::st_bbox(hum_union)),
                   morrobay = as.list(sf::st_bbox(morro_union)))
lat_spans <- vapply(raw_bboxes, function(b) b$ymax - b$ymin, numeric(1))
lon_spans <- vapply(raw_bboxes, function(b) b$xmax - b$xmin, numeric(1))
centers_lat <- vapply(raw_bboxes, function(b) (b$ymin + b$ymax) / 2, numeric(1))
lon_in_lat_units <- lon_spans * cos(centers_lat * pi / 180)
half_side_lat <- max(c(lat_spans, lon_in_lat_units)) * 0.6
zoom_bboxes <- lapply(seq_along(raw_bboxes), function(i) {
  b <- raw_bboxes[[i]]; cx <- (b$xmin + b$xmax) / 2; cy <- centers_lat[i]
  half_lon <- half_side_lat / cos(cy * pi / 180)
  list(xmin = cx - half_lon, xmax = cx + half_lon,
       ymin = cy - half_side_lat, ymax = cy + half_side_lat)
})
names(zoom_bboxes) <- names(raw_bboxes)

version_layers <- list(
  ggplot2::geom_sf(data = graph_seg, color = scales::alpha("blue", 0.35), lwd = 0.07),
  ggplot2::geom_sf(data = trident, ggplot2::aes(fill = version), alpha = 0.5, color = NA),
  ggplot2::geom_sf(data = data18,  ggplot2::aes(fill = version), alpha = 0.5, color = NA),
  ggplot2::geom_sf(data = data22b, ggplot2::aes(fill = version), alpha = 0.5, color = NA),
  ggplot2::scale_fill_manual(name = "Version:", values = version_palette))

g_main <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = land_states, fill = "grey80", color = "white", lwd = 0.2) +
  ggplot2::geom_sf(data = sf::st_cast(sf::st_geometry(study_area), "MULTILINESTRING"),
                   color = "blue", lwd = 0.05) +
  ggplot2::geom_sf(data = graph_seg, color = "blue", lwd = 0.007) +
  ggplot2::geom_sf(data = final_leases_labelled, fill = version_palette[["2021-Final"]],
                   color = NA, alpha = 0.5) +
  ggplot2::geom_sf_text(data = final_leases_labelled,
    ggplot2::aes(label = gsub("_", " ", lease_area)), nudge_x = -0.3, hjust = 1.2, size = 3) +
  ggplot2::geom_sf(data = ports_all, color = "black", size = 0.9) +
  ggrepel::geom_text_repel(data = ports_all,
    ggplot2::aes(label = gsub("_", " ", port_name), geometry = geometry),
    stat = "sf_coordinates", nudge_x = 0.2, direction = "y", hjust = 0,
    segment.color = NA, size = 3, bg.color = scales::alpha("white", 0.6), bg.r = 0.1) +
  ggplot2::coord_sf(xlim = panel_a_xlim, ylim = panel_a_ylim, crs = sf::st_crs(4326)) +
  ggplot2::theme_bw() + base_theme

build_inset <- function(bbox, title) {
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = land_states, fill = "grey80", color = "white", lwd = 0.2) +
    version_layers +
    ggplot2::annotate("text", x = bbox$xmax, y = bbox$ymax, label = title,
                      hjust = 1.1, vjust = 2, size = 3.5, fontface = "bold") +
    ggplot2::coord_sf(xlim = c(bbox$xmin, bbox$xmax), ylim = c(bbox$ymin, bbox$ymax),
                      crs = sf::st_crs(4326), expand = FALSE) +
    ggplot2::theme_bw() + base_theme +
    ggplot2::theme(plot.background = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      axis.text.y = ggplot2::element_text(angle = 0, hjust = 1), legend.position = "none") +
    ggplot2::scale_fill_manual(name = "Version", values = version_palette, guide = "none")
}
g_humboldt <- build_inset(zoom_bboxes$humboldt, "Humboldt")
g_morro    <- build_inset(zoom_bboxes$morrobay, "Morro Bay")

# Shared "Version" legend (keys on right of right-justified labels).
version_legend <- cowplot::get_legend(
  ggplot2::ggplot(lease_versions) +
    ggplot2::geom_sf(ggplot2::aes(fill = version), color = NA) +
    ggplot2::scale_fill_manual(name = "Version", values = version_palette,
      guide = ggplot2::guide_legend(title.position = "top", title.hjust = 1,
        label.position = "left", label.hjust = 1)) +
    ggplot2::theme_void() +
    ggplot2::theme(legend.position = "right", legend.direction = "vertical",
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.key.size = ggplot2::unit(0.35, "cm")))

lease_fig <- g_main +
  patchwork::inset_element(g_humboldt, left = 0.52, right = 0.99,
    bottom = 0.63, top = 0.99, on_top = TRUE, align_to = "panel") +
  patchwork::inset_element(g_morro, left = 0.52, right = 0.99,
    bottom = 0.27, top = 0.63, on_top = TRUE, align_to = "panel") +
  patchwork::inset_element(cowplot::ggdraw(version_legend), left = 0.38, right = 0.53,
    bottom = 0.82, top = 0.99, on_top = TRUE, align_to = "panel")
save_png(lease_fig, "figS-lease_area_adjustments.png", 7, 7)

message("\nDone. Figures written to: ", fig_dir)
