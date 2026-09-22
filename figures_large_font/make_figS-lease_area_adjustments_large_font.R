# make_figS-lease_area_adjustments_large_font.R
# ---------------------------------------------------------------------------
# Re-draws figures/figS-lease_area_adjustments.png with larger type, without
# touching the published figure or the targets pipeline.
#
# The plotting code is a copy of generate_lease_area_adjustments_figure()
# (r/functions_paper.R L8551-8946); the ONLY changes are the font sizes,
# which are collected in the `fs` list below. Inputs are read from the same
# local data files the 02_paper pipeline points that function at.
#
# Run:  Rscript figures_large_font/make_figS-lease_area_adjustments_large_font.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(ggplot2)
  library(cowplot)
  library(scales)
  library(ggrepel)
  library(patchwork)
  library(paletteer)
  library(rnaturalearth)
  library(here)
})

sf::sf_use_s2(FALSE)

# ---- Font sizes -----------------------------------------------------------
# Original sizes from functions_paper.R are shown in the comments.
fs <- list(
  axis_text = 11, # was 7   (pt)
  legend_text = 13, # was 8   (pt)
  legend_title = 14, # was 9   (pt)
  strip_text = 13, # was 9   (pt)
  plot_title = 15, # was 10  (pt)
  lease_label = 4.4, # was 3   (geom size units)
  port_label = 4.2, # was 3   (geom size units)
  inset_title = 5.2, # was 3.5 (geom size units)
  legend_key_cm = 0.55 # was 0.35 cm
)

# Extra west margin on panel A (degrees). The paper version uses 1.0; the
# larger lease-area labels need more room or they run off the panel.
panel_a_west_margin <- 1.9

out_dir <- here::here("figures_large_font")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- Inputs (same paths as targets_R/_targets_02_paper.R) -----------------
lease_area_versions_file <- here::here(
  "data",
  "repo_native",
  "lease_areas",
  "lease_area_versions.shp"
)
general_directories <- readRDS(here::here(
  "data",
  "from_analysis",
  "pipeline_objects",
  "general_directories.rds"
))
general_directories$main.path.param.gis <- here::here(
  "data",
  "from_analysis",
  "displace_raw_inputs"
)
generate_harbors_oi <- readRDS(here::here(
  "data",
  "from_analysis",
  "pipeline_objects",
  "generate_harbors_oi.rds"
))
dis_graph_area_sf <- readRDS(here::here(
  "data",
  "from_analysis",
  "pipeline_objects",
  "dis_grap_shp.rds"
))$dis_graph_area_sf

# ===========================================================================
# Body of generate_lease_area_adjustments_figure(), fonts driven by `fs`
# ===========================================================================
message("Reading layers ...")

land <- rnaturalearth::ne_states(
  country = c("United States of America", "Mexico"),
  returnclass = "sf"
)

lease_versions <- sf::st_read(lease_area_versions_file, quiet = TRUE) |>
  sf::st_zm() |>
  sf::st_transform(sf::st_crs(land))
trident <- dplyr::filter(lease_versions, version == "2016-Trident")
data18 <- dplyr::filter(lease_versions, version == "2018")
data22b <- dplyr::filter(lease_versions, version == "2021-Final")

# DISPLACE graph segments (same parsing as create_study_area_figure).
general <- general_directories
coord <- unlist(read.table(file.path(
  general$main.path.param.gis,
  "GRAPH",
  "coord2.dat"
)))
graph <- unlist(read.table(file.path(
  general$main.path.param.gis,
  "GRAPH",
  "graph2.dat"
)))
pl <- length(coord) %/% 3
coord <- cbind(
  x = as.numeric(coord[1:pl]),
  y = as.numeric(coord[(pl + 1):(2 * pl)])
)
pl <- length(graph) %/% 3
graph <- cbind(
  x = as.numeric(graph[1:pl]),
  y = as.numeric(graph[(pl + 1):(2 * pl)])
)
segments_sf <- sf::st_sfc(
  mapply(
    function(i, j) sf::st_linestring(rbind(coord[i + 1, ], coord[j + 1, ])),
    graph[, 1],
    graph[, 2],
    SIMPLIFY = FALSE
  ),
  crs = 4326
) |>
  sf::st_zm()

ports_sf <- generate_harbors_oi |>
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)

base_theme <- ggplot2::theme(
  axis.text = ggplot2::element_text(size = fs$axis_text),
  axis.title = ggplot2::element_blank(),
  axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
  legend.text = ggplot2::element_text(size = fs$legend_text),
  legend.title = ggplot2::element_text(size = fs$legend_title),
  strip.text = ggplot2::element_text(size = fs$strip_text),
  plot.title = ggplot2::element_text(size = fs$plot_title, face = "bold"),
  panel.grid.major = ggplot2::element_blank(),
  panel.grid.minor = ggplot2::element_blank(),
  panel.background = ggplot2::element_blank(),
  axis.line = ggplot2::element_line(colour = "black"),
  legend.key = ggplot2::element_rect(fill = NA, color = NA),
  legend.background = ggplot2::element_rect(fill = scales::alpha("blue", 0))
)

okabe <- paletteer::paletteer_d("colorblindr::OkabeIto")
version_palette <- c(
  "2016-Trident" = okabe[[3]],
  "2018" = okabe[[7]],
  "2021-Final" = okabe[[1]]
)

# The blue DISPLACE graph mesh is not drawn (neither here nor in panel A);
# `segments_sf` is kept only for the panel A x-limits below.
version_layers <- list(
  ggplot2::geom_sf(
    data = trident,
    mapping = ggplot2::aes(fill = version),
    alpha = 0.5,
    color = NA
  ),
  ggplot2::geom_sf(
    data = data18,
    mapping = ggplot2::aes(fill = version),
    alpha = 0.5,
    color = NA
  ),
  ggplot2::geom_sf(
    data = data22b,
    mapping = ggplot2::aes(fill = version),
    alpha = 0.5,
    color = NA
  ),
  ggplot2::scale_fill_manual(name = "Version:", values = version_palette)
)

segments_bbox <- sf::st_bbox(segments_sf)
california <- ggplot2::map_data("state", region = c("california"))
california_bbox <- sf::st_bbox(sf::st_as_sf(
  california,
  coords = c("long", "lat"),
  crs = 4326
))
panel_a_xlim <- c(
  as.numeric(segments_bbox["xmin"]) - panel_a_west_margin,
  as.numeric(california_bbox["xmax"])
)
panel_a_ymargin <- 0.4
panel_a_ylim <- c(
  as.numeric(california_bbox["ymin"]) - panel_a_ymargin,
  as.numeric(california_bbox["ymax"]) + panel_a_ymargin
)

final_leases_labelled <- data22b |>
  sf::st_union() |>
  sf::st_cast("POLYGON") |>
  sf::st_sf(geometry = _) |>
  dplyr::mutate(
    lease_area = c("Morro Bay \nlease area", "Humboldt \nlease area")
  )

all_versions <- dplyr::bind_rows(trident, data18, data22b)
hum_union <- sf::st_union(dplyr::filter(
  all_versions,
  sf::st_coordinates(sf::st_centroid(geometry))[, 2] > 38
))
morro_union <- sf::st_union(dplyr::filter(
  all_versions,
  sf::st_coordinates(sf::st_centroid(geometry))[, 2] < 38
))
raw_bboxes <- list(
  humboldt = as.list(sf::st_bbox(hum_union)),
  morrobay = as.list(sf::st_bbox(morro_union))
)
lat_spans <- vapply(raw_bboxes, function(b) b$ymax - b$ymin, numeric(1))
lon_spans <- vapply(raw_bboxes, function(b) b$xmax - b$xmin, numeric(1))
centers_lat <- vapply(raw_bboxes, function(b) (b$ymin + b$ymax) / 2, numeric(1))
lon_in_lat_units <- lon_spans * cos(centers_lat * pi / 180)
half_side_lat <- max(c(lat_spans, lon_in_lat_units)) * 0.6

zoom_bboxes <- lapply(seq_along(raw_bboxes), function(i) {
  b <- raw_bboxes[[i]]
  cx <- (b$xmin + b$xmax) / 2
  cy <- centers_lat[i]
  half_lon <- half_side_lat / cos(cy * pi / 180)
  list(
    xmin = cx - half_lon,
    xmax = cx + half_lon,
    ymin = cy - half_side_lat,
    ymax = cy + half_side_lat
  )
})
names(zoom_bboxes) <- names(raw_bboxes)

message("Drawing panel A ...")
g_main <- ggplot2::ggplot() +
  ggplot2::geom_sf(
    data = land,
    fill = "grey80",
    color = "white",
    lwd = 0.2,
    inherit.aes = FALSE
  ) +
  ggplot2::geom_sf(
    data = final_leases_labelled,
    fill = version_palette[["2021-Final"]],
    color = NA,
    alpha = 0.5,
    lwd = 0
  ) +
  ggplot2::geom_sf_text(
    data = final_leases_labelled,
    mapping = ggplot2::aes(label = gsub("_", " ", lease_area)),
    nudge_x = -0.3,
    hjust = 1.2,
    size = fs$lease_label
  ) +
  ggplot2::geom_sf(data = ports_sf, color = "black", size = 0.9) +
  ggrepel::geom_text_repel(
    data = ports_sf,
    mapping = ggplot2::aes(
      label = gsub("_", " ", port_name),
      geometry = geometry
    ),
    stat = "sf_coordinates",
    nudge_x = 0.2,
    nudge_y = ifelse(ports_sf$port_name == "Crescent_City", -0.1, 0.1),
    direction = "y",
    hjust = 0,
    segment.color = NA,
    box.padding = 0.2,
    point.padding = 0.05,
    force = 1,
    force_pull = 5,
    max.iter = 10000,
    size = fs$port_label,
    bg.color = scales::alpha("white", 0.6),
    bg.r = 0.1
  ) +
  ggplot2::coord_sf(
    xlim = panel_a_xlim,
    ylim = panel_a_ylim,
    crs = sf::st_crs(4326)
  ) +
  ggplot2::theme_bw() +
  base_theme

build_inset <- function(bbox, title) {
  ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = land,
      fill = "grey80",
      color = "white",
      lwd = 0.2,
      inherit.aes = FALSE
    ) +
    version_layers +
    ggplot2::annotate(
      "text",
      x = bbox$xmax,
      y = bbox$ymax,
      label = title,
      hjust = 1.1,
      vjust = 2,
      size = fs$inset_title,
      fontface = "bold"
    ) +
    ggplot2::coord_sf(
      xlim = c(bbox$xmin, bbox$xmax),
      ylim = c(bbox$ymin, bbox$ymax),
      crs = sf::st_crs(4326),
      expand = FALSE
    ) +
    ggplot2::theme_bw() +
    base_theme +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      plot.background = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      # No graticule labels/ticks inside the insets. axis.text.x/y have to be
      # blanked explicitly: base_theme sets axis.text.y, which a blanket
      # axis.text = element_blank() would not override.
      axis.text = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.ticks.length = ggplot2::unit(0, "pt"),
      legend.position = "none"
    ) +
    ggplot2::scale_fill_manual(
      name = "Version",
      values = version_palette,
      guide = "none"
    )
}
message("Drawing insets ...")
g_humboldt <- build_inset(zoom_bboxes$humboldt, "Humboldt")
g_morro <- build_inset(zoom_bboxes$morrobay, "Morro Bay")

shared_legend_grob <- cowplot::get_legend(
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = trident, ggplot2::aes(fill = version), color = NA) +
    ggplot2::geom_sf(data = data18, ggplot2::aes(fill = version), color = NA) +
    ggplot2::geom_sf(data = data22b, ggplot2::aes(fill = version), color = NA) +
    ggplot2::scale_fill_manual(
      name = "Version",
      values = version_palette,
      guide = ggplot2::guide_legend(
        title.position = "top",
        title.hjust = 1,
        label.position = "left",
        label.hjust = 1
      )
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "right",
      legend.direction = "vertical",
      legend.title = ggplot2::element_text(size = fs$legend_title),
      legend.text = ggplot2::element_text(size = fs$legend_text),
      legend.key.size = ggplot2::unit(fs$legend_key_cm, "cm"),
      legend.background = ggplot2::element_rect(fill = NA, color = NA),
      legend.box.background = ggplot2::element_rect(fill = NA, color = NA),
      legend.key = ggplot2::element_rect(fill = NA, color = NA),
      plot.background = ggplot2::element_rect(fill = NA, color = NA),
      panel.background = ggplot2::element_rect(fill = NA, color = NA)
    )
)
shared_legend <- cowplot::ggdraw(shared_legend_grob) +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = NA, color = NA),
    panel.background = ggplot2::element_rect(fill = NA, color = NA)
  )

# Slightly smaller than the paper version: dropping the inset graticule
# labels widens the inset maps, which would otherwise clip the "Morro Bay"
# port label.
inset_w <- 0.44
inset_h <- 0.335
# The inset maps are square, so they sit centred in their (wider) inset_element
# region. Overshooting the panel edge here pushes them flush against panel A's
# right border instead of leaving ~100 px of slack.
right_pad <- -0.045
top_pad <- 0.01
v_gap <- 0
# Wider legend box than the paper version so the larger type is not clipped.
legend_w <- 0.21

hum_right <- 1 - right_pad
hum_top <- 1 - top_pad
hum_left <- hum_right - inset_w
hum_bottom <- hum_top - inset_h

morro_right <- hum_right
morro_left <- hum_left
morro_top <- hum_bottom - v_gap
morro_bottom <- morro_top - inset_h

# Legend beside the insets, as in the paper figure. The band between the port
# labels and the inset frames is only just wide enough for the larger type,
# hence the tighter offset than the paper's hum_left + 0.07.
legend_h <- 0.26
# Anchored in panel fractions rather than off hum_left, so nudging the insets
# right does not drag the legend under them.
legend_right <- 0.650
legend_left <- legend_right - legend_w
legend_top <- hum_top + 0.03
legend_bottom <- legend_top - legend_h

lease_fig <- g_main +
  patchwork::inset_element(
    g_humboldt,
    left = hum_left,
    right = hum_right,
    bottom = hum_bottom,
    top = hum_top,
    on_top = TRUE,
    clip = TRUE,
    align_to = "panel"
  ) +
  patchwork::inset_element(
    g_morro,
    left = morro_left,
    right = morro_right,
    bottom = morro_bottom,
    top = morro_top,
    on_top = TRUE,
    clip = TRUE,
    align_to = "panel"
  ) +
  patchwork::inset_element(
    shared_legend,
    left = legend_left,
    right = legend_right,
    bottom = legend_bottom,
    top = legend_top,
    on_top = TRUE,
    clip = TRUE,
    align_to = "panel"
  )

out_file <- file.path(out_dir, "figS-lease_area_adjustments.png")
message("Writing ", out_file, " ...")
ggplot2::ggsave(
  out_file,
  lease_fig,
  width = 7,
  height = 7,
  dpi = 300,
  bg = "white"
)
message("Done.")
