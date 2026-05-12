# Scratch iteration script for figS-lease_area_adjustments.png
#
# Standalone — bypasses the targets pipeline. Heavy inputs (DISPLACE graph
# segments, harbours, lease-area shapefile) are cached in data/cache/ so
# re-running after a tweak only re-renders the ggplot.
#
# Run from RStudio:  source("r/scratch_lease_area_adjustments.R")
# Force re-cache:    .lease_fig_force_recache <- TRUE; source(...)
#
# Iteration happens in this file — the canonical function in
# r/functions_paper.R is left alone until we're happy with the layout.

library(here)
library(ggplot2)
suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(cowplot)
  library(patchwork)
})

cache_path <- here::here("data", "cache", "lease_area_adjustments_inputs.rds")
force_recache <- isTRUE(get0(".lease_fig_force_recache", ifnotfound = FALSE))

if (!file.exists(cache_path) || force_recache) {
  message("Building lease-area figure input cache...")
  gd <- readRDS(here::here(
    "data",
    "pipeline_objects",
    "general_directories.rds"
  ))
  gd$main.path.param.gis <- here::here("data", "displace_raw_inputs")
  harbors_oi <- readRDS(here::here(
    "data",
    "pipeline_objects",
    "generate_harbors_oi.rds"
  ))

  inputs <- list(
    lease_area_versions_file = here::here(
      "data",
      "lease_areas",
      "lease_area_versions.shp"
    ),
    general_directories_updated = gd,
    generate_harbors_oi = harbors_oi
  )
  saveRDS(inputs, cache_path)
  message("Wrote ", cache_path)
} else {
  message("Loading cached inputs from ", cache_path)
  inputs <- readRDS(cache_path)
}

# ---------------------------------------------------------------------------
# Figure (iterating layout here — once stable, port back to functions_paper.R)
# ---------------------------------------------------------------------------
build_lease_area_adjustments_figure <- function(
  lease_area_versions_file,
  general_directories_updated,
  generate_harbors_oi
) {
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

  # DISPLACE graph segments
  general <- general_directories_updated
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

  base_theme <- theme(
    axis.text = element_text(size = 7),
    axis.title = element_blank(),
    axis.text.y = element_text(angle = 90, hjust = 0.5),
    legend.text = element_text(size = 8),
    legend.title = element_text(size = 9),
    strip.text = element_text(size = 9),
    plot.title = element_text(size = 10, face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    legend.key = element_rect(fill = NA, color = NA),
    legend.background = element_rect(fill = scales::alpha("blue", 0))
  )

  okabe <- paletteer::paletteer_d("colorblindr::OkabeIto")
  version_palette <- c(
    "2016-Trident" = okabe[[3]],
    "2018" = okabe[[7]],
    "2021-Final" = okabe[[1]]
  )

  version_layers <- list(
    geom_sf(
      data = segments_sf,
      color = scales::alpha("blue", 0.35),
      lwd = 0.07
    ),
    geom_sf(data = trident, aes(fill = version), alpha = 0.5, color = NA),
    geom_sf(data = data18, aes(fill = version), alpha = 0.5, color = NA),
    geom_sf(data = data22b, aes(fill = version), alpha = 0.5, color = NA),
    scale_fill_manual(name = "Version:", values = version_palette)
  )

  # Panel A extent: tight to graph mesh on the west, tight to coast on the east
  segments_bbox <- sf::st_bbox(segments_sf)
  california <- map_data("state", region = c("california"))
  california_bbox <- sf::st_bbox(sf::st_as_sf(
    california,
    coords = c("long", "lat"),
    crs = 4326
  ))
  panel_a_xlim <- c(
    as.numeric(segments_bbox["xmin"]) - 1.0,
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

  # Build identical-shape, identical-scale bboxes for the two zoom insets.
  #
  # Pattern: union all three versions per area, get each area's bbox, then
  # build a window of identical SIZE-ON-EARTH (degrees-latitude is uniform;
  # we use it as the unit and convert to a longitude span via cos(lat) so the
  # rendered map is visually SQUARE under coord_sf(crs = 4326)). Same span on
  # both areas → same scale; the cos(lat) correction keeps shapes undistorted.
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
  # Required half-span in LATITUDE-degree units (one shared value so both
  # insets are at the same scale).
  lat_spans <- vapply(raw_bboxes, function(b) b$ymax - b$ymin, numeric(1))
  lon_spans <- vapply(raw_bboxes, function(b) (b$xmax - b$xmin), numeric(1))
  # Convert lon span at each area's latitude into "latitude-equivalent"
  # degrees so we can compare apples-to-apples.
  centers_lat <- vapply(
    raw_bboxes,
    function(b) (b$ymin + b$ymax) / 2,
    numeric(1)
  )
  lon_in_lat_units <- lon_spans * cos(centers_lat * pi / 180)
  half_side_lat <- max(c(lat_spans, lon_in_lat_units)) * 0.6 # 1.2 / 2

  zoom_bboxes <- lapply(seq_along(raw_bboxes), function(i) {
    b <- raw_bboxes[[i]]
    cx <- (b$xmin + b$xmax) / 2
    cy <- centers_lat[i]
    # Convert latitude half-span into a longitude half-span at this latitude
    # so the resulting window renders as a square under coord_sf(crs=4326).
    half_lon <- half_side_lat / cos(cy * pi / 180)
    list(
      xmin = cx - half_lon,
      xmax = cx + half_lon,
      ymin = cy - half_side_lat,
      ymax = cy + half_side_lat
    )
  })
  names(zoom_bboxes) <- names(raw_bboxes)

  g_main <- ggplot() +
    geom_sf(
      data = land,
      fill = "grey80",
      color = "white",
      lwd = 0.2,
      inherit.aes = FALSE
    ) +
    geom_sf(data = segments_sf, color = "blue", lwd = 0.005) +
    geom_sf(
      data = final_leases_labelled,
      fill = "grey",
      color = "blue",
      alpha = 0.9,
      lwd = 0.1
    ) +
    geom_sf_text(
      data = final_leases_labelled,
      mapping = aes(label = gsub("_", " ", lease_area)),
      nudge_x = -0.3,
      hjust = 1.2,
      size = 3
    ) +
    geom_sf(data = ports_sf, color = "black", size = 0.9) +
    ggrepel::geom_text_repel(
      data = ports_sf,
      mapping = aes(label = gsub("_", " ", port_name), geometry = geometry),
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
      size = 3,
      bg.color = scales::alpha("white", 0.6),
      bg.r = 0.1
    ) +
    coord_sf(xlim = panel_a_xlim, ylim = panel_a_ylim, crs = sf::st_crs(4326)) +
    theme_bw() +
    base_theme

  n_inset_ticks <- 3 # same on both axes, both insets
  build_inset <- function(bbox, title, show_legend) {
    x_breaks <- pretty(c(bbox$xmin, bbox$xmax), n = n_inset_ticks)
    y_breaks <- pretty(c(bbox$ymin, bbox$ymax), n = n_inset_ticks)
    p <- ggplot() +
      geom_sf(
        data = land,
        fill = "grey80",
        color = "white",
        lwd = 0.2,
        inherit.aes = FALSE
      ) +
      version_layers +
      annotate(
        "text",
        x = bbox$xmax,
        y = bbox$ymax,
        label = title,
        hjust = 1.1,
        vjust = 2,
        size = 3.5,
        fontface = "bold"
      ) +
      scale_x_continuous(breaks = x_breaks) +
      scale_y_continuous(breaks = y_breaks) +
      coord_sf(
        xlim = c(bbox$xmin, bbox$xmax),
        ylim = c(bbox$ymin, bbox$ymax),
        crs = sf::st_crs(4326),
        expand = FALSE
      ) +
      theme_bw() +
      base_theme +
      theme(
        plot.title = element_blank(),
        plot.background = element_blank(),
        panel.background = element_rect(fill = "white", color = NA),
        axis.text.y = element_text(angle = 0, hjust = 1)
      )
    p +
      scale_fill_manual(
        name = "Version",
        values = version_palette,
        guide = "none"
      ) +
      theme(legend.position = "none")
  }

  g_humboldt <- build_inset(zoom_bboxes$humboldt, "Humboldt", FALSE)
  g_morro <- build_inset(zoom_bboxes$morrobay, "Morro Bay", FALSE)

  # Shared legend: vertical, transparent, keys on the RIGHT of right-justified
  # text. Achieved via guide_legend(label.position = "left").
  shared_legend_grob <- cowplot::get_legend(
    ggplot() +
      geom_sf(data = trident, aes(fill = version), color = NA) +
      geom_sf(data = data18, aes(fill = version), color = NA) +
      geom_sf(data = data22b, aes(fill = version), color = NA) +
      scale_fill_manual(
        name = "Version",
        values = version_palette,
        guide = guide_legend(
          title.position = "top",
          title.hjust = 1,
          label.position = "left",
          label.hjust = 1
        )
      ) +
      theme_void() +
      theme(
        legend.position = "right",
        legend.direction = "vertical",
        legend.title = element_text(size = 9),
        legend.text = element_text(size = 8),
        legend.key.size = unit(0.35, "cm"),
        legend.background = element_rect(fill = NA, color = NA),
        legend.box.background = element_rect(fill = NA, color = NA),
        legend.key = element_rect(fill = NA, color = NA),
        plot.background = element_rect(fill = NA, color = NA),
        panel.background = element_rect(fill = NA, color = NA)
      )
  )

  # Wrap the legend grob in a ggdraw whose plot.background is explicitly
  # transparent — otherwise patchwork::inset_element draws a white card
  # behind it.
  shared_legend <- cowplot::ggdraw(shared_legend_grob) +
    theme(
      plot.background = element_rect(fill = NA, color = NA),
      panel.background = element_rect(fill = NA, color = NA)
    )

  # Compose: B/C placed as insets over California's land area (right side of
  # panel A). Coordinates are in [0,1] of the full canvas.
  # Coordinates are fractions [0,1] of PANEL A's plotting area.
  inset_w <- 0.47
  inset_h <- 0.36
  right_pad <- -0.01
  top_pad <- 0.01
  v_gap <- 0
  legend_w <- 0.15

  hum_right <- 1 - right_pad
  hum_top <- 1 - top_pad
  hum_left <- hum_right - inset_w
  hum_bottom <- hum_top - inset_h

  morro_right <- hum_right
  morro_left <- hum_left
  morro_top <- hum_bottom - v_gap
  morro_bottom <- morro_top - inset_h

  # Legend tight to the LEFT edge of the Humboldt inset, top aligned with
  # the Humboldt panel's top edge.
  legend_h <- 0.2
  legend_right <- hum_left + 0.07
  legend_left <- legend_right - legend_w
  legend_top <- hum_top + 0.03
  legend_bottom <- legend_top - legend_h

  g_main +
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
}

fig <- build_lease_area_adjustments_figure(
  lease_area_versions_file = inputs$lease_area_versions_file,
  general_directories_updated = inputs$general_directories_updated,
  generate_harbors_oi = inputs$generate_harbors_oi
)

out_path <- here::here("figures", "figS-lease_area_adjustments.png")
ggsave(out_path, fig, width = 7, height = 7, dpi = 200, bg = "white")
message("Wrote ", out_path)

invisible(fig)
