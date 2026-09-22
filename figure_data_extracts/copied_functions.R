# copied_functions.R
#
# Self-contained copies of the figure-generating functions from
# r/functions_paper.R, copied VERBATIM (line ranges noted below) so this
# folder is independent of the main repo. Nothing in the repo was modified.
#
# These functions are used ONLY by 01_extract_figure_data.R to compute the
# exact objects that the published figures plot, so the extracted CSV/shapefile
# slices match the paper bit-for-bit. 02_plot_from_extracts.R does NOT use this
# file -- it redraws the figures from the extracted data alone.
#
# Source ranges in r/functions_paper.R (at time of copy):
#   generate_vmslike_sf                                    990-1037
#   select_vessels_fishing_in_closures                     2145-2196
#   generate_metier_disagregated_loglike_scenarios_outputs 2332-2464
#   generate_scenario_diff_maps                            2466-3145
#   generate_detail_spatial_diff_with_gradient             3149-3236
#   generate_gradient_fe_plots                             3435-4373
#   generate_change_report_table_disaggregated_boxplot     5978-7136
#   generate_lease_area_adjustments_figure                 8551-8946


# ===== generate_vmslike_sf (functions_paper.R L990-1037) =====

generate_vmslike_sf <- function(
  vmslike_validation_output,
  spatial_grid_path
) {
  # Read grid
  spatial_grid <- suppressMessages(sf::st_read(
    spatial_grid_path,
    quiet = TRUE
  )) |>
    sf::st_zm() |>
    dplyr::mutate(Index = dplyr::row_number())

  grid_crs <- sf::st_crs(spatial_grid)

  # Filter once + make points once + transform once
  pts_sf <- vmslike_validation_output |>
    dplyr::filter(SI_STATE == 1) |>
    dplyr::mutate(tdiff_h = 1) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE) |>
    sf::st_transform(grid_crs)

  # Assign each point to a grid cell (Index) — much cheaper than grid -> points join
  pts_with_index <- sf::st_join(
    pts_sf,
    spatial_grid[, "Index", drop = FALSE],
    join = sf::st_intersects,
    left = FALSE
  )

  # Aggregate effort by simulation + cell
  fe_by_cell <- pts_with_index |>
    sf::st_drop_geometry() |>
    dplyr::group_by(simulation, Index) |>
    dplyr::summarise(fe = sum(tdiff_h, na.rm = TRUE), .groups = "drop")

  # Fill missing simulation-cell combos with 0 and attach geometry
  combined_complete <- fe_by_cell |>
    tidyr::complete(simulation, Index, fill = list(fe = 0)) |>
    dplyr::left_join(
      spatial_grid |>
        dplyr::select(Index, geometry) |>
        dplyr::distinct(),
      by = "Index"
    ) |>
    sf::st_as_sf()

  return(combined_complete)
}

# ===== select_vessels_fishing_in_closures (functions_paper.R L2145-2196) =====

select_vessels_fishing_in_closures <- function(
  vmslike_scenarios_outputs,
  closure_areas_file
) {
  # 1. Bind and filter points (Removed the unused 'fe_displace' variable)
  vms_points <- vmslike_scenarios_outputs |>
    bind_rows() |>
    filter(SI_STATE == 1) |>
    distinct(VE_REF, x, y) |>
    st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

  # 2. Read and prep polygons
  closure_areas_sf <- st_read(closure_areas_file, quiet = TRUE) |>
    mutate(
      lease_area = if_else(
        PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    group_by(lease_area) |>
    summarise(.groups = "drop")

  # 3. Spatial Join instead of Geometric Intersection (Much faster)
  # This joins the polygon attributes to the points that fall inside them
  int <- vms_points |>
    st_join(closure_areas_sf, join = st_intersects) |>
    # Filter only to points that successfully matched with a closure area
    filter(!is.na(lease_area)) |>
    st_drop_geometry() # Drop geometry right after the join to speed up downstream dplyr verbs

  # 4. Extract vessel vectors
  vessels_fishing_in_closures <- int |>
    distinct(VE_REF) |>
    pull(VE_REF)

  vessels_fishing_in_humboldt <- int |>
    filter(lease_area == "Humboldt") |>
    distinct(VE_REF) |>
    pull(VE_REF)

  vessels_fishing_in_morrobay <- int |>
    filter(lease_area == "Morro Bay") |>
    distinct(VE_REF) |>
    pull(VE_REF)

  return(list(
    vessels_fishing_in_closures = vessels_fishing_in_closures,
    vessels_fishing_in_humboldt = vessels_fishing_in_humboldt,
    vessels_fishing_in_morrobay = vessels_fishing_in_morrobay
  ))
}

# ===== generate_metier_disagregated_loglike_scenarios_outputs (functions_paper.R L2332-2464) =====

generate_metier_disagregated_loglike_scenarios_outputs <- function(
  loglike_scenarios_outputs,
  metiers_names,
  names_harbours_file,
  vessels_fishing_in_closures
) {
  names_harbours <- read.table(names_harbours_file, header = TRUE) |>
    rename(idx_node = node, harbour = name)

  loglike <- loglike_scenarios_outputs

  loglike_list <- lapply(names(loglike), function(scenario) {
    # Parse metier and frequency
    parsed_metiers <- loglike[[scenario]] |>
      left_join(names_harbours, by = "idx_node") |>
      mutate(
        lease_vessel = ifelse(
          VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_closures,
          TRUE,
          FALSE
        ),
        which_lease = case_when(
          VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_humboldt ~
            "Humboldt",
          VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_morrobay ~
            "Morro Bay",
          TRUE ~ "None"
        )
      ) |>
      mutate(freq_info = str_extract(freq_metiers, "(?<=_).*")) |> # after first "_"
      mutate(freq_info = ifelse(is.na(freq_info), "", freq_info)) |>

      # --- APPLIED FIX: Removed rowwise() + unnest() ---
      mutate(parsed = freq_info) |>
      tidyr::separate_longer_delim(parsed, delim = "_") |>
      mutate(
        metier_idx = as.numeric(str_extract(parsed, "^[0-9]+")),
        metier_freq = as.numeric(str_extract(parsed, "(?<=:)[0-9.]+"))
      ) |>
      # -------------------------------------------------

      # Fill missing from single-metier trips (e.g. "M(3)")
      mutate(
        metier_idx = ifelse(
          is.na(metier_idx),
          as.numeric(str_extract(freq_metiers, "(?<=M\\()\\d+(?=\\))")),
          metier_idx
        ),
        metier_freq = ifelse(is.na(metier_freq), 1, metier_freq)
      )

    # Identify which combinations need adjustment
    adjust_freq <- loglike[[scenario]] |>
      mutate(nb_metier_trip = str_count(freq_metiers, "_")) |>
      filter(nb_metier_trip > 1) |>
      mutate(freq_adjust = 0.01 / nb_metier_trip) |>
      dplyr::select(
        VE_REF,
        numTrips,
        freq_metiers,
        simulation,
        freq_adjust,
      )

    # Join and adjust
    parsed_metiers_adjusted <- parsed_metiers |>
      left_join(
        adjust_freq,
        by = c("VE_REF", "numTrips", "freq_metiers", "simulation")
      ) |>
      mutate(
        freq_adjust = replace_na(freq_adjust, 0),
        metier_freq = metier_freq + freq_adjust,
        nb_metier_trip = str_count(freq_metiers, "_"),
        scenario = ifelse(scenario == "diffusePopN", "closure", scenario)
      ) |>
      dplyr::select(
        -freq_adjust,
        -freq_info,
        -parsed
      ) |>
      mutate(across(
        c(
          "pop.0",
          "pop.1",
          "pop.2",
          "pop.3",
          "pop.4",
          "pop.5",
          "timeatsea",
          "fuelcons",
          "traveled_dist",
          "revenue",
          "rev_from_av_prices",
          "rev_explicit_from_av_prices",
          "fuelcost",
          "vpuf",
          "gav",
          "gradva",
          "sweptr",
          "revpersweptarea",
          "disc.0",
          "disc.1",
          "disc.2",
          "disc.3",
          "GVA",
          "GVAPerRevenue",
          "LabourSurplus",
          "GrossProfit",
          "NetProfit",
          "NetProfitMargin",
          "GVAPerFTE",
          "RoFTA",
          "BER",
          "CRBER",
          "NetPresentValue"
        ),
        ~ ifelse(.x != 0, .x * metier_freq, .x)
      ))

    parsed_metiers_adjusted |>
      left_join(
        metiers_names |>
          mutate(metier = sub("_[0-9]+$", "", name)),
        by = c("metier_idx" = "idx")
      ) |>
      dplyr::select(-name)
  })

  names(loglike_list) <- names(loglike)

  return(loglike_list)
}

# ===== generate_scenario_diff_maps (functions_paper.R L2466-3145) =====

generate_scenario_diff_maps <- function(
  vmslike_scenario_closure_sf,
  vmslike_scenario_baseline_sf,
  closure_areas_file,
  mask_3rule,
  land_map_file,
  harbors_oi,
  rule_3 = TRUE
) {
  # Average per-simulation fe to a single value per Index, tag scenario
  # avg_over_sims <- function(x, scenario_label) {
  #   x |>
  #     sf::st_drop_geometry() |>
  #     dplyr::group_by(Index) |>
  #     dplyr::summarise(tdiff_h = mean(fe, na.rm = TRUE), .groups = "drop") |>
  #     dplyr::filter(tdiff_h > 0) |>
  #     dplyr::mutate(scenario = scenario_label) |>
  #     dplyr::left_join(
  #       x |> dplyr::select(Index, geometry) |> dplyr::distinct(),
  #       by = "Index"
  #     ) |>
  #     sf::st_as_sf()
  # }

  avg_over_sims <- function(x, scenario_label) {
    geom_lookup <- x[!duplicated(x$Index), c("Index", "geometry")]
    vals <- sf::st_drop_geometry(x) |>
      dplyr::group_by(Index) |>
      dplyr::summarise(tdiff_h = mean(fe, na.rm = TRUE), .groups = "drop") |>
      dplyr::filter(tdiff_h > 0) |>
      dplyr::mutate(
        tdiff_h = tdiff_h / 10,
        scenario = scenario_label
      )
    dplyr::left_join(vals, geom_lookup, by = "Index") |>
      sf::st_as_sf()
  }

  fe_all <- dplyr::bind_rows(
    avg_over_sims(vmslike_scenario_closure_sf, "closure"),
    avg_over_sims(vmslike_scenario_baseline_sf, "baseline")
  ) |>
    dplyr::select(Index, geometry, scenario, tdiff_h)

  # Optional 3-rule masking
  if (isTRUE(rule_3)) {
    if ("Index" %in% names(mask_3rule)) {
      keep_idx <- unique(mask_3rule$Index)
      fe_all <- fe_all |> dplyr::filter(Index %in% keep_idx)
    } else {
      mask_geom <- mask_3rule |> dplyr::pull(geometry)
      fe_all <- fe_all |> dplyr::filter(geometry %in% mask_geom)
    }
  }

  # -----------------------
  # 2) Compute difference (closure - baseline) by Index
  # -----------------------
  geom_lookup <- fe_all |>
    dplyr::select(Index, geometry) |>
    dplyr::distinct()

  vals <- fe_all |>
    sf::st_drop_geometry() |>
    dplyr::group_by(Index, scenario) |>
    dplyr::summarise(tdiff_h = sum(tdiff_h, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(
      names_from = scenario,
      values_from = tdiff_h,
      values_fill = 0
    )

  if (!("baseline" %in% names(vals))) {
    vals$baseline <- 0
  }
  if (!("closure" %in% names(vals))) {
    vals$closure <- 0
  }

  diff_df <- vals |>
    dplyr::mutate(fe_diff = .data$closure - .data$baseline) |>
    dplyr::select(Index, fe_diff)

  diff_sf <- geom_lookup |>
    dplyr::left_join(diff_df, by = "Index") |>
    sf::st_as_sf()

  # Clip to Q1/Q99 for display (use same cap everywhere)
  q <- stats::quantile(diff_sf$fe_diff, probs = c(0.01, 0.99), na.rm = TRUE)
  diff_sf_q <- diff_sf |>
    dplyr::mutate(fe_diff = pmax(q[[1]], pmin(q[[2]], .data$fe_diff)))

  # -----------------------
  # 3) Closure areas + states bbox (full CA extent like your original)
  # -----------------------
  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_transform(4326) |>
    sf::st_union()

  states <- ggplot2::map_data("state", region = "california")
  states_bbox <- list(
    xmin = min(states$long, na.rm = TRUE),
    xmax = max(states$long, na.rm = TRUE),
    ymin = min(states$lat, na.rm = TRUE),
    ymax = max(states$lat, na.rm = TRUE)
  )

  # NE 10m Land layer used for the zoomed (panel A) maps
  land_sf <- sf::read_sf(land_map_file) |>
    sf::st_transform(4326)

  # Ports for the zoomed (panel A) maps
  primary_port_names <- c(
    "Crescent_City",
    "Eureka",
    "Fort_Bragg",
    "Bodega_Bay",
    "San_Francisco",
    "Moss_Landing",
    "Monterey",
    "Morro_Bay",
    "Santa_Barbara",
    "Oxnard",
    "Newport_Beach",
    "Oceanside"
  )

  port_offsets <- data.frame(
    port_name = c(
      "Crescent_City",
      "Eureka",
      "Moss_Landing",
      "Monterey",
      "Morro_Bay"
    ),
    lon_adj = c(0.05, 0, 0.03, 0.01, 0.02),
    lat_adj = c(0, 0, 0, 0, 0)
  )

  all_ports <- harbors_oi |>
    dplyr::filter(port_name %in% primary_port_names) |>
    dplyr::left_join(port_offsets, by = "port_name") |>
    dplyr::mutate(
      lon = as.numeric(lon),
      lat = as.numeric(lat),
      lon_adj = ifelse(is.na(lon_adj), 0, lon_adj),
      lat_adj = ifelse(is.na(lat_adj), 0, lat_adj),
      lon = lon + lon_adj,
      lat = lat + lat_adj,
      label = gsub("_", " ", port_name)
    ) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)

  humboldt_custom_labels <- data.frame(
    label = c("Crescent City", "Eureka"),
    label_x_custom = c(-123.87, -123.85),
    label_y_custom = c(41.9, 40.75)
  )

  morro_custom_labels <- data.frame(
    label = c("Moss Landing", "Monterey", "Morro Bay"),
    label_x_custom = c(-121.3, -121.6, -120.95),
    label_y_custom = c(36.75, 36.5, 35.7)
  )

  # -----------------------
  # 4) Lease polygons (for zoom outlines)
  # -----------------------
  leases_raw <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_transform(4326)

  name_candidates <- c(
    "lease",
    "Lease",
    "LEASE",
    "name",
    "Name",
    "NAME",
    "wea",
    "WEA",
    "wea_name",
    "WEA_NAME",
    "area",
    "Area",
    "AREA",
    "lease_area",
    "LEASE_AREA",
    "lease_name",
    "LEASE_NAME",
    "title",
    "Title",
    "TITLE"
  )
  name_col <- intersect(names(leases_raw), name_candidates)[1]

  pick_lease <- function(x, pattern) {
    if (!is.na(name_col) && length(name_col) == 1) {
      out <- x |>
        dplyr::filter(stringr::str_detect(
          stringr::str_to_lower(.data[[name_col]]),
          pattern
        ))
      if (nrow(out) > 0) return(sf::st_union(out))
    }
    sf::st_union(x)
  }

  lease_humboldt <- pick_lease(leases_raw, "humboldt")
  lease_morro <- pick_lease(leases_raw, "morro")

  # Zoomed bboxes (your manual ones)
  bb_m <- c(xmin = -122.5, xmax = -120.7, ymin = 34.555, ymax = 36.855)
  bb_h <- c(xmin = -125.4661629, xmax = -123.5338371, ymin = 39.7, ymax = 42.0)

  # -----------------------
  # 5) Shared legend settings (same as your original style)
  # -----------------------
  mid_raw <- min(abs(q[[1]]), q[[2]]) / 2
  mid_step <- 10^floor(log10(mid_raw))
  mid <- round(mid_raw / mid_step) * mid_step

  shared_scale <- ggplot2::scale_fill_gradient2(
    low = "black",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Δ Average annual\nfishing effort (h) OWF - BAU",
    trans = "identity",
    breaks = c(q[[1]], -mid, 0, mid, q[[2]]),
    labels = c("Q1", as.character(-mid), "0", as.character(mid), "Q99"),
    limits = c(q[[1]], q[[2]]),
    na.value = "transparent",
    guide = ggplot2::guide_colourbar(
      title.position = "left",
      title.vjust = 1,
      label.position = "bottom",
      barwidth = grid::unit(12, "lines"),
      barheight = grid::unit(0.8, "lines"),
      title.theme = ggplot2::element_text(
        size = 9,
        margin = ggplot2::margin(r = 10)
      ),
      frame.colour = "black",
      frame.linewidth = 0.1,
      ticks.colour = "black",
      ticks.linewidth = 0.1
    )
  )

  # -----------------------
  # 6) FULL AREA plot like your original (with distribution inset)
  # -----------------------
  fe_diff_fake <- diff_sf_q |>
    dplyr::transmute(Index, geometry, fe_diff = .data$fe_diff)

  # California polygon from Natural Earth (includes Channel Islands)
  ca_sf <- rnaturalearth::ne_states(
    country = "United States of America",
    returnclass = "sf"
  ) |>
    dplyr::filter(name == "California") |>
    sf::st_transform(4326)

  fe_map_full <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = fe_diff_fake,
      ggplot2::aes(fill = .data$fe_diff),
      color = NA
    ) +
    ggplot2::geom_sf(
      data = ca_sf,
      fill = "grey90",
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      fill = "white",
      color = "blue",
      alpha = 0.1
    ) +
    ggplot2::geom_sf(data = all_ports, color = "black", size = 1.5) +
    ggplot2::geom_sf_text(
      data = all_ports,
      ggplot2::aes(label = label),
      nudge_x = 0.35,
      hjust = 0.1,
      vjust = -0.3,
      bg.color = scales::alpha("white", 0.6),
      bg.r = 0.1,
      size = 2.2
    ) +
    shared_scale +
    ggplot2::coord_sf(
      xlim = c(states_bbox$xmin, states_bbox$xmax),
      ylim = c(states_bbox$ymin, states_bbox$ymax),
      crs = 4326
    ) +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      strip.text = ggplot2::element_text(hjust = 0, vjust = 3),
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.box.margin = ggplot2::margin(b = -30),
      legend.position = "top",
      legend.background = ggplot2::element_rect(
        fill = scales::alpha("white", 0.6),
        color = NA
      ),
      legend.box = "horizontal",
      plot.caption.position = "panel"
    )

  # Distribution inset (same style as your original)
  diff_distribution <- diff_sf |>
    ggplot2::ggplot(ggplot2::aes(x = "", y = .data$fe_diff)) +
    ggplot2::geom_violin(
      fill = "gray80",
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_segment(
      data = data.frame(y = as.numeric(q)),
      ggplot2::aes(x = 0.8, xend = 1.2, y = .data$y, yend = .data$y),
      color = "red",
      linewidth = 0.3
    ) +
    ggplot2::annotate(
      "text",
      x = 1.25,
      y = q[[1]],
      label = "Q1",
      hjust = 1,
      vjust = 4,
      size = 2.5,
      color = "red"
    ) +
    ggplot2::annotate(
      "text",
      x = 1.25,
      y = q[[2]],
      label = "Q99",
      hjust = 0,
      vjust = 4,
      size = 2.5,
      color = "red"
    ) +
    ggplot2::facet_grid(
      . ~ "Full distribution of Δ average annual effort (h)"
    ) +
    ggplot2::coord_flip() +
    ggplot2::labs(y = "", x = NULL) +
    ggplot2::theme_bw(base_size = 8) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
      panel.background = ggplot2::element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.05
      ),
      strip.background = ggplot2::element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.2
      ),
      strip.text = ggplot2::element_text(
        hjust = 0,
        vjust = 1,
        face = "bold",
        size = 6.5
      )
    )

  full_area_plot <- cowplot::ggdraw(fe_map_full) +
    cowplot::draw_plot(
      diff_distribution,
      x = 0.35,
      y = 0.60,
      width = 0.40,
      height = 0.17
    )

  # -----------------------
  # 7) ZOOMED maps (Humboldt + Morro), side-by-side, shared legend at bottom
  # -----------------------
  base_zoom_map <- function(
    title_txt,
    lease_geom,
    bb,
    port_sf = NULL,
    port_labels = NULL
  ) {
    p <- ggplot2::ggplot() +
      ggplot2::geom_sf(
        data = fe_diff_fake,
        ggplot2::aes(fill = .data$fe_diff),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = land_sf,
        fill = "grey90",
        color = "black",
        linewidth = 0.15
      ) +
      ggplot2::geom_sf(
        data = lease_geom,
        fill = NA,
        color = "blue",
        linewidth = 0.5
      )

    if (!is.null(port_sf)) {
      bb_box <- sf::st_bbox(
        c(
          xmin = bb[["xmin"]],
          xmax = bb[["xmax"]],
          ymin = bb[["ymin"]],
          ymax = bb[["ymax"]]
        ),
        crs = 4326
      ) |>
        sf::st_as_sfc()
      ports_in_bb <- port_sf[
        sf::st_intersects(port_sf, bb_box, sparse = FALSE),
      ]

      if (nrow(ports_in_bb) > 0) {
        port_coords <- sf::st_coordinates(ports_in_bb) |>
          as.data.frame() |>
          dplyr::mutate(label = ports_in_bb$label) |>
          dplyr::arrange(dplyr::desc(Y))

        if (!is.null(port_labels)) {
          y_pad <- (bb[["ymax"]] - bb[["ymin"]]) * 0.08
          port_coords <- port_coords |>
            dplyr::left_join(port_labels, by = "label") |>
            dplyr::mutate(
              label_x = ifelse(
                !is.na(label_x_custom),
                label_x_custom,
                bb[["xmax"]] - 0.05
              ),
              label_y = ifelse(
                !is.na(label_y_custom),
                label_y_custom,
                seq(
                  bb[["ymax"]] - y_pad,
                  bb[["ymin"]] + y_pad,
                  length.out = nrow(port_coords)
                )
              )
            )
        } else {
          n <- nrow(port_coords)
          y_pad <- (bb[["ymax"]] - bb[["ymin"]]) * 0.08
          port_coords$label_x <- bb[["xmax"]] - 0.05
          port_coords$label_y <- seq(
            bb[["ymax"]] - y_pad,
            bb[["ymin"]] + y_pad,
            length.out = n
          )
        }

        p <- p +
          ggplot2::geom_sf(
            data = ports_in_bb,
            shape = 21,
            fill = "white",
            color = "black",
            size = 2,
            stroke = 0.8
          ) +
          ggrepel::geom_text_repel(
            data = port_coords,
            ggplot2::aes(
              x = X,
              y = Y,
              label = label
            ),
            nudge_x = port_coords$label_x - port_coords$X,
            nudge_y = port_coords$label_y - port_coords$Y,
            size = 4.2,
            segment.size = 0.3,
            segment.color = "black",
            min.segment.length = 0,
            box.padding = 0.4,
            point.padding = 0.3,
            force = 0,
            force_pull = 0,
            max.overlaps = Inf,
            seed = 1
          )
      }
    }

    p +
      ggplot2::coord_sf(
        xlim = c(bb[["xmin"]], bb[["xmax"]]),
        ylim = c(bb[["ymin"]], bb[["ymax"]]),
        expand = FALSE,
        crs = 4326
      ) +
      shared_scale +
      ggplot2::labs(title = title_txt) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(),
        panel.grid = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(size = 14, hjust = 0.15),
        plot.margin = ggplot2::margin(1, 0, 0, 0),
        legend.position = "bottom",
        legend.justification = "center",
        legend.box.just = "center"
      )
  }

  p_h <- base_zoom_map(
    "Humboldt",
    lease_humboldt,
    bb_h,
    all_ports,
    humboldt_custom_labels
  )
  p_m <- base_zoom_map(
    "Morro Bay",
    lease_morro,
    bb_m,
    all_ports,
    morro_custom_labels
  )

  p_leg <- p_h +
    ggplot2::guides(
      fill = ggplot2::guide_colourbar(
        title.position = "left",
        title.vjust = 1,
        label.position = "bottom",
        barwidth = grid::unit(16, "lines"),
        barheight = grid::unit(0.8, "lines"),
        title.theme = ggplot2::element_text(
          size = 11,
          margin = ggplot2::margin(r = 10)
        ),
        label.theme = ggplot2::element_text(size = 10),
        frame.colour = "black",
        frame.linewidth = 0.1,
        ticks.colour = "black",
        ticks.linewidth = 0.1
      )
    ) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.justification = "center",
      legend.box.just = "center",
      legend.direction = "horizontal"
    )
  shared_legend <- cowplot::get_legend(p_leg)

  p_h_noleg <- p_h +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(0, -8, 0, 0)
    )
  p_m_noleg <- p_m +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(0, 0, 0, -8)
    )

  maps_row <- cowplot::plot_grid(
    p_h_noleg,
    p_m_noleg,
    nrow = 1,
    align = "hv",
    axis = "tb",
    rel_widths = c(1, 1)
  )

  shared_legend_spaced <- cowplot::ggdraw(shared_legend) +
    cowplot::draw_plot(shared_legend, x = 0, y = 0, width = 1, height = 1) +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 0, r = 0, b = 6, l = 0))

  combined <- cowplot::plot_grid(
    maps_row,
    shared_legend_spaced,
    ncol = 1,
    rel_heights = c(1, 0.18)
  )

  bb_h_extended <- c(
    xmin = bb_h[["xmin"]],
    xmax = -123.0,
    ymin = bb_h[["ymin"]],
    ymax = bb_h[["ymax"]]
  )

  humboldt_custom_labels_extended <- humboldt_custom_labels
  humboldt_custom_labels_extended$label_x_custom <-
    humboldt_custom_labels_extended$label_x_custom + 0.35

  p_h_extended <- base_zoom_map(
    "Humboldt",
    lease_humboldt,
    bb_h_extended,
    all_ports,
    humboldt_custom_labels_extended
  ) +
    ggplot2::labs(title = NULL) +
    ggplot2::theme(
      legend.position = "none",
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(0, -8, 0, 0)
    )

  humboldt_legend <- cowplot::get_legend(
    p_h +
      ggplot2::guides(
        fill = ggplot2::guide_colourbar(
          title.position = "top",
          title.hjust = 0.5,
          label.position = "bottom",
          barwidth = grid::unit(10, "lines"),
          barheight = grid::unit(0.8, "lines"),
          title.theme = ggplot2::element_text(
            size = 11,
            margin = ggplot2::margin(b = 4)
          ),
          label.theme = ggplot2::element_text(size = 10),
          frame.colour = "black",
          frame.linewidth = 0.1,
          ticks.colour = "black",
          ticks.linewidth = 0.1
        )
      ) +
      ggplot2::theme(
        legend.position = "bottom",
        legend.justification = "center",
        legend.box.just = "center",
        legend.direction = "horizontal"
      )
  )

  humboldt_legend_spaced <- cowplot::ggdraw(humboldt_legend) +
    cowplot::draw_plot(humboldt_legend, x = 0, y = 0, width = 1, height = 1) +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 0, r = 0, b = 6, l = 0))

  humboldt_only <- cowplot::plot_grid(
    p_h_extended,
    humboldt_legend_spaced,
    ncol = 1,
    rel_heights = c(1, 0.18)
  ) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )

  return(list(
    detail_spatial_diff_figure = combined,
    humboldt_spatial_diff_figure = humboldt_only,
    full_spatial_diff_figure = full_area_plot,
    q1 = unname(q[[1]]),
    q99 = unname(q[[2]])
  ))
}

# ===== generate_detail_spatial_diff_with_gradient (functions_paper.R L3149-3236) =====

generate_detail_spatial_diff_with_gradient <- function(
  scenario_diff_maps,
  gradient_fe_plots
) {
  left_col <- scenario_diff_maps$detail_spatial_diff_figure

  restyle_panel_b <- function(p) {
    x_max <- 30
    clean_breaks <- seq(0, x_max, 5)

    p$scales$scales <- p$scales$scales[
      vapply(
        p$scales$scales,
        function(s) !any(c("x", "xmin", "xmax") %in% s$aesthetics),
        logical(1)
      )
    ]

    p +
      ggplot2::scale_x_continuous(
        breaks = clean_breaks,
        labels = clean_breaks,
        expand = c(0, 0),
        limits = c(0, x_max)
      ) +
      ggplot2::theme(
        axis.title.y = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )
  }

  response_legend <- cowplot::get_legend(
    restyle_panel_b(gradient_fe_plots$response_humboldt) +
      ggplot2::theme(
        legend.position = "bottom",
        legend.justification = "center",
        legend.direction = "horizontal"
      )
  )

  shared_y_label <- cowplot::ggdraw() +
    cowplot::draw_label(
      "Fishing effort (proportion of reference level)",
      angle = 90,
      size = 10
    )

  p_humboldt <- restyle_panel_b(gradient_fe_plots$response_humboldt)
  p_morrobay <- restyle_panel_b(gradient_fe_plots$response_morrobay)

  plots_col <- cowplot::plot_grid(
    p_humboldt,
    p_morrobay,
    ncol = 1,
    align = "v"
  )

  right_plots <- cowplot::plot_grid(
    shared_y_label,
    plots_col,
    ncol = 2,
    rel_widths = c(0.08, 1)
  )

  left_col_padded <- left_col +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 15, r = 5, b = 5, l = 5))

  right_col <- cowplot::plot_grid(
    right_plots,
    response_legend,
    ncol = 1,
    rel_heights = c(1, 0.06)
  )

  cowplot::plot_grid(
    left_col_padded,
    right_col,
    labels = c("A", "B"),
    label_size = 12,
    label_x = 0,
    label_y = 1,
    hjust = -0.1,
    vjust = 1.2,
    ncol = 2,
    rel_widths = c(0.7, 0.3)
  )
}

# ===== generate_gradient_fe_plots (functions_paper.R L3435-4373) =====

generate_gradient_fe_plots <- function(
  vmslike_scenario_baseline_sf,
  vmslike_scenario_closure_sf,
  closure_areas_file,
  land_map_file,
  distance_max = 50,
  distance_plot_max = 30,
  buffer_size = 1
) {
  # Average per-simulation fe to a single value per Index
  # avg_over_sims <- function(x) {
  #   x |>
  #     sf::st_drop_geometry() |>
  #     dplyr::group_by(Index) |>
  #     dplyr::summarise(tdiff_h = mean(fe, na.rm = TRUE), .groups = "drop") |>
  #     dplyr::filter(tdiff_h > 0) |>
  #     dplyr::left_join(
  #       x |> dplyr::select(Index, geometry) |> dplyr::distinct(),
  #       by = "Index"
  #     ) |>
  #     sf::st_as_sf()
  # }

  avg_over_sims <- function(x) {
    geom_lookup <- x[!duplicated(x$Index), c("Index", "geometry")]
    vals <- sf::st_drop_geometry(x) |>
      dplyr::group_by(Index) |>
      dplyr::summarise(tdiff_h = mean(fe, na.rm = TRUE), .groups = "drop") |>
      dplyr::filter(tdiff_h > 0)
    dplyr::left_join(vals, geom_lookup, by = "Index") |>
      sf::st_as_sf()
  }
  # ---- Internal helper: make_polygon_buffers ----
  make_polygon_buffers <- function(
    x,
    distances_km,
    land_map,
    dissolve = TRUE,
    rings = TRUE,
    keep_original = TRUE,
    include_original_polygon = TRUE
  ) {
    stopifnot(inherits(x, "sf"))
    if (length(distances_km) < 1) {
      stop("distances_km must have length >= 1")
    }
    if (!"lease_area" %in% names(x)) {
      stop("x must contain a 'lease_area' column.")
    }

    x <- x |>
      sf::st_make_valid() |>
      dplyr::filter(sf::st_is(.data$geometry, c("POLYGON", "MULTIPOLYGON")))

    if (nrow(x) == 0) {
      stop("No polygon geometries found in x.")
    }

    crs_in <- sf::st_crs(x)
    if (is.na(crs_in)) {
      stop("x has no CRS; please set it with st_set_crs().")
    }

    x_m <- if (sf::st_is_longlat(x)) {
      cen <- sf::st_coordinates(sf::st_centroid(sf::st_union(x)))[1, ]
      zone <- floor((cen[1] + 180) / 6) + 1
      epsg <- if (cen[2] >= 0) 32600 + zone else 32700 + zone
      sf::st_transform(x, epsg)
    } else {
      x
    }

    d_km <- sort(unique(as.numeric(distances_km)))
    d_km <- d_km[d_km > 0]

    if (length(d_km) == 0) {
      stop("distances_km must contain at least one positive value")
    }

    d_m <- d_km * 1000

    out_list <- lapply(split(x_m, x_m$lease_area), function(xi) {
      la <- unique(xi$lease_area)
      base <- if (isTRUE(dissolve)) sf::st_union(xi) else sf::st_geometry(xi)
      original_geom <- sf::st_union(xi)

      buf_list <- lapply(seq_along(d_m), function(i) {
        g <- sf::st_buffer(base, dist = d_m[i])
        sf::st_sf(
          lease_area = la,
          distance_km = d_km[i],
          geometry = g
        )
      })

      if (isTRUE(rings)) {
        ring_list <- vector(
          "list",
          length(buf_list) + as.integer(include_original_polygon)
        )

        idx_offset <- 0

        if (isTRUE(include_original_polygon)) {
          ring_list[[1]] <- sf::st_sf(
            lease_area = la,
            distance_km = 0,
            geometry = original_geom
          )
          idx_offset <- 1
        }

        if (isTRUE(keep_original)) {
          ring_list[[1 + idx_offset]] <- sf::st_sf(
            lease_area = la,
            distance_km = d_km[1],
            geometry = sf::st_difference(
              sf::st_union(buf_list[[1]]),
              original_geom
            )
          )
        } else {
          ring_list[[1 + idx_offset]] <- sf::st_sf(
            lease_area = la,
            distance_km = d_km[1],
            geometry = sf::st_geometry(buf_list[[1]])
          )
        }

        if (length(buf_list) > 1) {
          for (i in 2:length(buf_list)) {
            ring_list[[i + idx_offset]] <- sf::st_sf(
              lease_area = la,
              distance_km = d_km[i],
              geometry = sf::st_difference(
                sf::st_union(buf_list[[i]]),
                sf::st_union(buf_list[[i - 1]])
              )
            )
          }
        }

        dplyr::bind_rows(ring_list) |>
          sf::st_make_valid()
      } else {
        if (isTRUE(include_original_polygon)) {
          orig_sf <- sf::st_sf(
            lease_area = la,
            distance_km = 0,
            geometry = original_geom
          )
          dplyr::bind_rows(orig_sf, buf_list) |>
            sf::st_make_valid()
        } else {
          dplyr::bind_rows(buf_list) |>
            sf::st_make_valid()
        }
      }
    })

    out <- dplyr::bind_rows(out_list) |>
      sf::st_make_valid()

    land_geom <- if (inherits(land_map, "sf")) {
      sf::st_geometry(land_map)
    } else {
      land_map
    }

    rings_sf <- sf::st_transform(out, crs_in)
    land_geom <- sf::st_transform(land_geom, sf::st_crs(rings_sf))
    land_geom <- sf::st_make_valid(land_geom) |> sf::st_union()

    rings_sf$geometry <- sf::st_make_valid(rings_sf$geometry)
    rings_sf$geometry <- sf::st_difference(rings_sf$geometry, land_geom)
    rings_sf$geometry <- sf::st_collection_extract(
      rings_sf$geometry,
      "POLYGON"
    )

    rings_sf <- rings_sf[!sf::st_is_empty(rings_sf), ]

    return(rings_sf)
  }

  # ---- Internal helper: aggregate_tdiff_to_buffers ----
  aggregate_tdiff_to_buffers <- function(
    fe_data,
    buffers,
    value_col = "tdiff_h",
    out_col = "fe_tdiff_h",
    crs_area = 3310,
    na_as_zero = TRUE
  ) {
    stopifnot(inherits(fe_data, "sf"), inherits(buffers, "sf"))
    if (!value_col %in% names(fe_data)) {
      stop("'", value_col, "' not found in fe_data.")
    }

    fe_data <- fe_data |>
      sf::st_make_valid() |>
      dplyr::filter(sf::st_is(.data$geometry, c("POLYGON", "MULTIPOLYGON")))

    buffers <- buffers |>
      sf::st_make_valid() |>
      dplyr::filter(sf::st_is(.data$geometry, c("POLYGON", "MULTIPOLYGON")))

    if (nrow(fe_data) == 0) {
      stop("fe_data has no polygon geometries.")
    }
    if (nrow(buffers) == 0) {
      stop("buffers has no polygon geometries.")
    }

    if (isTRUE(na_as_zero)) {
      fe_data[[value_col]] <- ifelse(
        is.na(fe_data[[value_col]]),
        0,
        fe_data[[value_col]]
      )
    }

    fe_data <- fe_data |> dplyr::mutate(.cell_id = dplyr::row_number())
    buffers_out <- buffers |> dplyr::mutate(.buf_id = dplyr::row_number())

    fe_p <- sf::st_transform(fe_data, crs_area)
    buffers_p <- sf::st_transform(buffers_out, crs_area)

    cell_area <- sf::st_area(fe_p)
    names(cell_area) <- fe_p$.cell_id

    fe_small <- fe_p |>
      dplyr::select(.cell_id, dplyr::all_of(value_col))
    buffers_small <- buffers_p |> dplyr::select(.buf_id)

    inter <- sf::st_intersection(fe_small, buffers_small)

    if (nrow(inter) == 0) {
      buffers_out[[out_col]] <- 0
      return(buffers_out |> dplyr::select(-.buf_id))
    }

    inter_area <- sf::st_area(inter)
    base_area <- cell_area[as.character(inter$.cell_id)]
    frac <- as.numeric(inter_area / base_area)

    weighted_val <- as.numeric(inter[[value_col]]) * frac

    sums <- inter |>
      sf::st_drop_geometry() |>
      dplyr::mutate(.weighted = weighted_val) |>
      dplyr::group_by(.buf_id) |>
      dplyr::summarise(
        !!out_col := sum(.data$.weighted, na.rm = TRUE),
        .groups = "drop"
      )

    buffers_out <- buffers_out |>
      dplyr::left_join(sums, by = ".buf_id") |>
      dplyr::mutate(
        !!out_col := ifelse(is.na(.data[[out_col]]), 0, .data[[out_col]])
      ) |>
      dplyr::select(-.buf_id)

    buffers_out
  }

  # ---- Internal helpers: finite differences & derivatives ----
  central_finite_diff1 <- function(model, data, h = 1e-7, focal = NULL) {
    ind <- !gratia:::is_numeric_var(data)
    if (all(ind)) {
      stop("Can't compute finite differences for all non-numeric data.")
    }
    data1 <- gratia:::shift_values(
      data,
      h = h / 2,
      i = ind,
      FUN = `+`,
      focal = focal
    )
    data2 <- gratia:::shift_values(
      data,
      h = h / 2,
      i = ind,
      FUN = `-`,
      focal = focal
    )
    x0 <- stats::predict(model, data1, type = "lpmatrix")
    x1 <- stats::predict(model, data2, type = "lpmatrix")
    list(xf = x0, xb = x1)
  }

  finite_difference <- function(fd, order, eps) {
    xf <- fd[["xf"]]
    xb <- fd[["xb"]]
    X <- (xf - xb) / eps
    X
  }

  compute_derivative <- function(
    id,
    lpmatrix,
    betas,
    Vb,
    model,
    data,
    focal = NULL
  ) {
    sm <- gratia:::get_smooths_by_id(model, id)
    sm_var <- gratia:::smooth_variable(sm[[1L]])
    if (!is.null(focal)) {
      sm_var <- sm_var[sm_var == focal]
    }
    by_var <- gratia::by_variable(sm[[1L]])
    fs_var <- NULL
    if (gratia:::is_fs_smooth(sm[[1L]])) {
      fs_var <- sm_var[-1L]
      sm_var <- sm_var[1L]
    }
    sm_lab <- sapply(sm, FUN = gratia::smooth_label)
    want <- unlist(lapply(sm_lab, function(x) {
      grep(x, colnames(lpmatrix), fixed = TRUE)
    }))
    Xi <- lpmatrix * 0
    Xi[, want] <- lpmatrix[, want]
    Xi[is.na(Xi)] <- 0
    d <- drop(Xi %*% betas)
    se <- rowSums(Xi %*% Vb * Xi)^0.5
    deriv <- dplyr::tibble(
      .smooth = rep(sm_lab[[1L]], length(d)),
      {{ sm_var }} := rlang::eval_tidy(
        rlang::parse_expr(sm_var),
        data = data
      ),
      .derivative = d,
      .se = se
    )
    fs_var <- if (is.null(fs_var)) {
      rep(NA_character_, nrow(deriv))
    } else {
      deriv <- tibble::add_column(
        deriv,
        {{ fs_var }} := data[[fs_var]],
        .after = 2L
      )
      rep(fs_var, nrow(deriv))
    }
    deriv <- tibble::add_column(deriv, .fs = fs_var, .after = 2L)
    by_var <- if (by_var == "NA") {
      rep(NA_character_, nrow(deriv))
    } else {
      deriv <- tibble::add_column(
        deriv,
        {{ by_var }} := data[[by_var]],
        .after = 2L
      )
      rep(by_var, nrow(deriv))
    }
    deriv <- tibble::add_column(deriv, .by = by_var, .after = 2L)
    list(deriv = deriv, Xi = Xi)
  }

  # ---- 1. Create buffers around OWF areas ----
  owf_data_full <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        .data$PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(.groups = "drop")

  land_map <- sf::read_sf(land_map_file) |>
    sf::st_transform("ESRI:54024") |>
    sf::st_union()

  distance_list <- seq(0, distance_max, by = buffer_size)

  buffers <- make_polygon_buffers(
    owf_data_full,
    distance_list,
    land_map
  )

  # ---- 2. Calculate fishing effort in buffers ----
  baseline_fe <- avg_over_sims(vmslike_scenario_baseline_sf)
  closure_fe <- avg_over_sims(vmslike_scenario_closure_sf)

  baseline_buffers <- aggregate_tdiff_to_buffers(
    baseline_fe,
    buffers,
    value_col = "tdiff_h",
    out_col = "fe_tdiff_h",
    crs_area = 3310,
    na_as_zero = TRUE
  )
  closure_buffers <- aggregate_tdiff_to_buffers(
    closure_fe,
    buffers,
    value_col = "tdiff_h",
    out_col = "fe_tdiff_h",
    crs_area = 3310,
    na_as_zero = TRUE
  )

  # No fishing is expected inside lease areas,
  # but some effort may be captured within them due to node-to-pixel extraction
  # where pixel edges slightly overlap lease boundaries
  closure_buffers$fe_tdiff_h[closure_buffers$distance_km == 0] <- 0

  fe_buffers <- rbind(
    baseline_buffers |> dplyr::mutate(Period = "Baseline", TimeDiff = 10),
    closure_buffers |> dplyr::mutate(Period = "Closure", TimeDiff = 10)
  )

  area_km2 <- as.numeric(
    sf::st_area(sf::st_transform(fe_buffers, 3310))
  ) /
    1e6

  fe_buffers <- fe_buffers |>
    dplyr::mutate(
      area_km2 = area_km2,
      NormalisedStatistics = .data$fe_tdiff_h / .data$area_km2,
      distance = distance_km
    ) |>
    dplyr::mutate(
      Period = as.factor(Period),
      distance = as.numeric(distance),
      TimeDiff = as.numeric(TimeDiff),
      WeightedDensity = NormalisedStatistics / TimeDiff
    )

  # ---- 3. Fit GAMs per lease area ----
  gamre_combined <- list()
  for (complex_site in unique(fe_buffers$lease_area)) {
    gamre_combined[[complex_site]] <- mgcv::gam(
      NormalisedStatistics ~
        s(distance, by = Period, k = 6) +
        Period +
        offset(log(TimeDiff)),
      family = mgcv::tw,
      data = fe_buffers |>
        dplyr::filter(
          distance <= distance_max,
          lease_area == complex_site
        )
    )
  }

  model_names <- list(
    gamre_humboldt = gamre_combined$Humboldt,
    gamre_morrobay = gamre_combined$`Morro Bay`
  )

  # ---- 4. Compute derivatives ----
  h <- 1e-7
  diff_gear_fitted <- data.frame()

  for (model_name in names(model_names)) {
    model <- model_names[[model_name]]
    Vb <- model$Vp

    new_data_comb_deriv <- tidyr::expand_grid(
      distance = seq(0.00, as.numeric(distance_max), by = 0.01),
      TimeDiff = 1
    )
    new_data_comb <- tidyr::expand_grid(
      distance = seq(0, distance_max, by = 0.01),
      TimeDiff = 1,
      Period = factor(c("Baseline", "Closure"))
    )
    new_data_comb_plus <- tidyr::expand_grid(
      distance = seq(h / 2, distance_max + (h / 2), by = 0.01),
      TimeDiff = 1,
      Period = factor(c("Baseline", "Closure"))
    )
    new_data_comb_minus <- tidyr::expand_grid(
      distance = seq(-h / 2, distance_max - (h / 2), by = 0.01),
      TimeDiff = 1,
      Period = factor(c("Baseline", "Closure"))
    )

    exclude_terms <- c(
      "s(ComplexName,Period)",
      "s(distance,ComplexName):PeriodPost",
      "s(distance,ComplexName):PeriodPre"
    )

    Xp <- stats::predict(
      model,
      newdata = dplyr::filter(new_data_comb, Period == "Closure"),
      type = "lpmatrix",
      exclude = exclude_terms,
      newdata.guaranteed = FALSE
    )
    Xpre <- stats::predict(
      model,
      newdata = dplyr::filter(new_data_comb, Period == "Baseline"),
      type = "lpmatrix",
      exclude = c("Period", exclude_terms),
      newdata.guaranteed = TRUE
    )

    se_diff_link <- sqrt(
      rowSums((Xp %*% Vb) * Xp) +
        rowSums((Xpre %*% Vb) * Xpre) -
        2 * rowSums((Xp %*% Vb) * Xpre)
    )

    pred1 <- stats::predict(
      model,
      new_data_comb_minus,
      type = "lpmatrix",
      exclude = exclude_terms,
      newdata.guaranteed = TRUE
    )
    pred2 <- stats::predict(
      model,
      new_data_comb_plus,
      type = "lpmatrix",
      exclude = exclude_terms,
      newdata.guaranteed = TRUE
    )

    pred1Pre <- pred1[pred1[, 2] == 1, ]
    rownames(pred1Pre) <- NULL
    pred1Post <- pred1[pred1[, 2] == 0, ]
    rownames(pred1Post) <- NULL
    pred2Pre <- pred2[pred2[, 2] == 1, ]
    rownames(pred2Pre) <- NULL
    pred2Post <- pred2[pred2[, 2] == 0, ]
    rownames(pred2Post) <- NULL

    pred_list <- list(
      xf = pred2Post - pred2Pre,
      xb = pred1Post - pred1Pre
    )

    X <- finite_difference(pred_list, order = 1, eps = h)

    comp_deriv <- compute_derivative(
      X,
      model = model,
      id = 1:2,
      betas = stats::coef(model),
      Vb = Vb,
      data = new_data_comb_deriv,
      focal = "distance"
    )

    comp_deriv[[1]] <- gratia:::derivative_simultaneous_int(
      comp_deriv[["deriv"]],
      comp_deriv[["Xi"]],
      level = 0.95,
      Vb = Vb,
      n_sim = 10000,
      ncores = 1
    )

    result <- dplyr::bind_rows(comp_deriv) |>
      dplyr::relocate(
        dplyr::any_of(c(
          ".smooth",
          ".var",
          ".by",
          ".fs",
          ".derivative",
          ".se",
          ".crit",
          ".lower_ci",
          ".upper_ci"
        )),
        .before = 1
      )

    result_sub <- result[[1]] |>
      dplyr::select(1:9) |>
      dplyr::mutate(
        significant = ifelse(.lower_ci * .upper_ci < 0, "No", "Yes"),
        .source = model_name
      )
    class(result_sub) <- c("derivatives", class(result))

    first_distance_no <- result_sub |>
      dplyr::filter(significant == "No") |>
      dplyr::slice(1) |>
      dplyr::pull(distance)
    result_sub <- result_sub |>
      dplyr::mutate(
        HighlightEnd = first_distance_no,
        HighlightStart = 0
      )

    diff_smooths <- gratia::difference_smooths(
      model,
      select = "s(distance)",
      n = 5001
    )
    diff_intercept <- gratia::fixef(model)[1]

    diff_smooths2 <- diff_smooths |>
      dplyr::mutate(
        .diff = .diff + diff_intercept,
        .se1 = se_diff_link,
        .source = as.factor(model_name),
        .derivative = result_sub$.derivative,
        .derivative_se = result_sub$.se,
        .significant = result_sub$significant,
        .highlight_end = result_sub$HighlightEnd,
        .highlight_start = result_sub$HighlightStart,
        .crit = result_sub$.crit
      )

    diff_smooths2 <- diff_smooths2 |>
      dplyr::mutate(
        .baseline = mean(
          dplyr::filter(diff_smooths2, distance >= .highlight_end)$.diff
        ),
        .baseline_lower_ci = mean(
          dplyr::filter(diff_smooths2, distance >= .highlight_end)$.diff -
            1.96 *
              dplyr::filter(
                diff_smooths2,
                distance >= .highlight_end
              )$.se
        ),
        .baseline_upper_ci = mean(
          dplyr::filter(diff_smooths2, distance >= .highlight_end)$.diff +
            1.96 *
              dplyr::filter(
                diff_smooths2,
                distance >= .highlight_end
              )$.se
        ),
        .prop_response = exp(.diff) / exp(.baseline),
        .prop_lower_ci = exp(.diff - 1.96 * .se) / exp(.baseline),
        .prop_upper_ci = exp(.diff + 1.96 * .se) / exp(.baseline)
      )

    diff_gear_fitted <- dplyr::bind_rows(diff_gear_fitted, diff_smooths2)
  }

  # ---- 5. Build highlight data ----
  highlight_data <- diff_gear_fitted |>
    dplyr::arrange(.source, distance) |>
    dplyr::group_by(.source) |>
    dplyr::mutate(
      run_id = cumsum(
        .significant !=
          dplyr::lag(
            .significant,
            default = dplyr::first(.significant)
          )
      )
    ) |>
    dplyr::filter(.significant == "Yes") |>
    dplyr::group_by(.source, run_id) |>
    dplyr::summarise(
      block_start = min(distance),
      block_end = max(distance) + 0.01,
      .groups = "drop_last"
    ) |>
    dplyr::summarise(
      .highlight_start = list(block_start),
      .highlight_end = list(block_end),
      .groups = "drop"
    )

  diff_gear_fitted4 <- diff_gear_fitted |>
    dplyr::mutate(.source2 = .source) |>
    dplyr::mutate(
      .significant = ifelse(
        .significant == "Yes",
        "Significant",
        "Non-significant"
      )
    )

  # ---- 6. Create plots ----
  line_labels <- c("Significant" = "solid", "Non-significant" = "dotted")

  response_plots <- list()
  deriv_plots <- list()

  for (site_name in names(model_names)) {
    df_subset <- diff_gear_fitted4 |>
      dplyr::filter(.source2 == site_name) |>
      dplyr::arrange(distance) |>
      dplyr::mutate(
        segment_id = cumsum(
          .significant !=
            dplyr::lag(
              .significant,
              default = dplyr::first(.significant)
            )
        )
      )

    hl_subset <- highlight_data |>
      dplyr::filter(.source == site_name)

    custom_breaks <- sort(unique(c(
      unlist(hl_subset$.highlight_end),
      seq(0, distance_plot_max, 5)
    )))

    clean_name <- site_name |>
      stringr::str_remove("gamre_") |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace("morrobay", "Morro Bay") |>
      stringr::str_to_title()

    # Response plot
    y_max <- ceiling(max(
      exp(df_subset$.diff + 1.96 * df_subset$.se) /
        exp(df_subset$.baseline)
    ))
    response_plots[[site_name]] <- ggplot2::ggplot(
      data = df_subset,
      ggplot2::aes(x = distance, y = exp(.diff) / exp(.baseline))
    ) +
      ggplot2::geom_line(
        linewidth = 0.8,
        ggplot2::aes(linetype = .significant, group = segment_id)
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = exp(.diff - 1.96 * .se) / exp(.baseline),
          ymax = exp(.diff + 1.96 * .se) / exp(.baseline)
        ),
        alpha = 0.2
      ) +
      ggplot2::geom_hline(yintercept = 1, alpha = 0.5) +
      ggplot2::theme_bw() +
      ggplot2::scale_x_continuous(
        breaks = custom_breaks,
        expand = c(0, 0),
        limits = c(0, distance_plot_max),
        labels = round(custom_breaks, 1),
        guide = ggplot2::guide_axis(check.overlap = TRUE)
      ) +
      ggplot2::scale_linetype_manual(values = line_labels, name = "") +
      ggplot2::scale_y_continuous(
        breaks = seq(-2, y_max, 1),
        expand = c(0, 0)
      ) +
      ggplot2::coord_cartesian(ylim = c(-.2, y_max)) +
      ggplot2::labs(
        title = clean_name,
        x = "Distance (km)",
        y = "Fishing effort (proportion of reference level)"
      ) +
      ggplot2::theme(legend.position = "none")

    # Derivative plot
    deriv_plots[[site_name]] <- ggplot2::ggplot(
      data = df_subset,
      ggplot2::aes(x = distance, y = .derivative)
    ) +
      ggplot2::geom_line(
        linewidth = 0.8,
        ggplot2::aes(linetype = .significant, group = segment_id)
      ) +
      ggplot2::geom_rect(
        data = hl_subset |>
          tidyr::unnest(cols = c(.highlight_start, .highlight_end)),
        ggplot2::aes(
          xmin = .highlight_start,
          xmax = .highlight_end,
          ymin = -Inf,
          ymax = Inf
        ),
        fill = "red",
        alpha = 0.2,
        inherit.aes = FALSE
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = (.derivative - .crit * .derivative_se),
          ymax = (.derivative + .crit * .derivative_se)
        ),
        alpha = 0.2,
        fill = "black"
      ) +
      ggplot2::theme_bw() +
      ggplot2::scale_linetype_manual(values = line_labels, name = "") +
      ggplot2::scale_x_continuous(
        breaks = custom_breaks,
        expand = c(0, 0),
        limits = c(0, distance_plot_max),
        labels = round(custom_breaks, 1),
        guide = ggplot2::guide_axis(check.overlap = TRUE)
      ) +
      ggplot2::theme(
        axis.minor.ticks.length = grid::unit(0, "cm"),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        text = ggplot2::element_text(size = 10),
        plot.margin = ggplot2::margin(.5, .5, .5, .5, unit = "cm"),
        legend.position = "bottom",
        legend.box.margin = ggplot2::margin(r = 10, unit = "cm"),
        legend.text = ggplot2::element_text(size = 11)
      ) +
      ggplot2::geom_line(y = 0, alpha = 0.5) +
      ggplot2::labs(
        title = clean_name,
        x = "Distance (km)",
        y = "Derivative"
      )
  }

  # ---- 7. Combine derivative plots with shared centered legend ----
  shared_legend <- cowplot::get_legend(
    deriv_plots[["gamre_humboldt"]] +
      ggplot2::theme(
        legend.position = "bottom",
        legend.justification = "center",
        legend.direction = "horizontal"
      )
  )

  deriv_no_legend_h <- deriv_plots[["gamre_humboldt"]] +
    ggplot2::theme(legend.position = "none")
  deriv_no_legend_m <- deriv_plots[["gamre_morrobay"]] +
    ggplot2::theme(legend.position = "none")

  deriv_row <- cowplot::plot_grid(
    deriv_no_legend_h,
    deriv_no_legend_m,
    labels = c("a)", "b)"),
    label_size = 12,
    ncol = 2,
    align = "hv"
  )

  deriv_combined <- cowplot::plot_grid(
    deriv_row,
    shared_legend,
    ncol = 1,
    rel_heights = c(1, 0.08)
  )

  # ---- 8. Fit plots (baseline vs closure model fits) ----
  model_map <- list(
    "Humboldt" = gamre_combined$Humboldt,
    "Morro Bay" = gamre_combined$`Morro Bay`
  )

  fit_plots <- list()

  for (complex_site in unique(fe_buffers$lease_area)) {
    gamre <- model_map[[complex_site]]

    new_data_fit <- tidyr::expand_grid(
      distance = seq(0, distance_max, by = 0.1),
      TimeDiff = 1,
      Period = factor(c("Baseline", "Closure")),
      lease_area = complex_site
    )

    predictions_combined <- gratia::fitted_values(gamre, data = new_data_fit)

    fit_plots[[complex_site]] <- ggplot2::ggplot(
      data = predictions_combined |>
        dplyr::filter(lease_area == complex_site),
      ggplot2::aes(x = distance, y = .fitted, colour = Period)
    ) +
      ggplot2::geom_line(linewidth = 0.5) +
      ggplot2::geom_ribbon(
        data = predictions_combined |>
          dplyr::filter(lease_area == complex_site),
        ggplot2::aes(
          x = distance,
          ymin = .lower_ci,
          ymax = .upper_ci,
          fill = Period
        ),
        alpha = 0.2,
        colour = NA
      ) +
      ggplot2::geom_point(
        data = fe_buffers |>
          dplyr::filter(
            lease_area == complex_site,
            distance <= distance_max
          ),
        ggplot2::aes(x = distance, y = WeightedDensity),
        size = 1
      ) +
      ggplot2::labs(
        title = paste(complex_site, "OWF"),
        x = "Distance (km)",
        y = "Normalized fishing effort (AFH / km2 / year)"
      ) +
      ggplot2::scale_color_manual(
        values = c("Baseline" = "#388beaff", "Closure" = "red")
      ) +
      ggplot2::scale_fill_manual(
        values = c("Baseline" = "#388beaff", "Closure" = "red")
      ) +
      ggplot2::theme_minimal()
  }

  fit_legend <- cowplot::get_legend(
    fit_plots[["Humboldt"]] +
      ggplot2::theme(
        legend.position = "bottom",
        legend.justification = "center",
        legend.direction = "horizontal"
      )
  )

  fit_row <- cowplot::plot_grid(
    fit_plots[["Humboldt"]] + ggplot2::theme(legend.position = "none"),
    fit_plots[["Morro Bay"]] + ggplot2::theme(legend.position = "none"),
    labels = c("a)", "b)"),
    label_size = 12,
    ncol = 2,
    align = "hv"
  )

  fit_combined <- cowplot::plot_grid(
    fit_row,
    fit_legend,
    ncol = 1,
    rel_heights = c(1, 0.08)
  )

  # ---- Return ----
  list(
    response_humboldt = response_plots[["gamre_humboldt"]],
    response_morrobay = response_plots[["gamre_morrobay"]],
    deriv_combined = deriv_combined,
    fit_combined = fit_combined
  )
}

# ===== generate_change_report_table_disaggregated_boxplot (functions_paper.R L5978-7136) =====

generate_change_report_table_disaggregated_boxplot <- function(
  loglike_by_metier_scenarios_outputs,
  grouping_by = "metier",
  paired = FALSE,
  test_method = "ttest",
  conf_level = 0.95,
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  B = 1e+05,
  seed = 1,
  profit_units = "both",
  palette = list(
    positive = list(color = "#bb4949", alpha = 0.45),
    negative = list(color = "#2166AC", alpha = 0.20)
  )
) {
  stopifnot(profit_units %in% c("percent", "absolute", "both"))
  test_method <- match.arg(test_method, c("auto", "ttest", "permutation"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )
  # -------------------------
  # Helpers
  # -------------------------
  paired_signflip_test_mean <- function(
    d,
    B = 1e+05,
    alternative = "two.sided"
  ) {
    d <- d[is.finite(d)]
    n <- length(d)

    if (n < 2) {
      return(tibble::tibble(
        n = n,
        estimate = ifelse(n == 0, NA_real_, mean(d)),
        p.value = NA_real_,
        method = "paired sign-flip permutation test (mean diff)"
      ))
    }

    obs <- mean(d)

    signs <- matrix(sample(c(-1, 1), size = B * n, replace = TRUE), nrow = B)
    perm <- rowMeans(signs * rep(d, each = B))

    p <- switch(
      alternative,
      "two.sided" = (sum(abs(perm) >= abs(obs)) + 1) / (B + 1),
      "greater" = (sum(perm >= obs) + 1) / (B + 1),
      "less" = (sum(perm <= obs) + 1) / (B + 1),
      stop("alternative must be 'two.sided', 'greater', or 'less'")
    )

    tibble::tibble(
      n = n,
      estimate = obs,
      p.value = p,
      method = "paired sign-flip permutation test (mean diff)"
    )
  }

  paired_ttest <- function(d, conf_level = 0.95) {
    d <- d[is.finite(d)]
    n <- length(d)
    if (n < 2) {
      return(tibble::tibble(
        n = n,
        estimate = ifelse(n == 0, NA_real_, mean(d)),
        p.value = NA_real_,
        method = "paired t-test"
      ))
    }
    ttest_result <- stats::t.test(d, conf.level = conf_level)
    tibble::tibble(
      n = n,
      estimate = as.numeric(ttest_result$estimate),
      p.value = ttest_result$p.value,
      method = "paired t-test"
    )
  }

  mean_ci <- function(x, conf = 0.95) {
    x <- x[is.finite(x)]
    n <- length(x)

    if (n < 2) {
      return(tibble::tibble(
        center = ifelse(n == 0, NA_real_, mean(x)),
        ci_low = NA_real_,
        ci_high = NA_real_,
        n = n
      ))
    }

    m <- mean(x)
    se <- stats::sd(x) / sqrt(n)
    tcrit <- stats::qt((1 + conf) / 2, df = n - 1)

    tibble::tibble(
      center = m,
      ci_low = m - tcrit * se,
      ci_high = m + tcrit * se,
      n = n
    )
  }

  paired_mean_ci <- function(d, conf = 0.95) {
    d <- d[is.finite(d)]
    n <- length(d)
    if (n < 2) {
      return(tibble::tibble(conf.low = NA_real_, conf.high = NA_real_))
    }
    m <- mean(d)
    se <- stats::sd(d) / sqrt(n)
    tcrit <- stats::qt((1 + conf) / 2, df = n - 1)
    tibble::tibble(conf.low = m - tcrit * se, conf.high = m + tcrit * se)
  }

  shapiro_on_diffs <- function(d) {
    d <- d[is.finite(d)]
    n <- length(d)
    if (n < 3 || n > 5000) {
      return(tibble::tibble(
        shapiro_p = NA_real_,
        normal = NA,
        normal_label = NA_character_
      ))
    }
    p <- stats::shapiro.test(d)$p.value
    tibble::tibble(
      shapiro_p = p,
      normal = p > 0.05,
      normal_label = ifelse(p > 0.05, "Yes", "No")
    )
  }

  shapiro_per_group <- function(x) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 3 || n > 5000) {
      return(tibble::tibble(
        shapiro_p = NA_real_,
        normal = NA,
        normal_label = NA_character_
      ))
    }
    p <- stats::shapiro.test(x)$p.value
    tibble::tibble(
      shapiro_p = p,
      normal = p > 0.05,
      normal_label = ifelse(p > 0.05, "Yes", "No")
    )
  }

  unpaired_ttest <- function(x_baseline, x_closure, conf_level = 0.95) {
    x_baseline <- x_baseline[is.finite(x_baseline)]
    x_closure <- x_closure[is.finite(x_closure)]
    n_b <- length(x_baseline)
    n_c <- length(x_closure)
    if (n_b < 2 || n_c < 2) {
      return(tibble::tibble(
        n = n_b + n_c,
        estimate = mean(x_closure) - mean(x_baseline),
        p.value = NA_real_,
        method = "Welch's unpaired two-sample t-test"
      ))
    }
    ttest_result <- stats::t.test(
      x_closure,
      x_baseline,
      var.equal = FALSE,
      conf.level = conf_level
    )
    tibble::tibble(
      n = n_b + n_c,
      estimate = as.numeric(
        ttest_result$estimate[1] - ttest_result$estimate[2]
      ),
      p.value = ttest_result$p.value,
      method = "Welch's unpaired two-sample t-test"
    )
  }

  unpaired_label_perm_test <- function(
    x_baseline,
    x_closure,
    B = 1e+05,
    alternative = "two.sided"
  ) {
    x_baseline <- x_baseline[is.finite(x_baseline)]
    x_closure <- x_closure[is.finite(x_closure)]
    n_b <- length(x_baseline)
    n_c <- length(x_closure)
    if (n_b < 2 || n_c < 2) {
      return(tibble::tibble(
        n = n_b + n_c,
        estimate = mean(x_closure) - mean(x_baseline),
        p.value = NA_real_,
        method = "unpaired label-permutation test"
      ))
    }
    obs <- mean(x_closure) - mean(x_baseline)
    pooled <- c(x_baseline, x_closure)
    n_total <- n_b + n_c
    perm_diffs <- replicate(B, {
      idx <- sample.int(n_total, n_b)
      mean(pooled[-idx]) - mean(pooled[idx])
    })
    p <- switch(
      alternative,
      "two.sided" = (sum(abs(perm_diffs) >= abs(obs)) + 1) / (B + 1),
      "greater" = (sum(perm_diffs >= obs) + 1) / (B + 1),
      "less" = (sum(perm_diffs <= obs) + 1) / (B + 1),
      stop("alternative must be 'two.sided', 'greater', or 'less'")
    )
    tibble::tibble(
      n = n_total,
      estimate = obs,
      p.value = p,
      method = "unpaired label-permutation test"
    )
  }

  # Tukey whiskers WITHOUT boxplot.stats():
  whisk_limits <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 1) {
      return(tibble::tibble(whisk_low = NA_real_, whisk_high = NA_real_))
    }

    qs <- stats::quantile(
      x,
      probs = c(0.25, 0.75),
      na.rm = TRUE,
      names = FALSE,
      type = 7
    )
    q1 <- qs[1]
    q3 <- qs[2]
    iqr <- q3 - q1

    if (!is.finite(iqr) || iqr == 0) {
      return(tibble::tibble(whisk_low = min(x), whisk_high = max(x)))
    }

    low_fence <- q1 - 1.5 * iqr
    high_fence <- q3 + 1.5 * iqr

    lo <- suppressWarnings(min(x[x >= low_fence], na.rm = TRUE))
    hi <- suppressWarnings(max(x[x <= high_fence], na.rm = TRUE))

    if (!is.finite(lo)) {
      lo <- min(x)
    }
    if (!is.finite(hi)) {
      hi <- max(x)
    }

    tibble::tibble(whisk_low = lo, whisk_high = hi)
  }

  # -------------------------
  # 1) Build per-scenario aggregated metrics
  # -------------------------
  loglike <- loglike_by_metier_scenarios_outputs

  loglike_list <- lapply(names(loglike), function(scenario_name) {
    loglike_scenario <- loglike[[scenario_name]]

    cols <- names(loglike_scenario)
    disc_suffixes <- stringr::str_remove(
      stringr::str_subset(cols, "^disc\\."),
      "^disc\\."
    )
    pop_explicit_variables <- paste0("pop.", disc_suffixes)

    sim_trips <- loglike_scenario |>
      dplyr::mutate(
        total_catch = rowSums(
          dplyr::across(dplyr::starts_with("pop")),
          na.rm = TRUE
        ),
        total_explicit_catch = if (length(pop_explicit_variables) > 0) {
          rowSums(
            dplyr::across(dplyr::all_of(pop_explicit_variables)),
            na.rm = TRUE
          )
        } else {
          0
        },
        revenue_per_fuel_unit = rev_from_av_prices / fuelcost
      ) |>
      dplyr::group_by(VE_REF, simulation, !!rlang::sym(grouping_by)) |>
      dplyr::summarise(
        total_timeatsea = sum(timeatsea, na.rm = TRUE),
        steamtime = sum(cumsteaming, na.rm = TRUE),
        fishingtime = total_timeatsea - steamtime,
        total_catch = sum(total_catch, na.rm = TRUE) / 1000,
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE) / 1000,
        numTrips = dplyr::last(stats::na.omit(numTrips)),
        traveled_dist = sum(traveled_dist, na.rm = TRUE),
        mean_trip_duration = mean(timeatsea, na.rm = TRUE),
        total_fuel_consumption = sum(fuelcons, na.rm = TRUE),
        total_fuel_cost = sum(fuelcost, na.rm = TRUE),
        total_revenue = sum(rev_from_av_prices, na.rm = TRUE),
        total_explicit_revenue = sum(rev_explicit_from_av_prices, na.rm = TRUE),
        vpuf = mean(vpuf, na.rm = TRUE),
        net_profit = dplyr::last(NetProfit),
        gva = dplyr::last(GVA),
        .groups = "drop"
      ) |>
      dplyr::group_by(simulation, !!rlang::sym(grouping_by)) |>
      dplyr::summarise(
        total_fishing_effort = sum(fishingtime, na.rm = TRUE),
        steaming_effort = sum(steamtime, na.rm = TRUE),
        total_catch = sum(total_catch, na.rm = TRUE),
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE),
        numTrips = sum(numTrips, na.rm = TRUE),
        total_timeatsea = sum(total_timeatsea, na.rm = TRUE),
        traveled_dist = sum(traveled_dist, na.rm = TRUE),
        mean_trip_duration = mean(mean_trip_duration, na.rm = TRUE),
        total_fuel_consumption = sum(total_fuel_consumption, na.rm = TRUE),
        total_revenue = sum(total_revenue, na.rm = TRUE),
        total_explicit_revenue = sum(total_explicit_revenue, na.rm = TRUE),
        vpuf = mean(vpuf, na.rm = TRUE),
        net_profit = sum(net_profit, na.rm = TRUE),
        gva = sum(gva, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        scenario = dplyr::if_else(
          scenario_name == "diffusePopN",
          "closure",
          scenario_name
        ),
        non_dts_catch = total_catch - total_explicit_catch,
        non_dts_revenue = total_revenue - total_explicit_revenue
      )

    sim_trips
  })

  df <- dplyr::bind_rows(loglike_list)

  # Metrics excluded from this output and its multiple-testing family.
  excluded_metrics <- c(
    "numTrips",
    "mean_trip_duration",
    "total_fuel_consumption",
    "vpuf",
    "gva"
  )

  df_long <- df |>
    tidyr::pivot_longer(
      cols = -c(simulation, scenario, !!rlang::sym(grouping_by)),
      names_to = "metric",
      values_to = "value"
    ) |>
    dplyr::filter(!.data$metric %in% excluded_metrics)

  # -------------------------
  # 2) Paired differences (always needed for pct_change_by_sim plotting)
  # -------------------------
  df_wide_for_test <- df_long |>
    dplyr::filter(.data$scenario %in% c("baseline", "closure")) |>
    tidyr::pivot_wider(names_from = scenario, values_from = value) |>
    dplyr::filter(is.finite(.data$baseline), is.finite(.data$closure)) |>
    dplyr::mutate(d = .data$closure - .data$baseline)

  # -------------------------
  # 3) Test + CI + normality diagnostic (metric × group)
  # -------------------------
  set.seed(seed)

  df_test <- df_long |>
    dplyr::filter(.data$scenario %in% c("baseline", "closure"))

  if (paired) {
    # -- Paired pathway --
    normality_check <- df_wide_for_test |>
      dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
      dplyr::group_modify(~ shapiro_on_diffs(.x$d)) |>
      dplyr::ungroup()
    all_normal <- all(normality_check$normal, na.rm = TRUE)

    use_ttest <- switch(
      test_method,
      "ttest" = TRUE,
      "permutation" = FALSE,
      "auto" = all_normal
    )

    test_results <- df_wide_for_test |>
      dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
      dplyr::group_modify(
        ~ {
          d <- .x$d
          if (use_ttest) {
            tst <- paired_ttest(d, conf_level = conf_level)
          } else {
            tst <- paired_signflip_test_mean(
              d,
              B = B,
              alternative = "two.sided"
            )
          }
          ci <- paired_mean_ci(d, conf = conf_level)
          nor <- shapiro_on_diffs(d)
          dplyr::bind_cols(tst, ci, nor)
        }
      ) |>
      dplyr::ungroup()
  } else {
    # -- Unpaired pathway --
    normality_check <- df_test |>
      dplyr::group_by(metric, !!rlang::sym(grouping_by), scenario) |>
      dplyr::group_modify(~ shapiro_per_group(.x$value)) |>
      dplyr::ungroup() |>
      dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
      dplyr::summarise(
        shapiro_p = min(shapiro_p, na.rm = TRUE),
        normal = all(normal, na.rm = TRUE),
        normal_label = dplyr::if_else(
          all(normal, na.rm = TRUE),
          "Yes",
          "No"
        ),
        .groups = "drop"
      )
    all_normal <- all(normality_check$normal, na.rm = TRUE)

    use_ttest <- switch(
      test_method,
      "ttest" = TRUE,
      "permutation" = FALSE,
      "auto" = all_normal
    )

    test_results <- df_test |>
      dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
      dplyr::group_modify(
        ~ {
          x_b <- .x$value[.x$scenario == "baseline"]
          x_c <- .x$value[.x$scenario == "closure"]
          if (use_ttest) {
            tst <- unpaired_ttest(x_b, x_c, conf_level = conf_level)
          } else {
            tst <- unpaired_label_perm_test(
              x_b,
              x_c,
              B = B,
              alternative = "two.sided"
            )
          }
          # CI for the difference
          x_b_f <- x_b[is.finite(x_b)]
          x_c_f <- x_c[is.finite(x_c)]
          n_b <- length(x_b_f)
          n_c <- length(x_c_f)
          if (n_b >= 2 && n_c >= 2) {
            sp2 <- ((n_b - 1) *
              stats::var(x_b_f) +
              (n_c - 1) * stats::var(x_c_f)) /
              (n_b + n_c - 2)
            se <- sqrt(sp2 * (1 / n_b + 1 / n_c))
            tcrit <- stats::qt(
              (1 + conf_level) / 2,
              df = n_b + n_c - 2
            )
            ci <- tibble::tibble(
              conf.low = tst$estimate - tcrit * se,
              conf.high = tst$estimate + tcrit * se
            )
          } else {
            ci <- tibble::tibble(conf.low = NA_real_, conf.high = NA_real_)
          }
          nor <- normality_check |>
            dplyr::filter(
              metric == .y$metric,
              !!rlang::sym(grouping_by) == .y[[grouping_by]]
            ) |>
            dplyr::select(shapiro_p, normal, normal_label)
          if (nrow(nor) == 0) {
            nor <- tibble::tibble(
              shapiro_p = NA_real_,
              normal = NA,
              normal_label = NA_character_
            )
          }
          dplyr::bind_cols(tst, ci, nor)
        }
      ) |>
      dplyr::ungroup()
  }

  # Apply multiple-testing correction (per group, across metrics)
  if (p_adjust_method != "none") {
    test_results <- test_results |>
      dplyr::group_by(!!rlang::sym(grouping_by)) |>
      dplyr::mutate(
        p.value.raw = .data$p.value,
        p.value = stats::p.adjust(.data$p.value, method = p_adjust_method)
      ) |>
      dplyr::ungroup()
  }
  # -------------------------
  # 4) Scenario summaries (mean ± t-CI across simulations)
  # -------------------------
  group_cis <- df_long |>
    dplyr::filter(.data$scenario %in% c("baseline", "closure")) |>
    dplyr::group_by(metric, scenario, !!rlang::sym(grouping_by)) |>
    dplyr::group_modify(~ mean_ci(.x$value, conf = conf_level)) |>
    dplyr::ungroup() |>
    tidyr::pivot_wider(
      names_from = scenario,
      values_from = c(center, ci_low, ci_high, n),
      names_glue = "{.value}_{scenario}"
    ) |>
    dplyr::filter(
      !metric %in%
        c(
          "gva",
          "mean_trip_duration",
          "numTrips",
          "total_fuel_consumption",
          "vpuf"
        )
    )

  # -------------------------
  # 4b) Compute per-simulation changes, then summarize
  # -------------------------
  pct_change_by_sim <- df_wide_for_test |>
    dplyr::mutate(
      pct_change = dplyr::case_when(
        # net_profit absolute: difference in millions USD
        metric == "net_profit" & profit_units == "absolute" ~
          (.data$closure - .data$baseline) / 1e6,
        # all others (and net_profit percent/both): percent change
        is.finite(.data$baseline) & .data$baseline != 0 ~
          100 * (.data$closure - .data$baseline) / abs(.data$baseline),
        TRUE ~ NA_real_
      )
    )

  if (profit_units == "both") {
    np_abs_rows <- df_wide_for_test |>
      dplyr::filter(metric == "net_profit") |>
      dplyr::mutate(
        pct_change = (.data$closure - .data$baseline) / 1e6,
        metric = "net_profit_abs"
      )
    pct_change_by_sim <- dplyr::bind_rows(pct_change_by_sim, np_abs_rows)
  }

  pct_change_summary <- pct_change_by_sim |>
    dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
    dplyr::group_modify(~ mean_ci(.x$pct_change, conf = conf_level)) |>
    dplyr::ungroup() |>
    dplyr::rename(
      mean_pct_change = center,
      pct_ci_low = ci_low,
      pct_ci_high = ci_high,
      n_pct = n
    )

  # -------------------------
  # 5) Build summary table
  # -------------------------
  by_keys <- c("metric", grouping_by)

  summary_results <- group_cis |>
    dplyr::left_join(
      test_results |>
        dplyr::select(
          metric,
          !!rlang::sym(grouping_by),
          p.value,
          method,
          estimate,
          conf.low,
          conf.high,
          n,
          shapiro_p,
          normal_label
        ),
      by = by_keys
    ) |>
    dplyr::left_join(
      pct_change_summary,
      by = by_keys
    ) |>
    dplyr::mutate(
      baseline_value = .data$center_baseline,
      closure_value = .data$center_closure,

      # Change from mean values
      percent_diff = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          (.data$closure_value - .data$baseline_value) / 1e6,
        is.finite(.data$baseline_value) & .data$baseline_value != 0 ~
          100 *
          (.data$closure_value - .data$baseline_value) /
          abs(.data$baseline_value),
        TRUE ~ NA_real_
      ),

      ci_halfwidth_baseline = (.data$ci_high_baseline - .data$ci_low_baseline) /
        2,
      ci_halfwidth_closure = (.data$ci_high_closure - .data$ci_low_closure) / 2,

      # CI for change based on the paired difference CI
      ci_percent_low = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          .data$conf.low / 1e6,
        is.finite(.data$baseline_value) & .data$baseline_value != 0 ~
          100 * .data$conf.low / abs(.data$baseline_value),
        TRUE ~ NA_real_
      ),
      ci_percent_high = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          .data$conf.high / 1e6,
        is.finite(.data$baseline_value) & .data$baseline_value != 0 ~
          100 * .data$conf.high / abs(.data$baseline_value),
        TRUE ~ NA_real_
      ),
      ci_percent_halfwidth = (.data$ci_percent_high - .data$ci_percent_low) / 2,

      digits = dplyr::case_when(
        metric %in%
          c(
            "vpuf",
            "revenue_per_fuel_unit",
            "revenue_per_fuel_unit_alternative",
            "mean_trip_duration"
          ) ~ 2L,
        TRUE ~ 0L
      ),

      baseline_str = mapply(
        formatC,
        .data$baseline_value,
        format = "f",
        digits = digits,
        big.mark = ","
      ),
      ci_baseline_str = mapply(
        formatC,
        .data$ci_halfwidth_baseline,
        format = "f",
        digits = digits,
        big.mark = ","
      ),
      baseline_ci = paste0(.data$baseline_str, " ± ", .data$ci_baseline_str),

      closure_str = mapply(
        formatC,
        .data$closure_value,
        format = "f",
        digits = digits,
        big.mark = ","
      ),
      ci_closure_str = mapply(
        formatC,
        .data$ci_halfwidth_closure,
        format = "f",
        digits = digits,
        big.mark = ","
      ),
      closure_ci = paste0(.data$closure_str, " ± ", .data$ci_closure_str),

      # net_profit absolute: show M USD; net_profit percent & others: show %
      percent_diff_pm = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          sprintf(
            "%+0.2f±%0.2f M USD",
            .data$percent_diff,
            .data$ci_percent_halfwidth
          ),
        TRUE ~
          paste0(
            sprintf(
              "%+0.2f±%0.1f",
              .data$percent_diff,
              .data$ci_percent_halfwidth
            ),
            "%"
          )
      ),

      significant = dplyr::if_else(.data$p.value < alpha_sig, "Yes", "No"),
      p.value_round = round(.data$p.value, 3),

      significance_marker = dplyr::case_when(
        .data$p.value <= 0.001 ~ "***",
        .data$p.value <= 0.01 ~ "**",
        .data$p.value <= 0.05 ~ "*",
        .data$p.value <= 0.1 ~ "†",
        TRUE ~ ""
      ),
      percent_diff_pm = paste0(
        .data$percent_diff_pm,
        .data$significance_marker
      ),

      normality = dplyr::coalesce(.data$normal_label, "NA"),
      p_adjustment = p_adjust_method
    ) |>
    dplyr::select(
      !!rlang::sym(grouping_by),
      metric,
      baseline_ci,
      closure_ci,
      percent_diff_pm,
      p.value = p.value_round,
      significant,
      method,
      normality,
      p_adjustment
    )

  # Labels for the table (with actual units)
  metric_labels_table <- c(
    "net_profit" = "Net profit (M USD)",
    # "mean_trip_duration" = "Mean trip duration (h)",
    # "numTrips" = "Number of trips",
    "steaming_effort" = "Steaming effort (h)",
    "total_timeatsea" = "Total time at sea (h)",
    "total_catch" = "Total catch (mt)",
    "total_explicit_catch" = "Catch of DTS species (mt)",
    "non_dts_catch" = "Catch of non-DTS species (mt)",
    "total_fishing_effort" = "Fishing effort (h)",
    # "total_fuel_consumption" = "Fuel consumption (l)",
    "total_revenue" = "Total revenue (USD)",
    "total_explicit_revenue" = "Revenue from DTS species (USD)",
    "non_dts_revenue" = "Revenue from non-DTS species (USD)",
    "traveled_dist" = "Distance traveled (km)"
    # "vpuf" = "VPUF ($/l)"
  )

  custom_order_table <- c(
    "Fishing effort (h)",
    "Steaming effort (h)",
    "Total time at sea (h)",
    "Distance traveled (km)",
    # "Number of trips",
    # "Mean trip duration (h)",
    # "Fuel consumption (l)",
    "Total catch (mt)",
    "Catch of DTS species (mt)",
    "Catch of non-DTS species (mt)",
    "Total revenue (USD)",
    "Revenue from DTS species (USD)",
    "Revenue from non-DTS species (USD)",
    # "VPUF ($/l)",
    "Net profit (M USD)"
  )

  # Labels for the plot (with %)
  net_profit_plot_label <- if (profit_units == "absolute") {
    "Net profit change (M USD)"
  } else {
    "Net profit (%)"
  }

  metric_labels_plot <- c(
    "net_profit" = net_profit_plot_label,
    # "mean_trip_duration" = "Mean trip duration (%)",
    # "numTrips" = "Number of trips (%)",
    "steaming_effort" = "Steaming effort (%)",
    "total_timeatsea" = "Total time at sea (%)",
    "total_catch" = "Total catch (%)",
    "total_explicit_catch" = "Catch of DTS species (%)",
    "non_dts_catch" = "Catch of non-DTS species (%)",
    "total_fishing_effort" = "Fishing effort (%)",
    # "total_fuel_consumption" = "Fuel consumption (%)",
    "total_revenue" = "Total revenue (%)",
    "total_explicit_revenue" = "Revenue from DTS species (%)",
    "non_dts_revenue" = "Revenue from non-DTS species (%)",
    "traveled_dist" = "Distance traveled (%)"
    # "vpuf" = "VPUF (%)"
  )

  if (profit_units == "both") {
    metric_labels_plot["net_profit_abs"] <- "Net profit (M USD)"
  }

  custom_order_plot <- c(
    "Fishing effort (%)",
    "Steaming effort (%)",
    "Total time at sea (%)",
    "Distance traveled (%)",
    # "Number of trips (%)",
    # "Mean trip duration (%)",
    "Total catch (%)",
    "Total revenue (%)",
    "Catch of DTS species (%)",
    "Revenue from DTS species (%)",
    "Catch of non-DTS species (%)",
    "Revenue from non-DTS species (%)",
    # "Fuel consumption (%)",
    # "VPUF (%)",
    net_profit_plot_label
  )

  if (profit_units == "both") {
    custom_order_plot <- c(custom_order_plot, "Net profit (M USD)")
  }

  summary_results <- summary_results |>
    dplyr::mutate(
      metric = metric_labels_table[metric],
      metric = factor(metric, levels = custom_order_table)
    ) |>
    dplyr::arrange(!!rlang::sym(grouping_by), metric)

  summary_display <- summary_results |>
    dplyr::mutate(metric = as.character(.data$metric)) |>
    dplyr::select(-significant, -p.value, -method)

  summary_significative_display <- summary_results |>
    dplyr::filter(.data$significant == "Yes") |>
    dplyr::mutate(metric = as.character(.data$metric))

  # -------------------------
  # 6) Plot: boxplots of per-simulation % change
  #     - Boxplot uses clipped data (no outliers displayed)
  #     - Diamond shows percent change of means (unclipped)
  #     - Y-axis scales to visible (clipped) data range
  # -------------------------
  # For "both": duplicate net_profit test results as net_profit_abs for plot joins
  test_results_plot <- test_results
  if (profit_units == "both") {
    np_test_abs <- test_results |>
      dplyr::filter(metric == "net_profit") |>
      dplyr::mutate(metric = "net_profit_abs")
    test_results_plot <- dplyr::bind_rows(test_results, np_test_abs)
  }

  pct_change_sims <- pct_change_by_sim |>
    dplyr::left_join(
      test_results_plot |>
        dplyr::transmute(
          metric,
          !!rlang::sym(grouping_by),
          p.value,
          significant = .data$p.value < alpha_sig
        ),
      by = by_keys
    ) |>
    dplyr::filter(
      !.data$metric %in%
        c(
          "gva",
          "mean_trip_duration",
          "numTrips",
          "total_fuel_consumption",
          "vpuf"
        )
    ) |>
    dplyr::rename(percent_change = pct_change)

  # Sort by net profit change: when "both", sort by absolute (M USD) values
  sort_metric_name <- if (profit_units == "both") {
    "net_profit_abs"
  } else {
    "net_profit"
  }
  port_order_ns <- c(
    "Crescent_City",
    "Eureka",
    "Fort_Bragg",
    "Bodega_Bay",
    "San_Francisco",
    "Moss_Landing",
    "Monterey",
    "Morro_Bay",
    "Santa_Barbara",
    "Oxnard",
    "Newport_Beach",
    "Oceanside"
  )
  if (grouping_by == "harbour") {
    all_harbours <- unique(as.character(pct_change_sims[[grouping_by]]))
    sorted_levels <- port_order_ns[port_order_ns %in% all_harbours]
    remaining <- setdiff(all_harbours, sorted_levels)
    if (length(remaining) > 0) sorted_levels <- c(sorted_levels, remaining)
  } else {
    sorted_levels <- pct_change_sims |>
      dplyr::filter(.data$metric == sort_metric_name) |>
      dplyr::group_by(!!rlang::sym(grouping_by)) |>
      dplyr::summarise(
        mean_change = mean(.data$percent_change, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::filter(is.finite(.data$mean_change)) |>
      dplyr::arrange(.data$mean_change) |>
      dplyr::pull(!!rlang::sym(grouping_by)) |>
      unique()
  }

  pct_change_sims <- pct_change_sims |>
    dplyr::mutate(
      !!grouping_by := if (length(sorted_levels) > 0) {
        factor(!!rlang::sym(grouping_by), levels = sorted_levels)
      } else {
        factor(!!rlang::sym(grouping_by))
      },
      metric = metric_labels_plot[metric],
      metric = factor(metric, levels = custom_order_plot)
    )

  if (grouping_by == "metier") {
    metier_labels <- c(
      "DTS trawl" = "dts_trawl",
      "DTS longline" = "dts_longline",
      "DTS trap" = "dts_trap",
      "Non-DTS other" = "non_dts_other",
      "Non-DTS trawl" = "non_dts_trawl"
    )
    pct_change_sims <- pct_change_sims |>
      dplyr::mutate(
        metier = forcats::fct_recode(.data$metier, !!!metier_labels)
      )
    x_label <- "Métier"
  } else if (grouping_by == "harbour") {
    x_label <- "Ports"
  } else {
    x_label <- stringr::str_to_title(gsub("_", " ", grouping_by))
  }

  # Compute whisker limits for clipping display
  whisk_df <- pct_change_sims |>
    dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
    dplyr::group_modify(~ whisk_limits(.x$percent_change)) |>
    dplyr::ungroup()

  pct_change_sims <- pct_change_sims |>
    dplyr::left_join(whisk_df, by = c("metric", grouping_by)) |>
    dplyr::mutate(
      # Clipped version for boxplot display only
      percent_change_plot = dplyr::if_else(
        is.finite(.data$percent_change) &
          is.finite(.data$whisk_low) &
          is.finite(.data$whisk_high),
        pmin(pmax(.data$percent_change, .data$whisk_low), .data$whisk_high),
        .data$percent_change
      )
    )

  # Pre-compute percent change of means (original Function 1 calculation)
  pct_of_means_df <- pct_change_sims |>
    dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
    dplyr::summarise(
      mean_baseline = mean(.data$baseline, na.rm = TRUE),
      mean_closure = mean(.data$closure, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      pct_of_means = dplyr::case_when(
        # net_profit in M USD facet: difference of means in M USD
        metric == "Net profit (M USD)" ~
          (.data$mean_closure - .data$mean_baseline) / 1e6,
        # all others (and net_profit percent): percent change of means
        is.finite(.data$mean_baseline) & .data$mean_baseline != 0 ~
          100 *
          (.data$mean_closure - .data$mean_baseline) /
          abs(.data$mean_baseline),
        TRUE ~ NA_real_
      )
    )

  # Add direction (based on pct_of_means sign) to pct_of_means_df, pct_change_sims, mean_df
  pct_of_means_df <- pct_of_means_df |>
    dplyr::mutate(
      direction = dplyr::if_else(
        is.finite(.data$pct_of_means) & .data$pct_of_means >= 0,
        "positive",
        "negative"
      )
    )

  direction_lookup <- pct_of_means_df |>
    dplyr::select(metric, !!rlang::sym(grouping_by), direction)

  pct_change_sims <- pct_change_sims |>
    dplyr::left_join(direction_lookup, by = c("metric", grouping_by))

  # Significance annotations: asterisk at upper whisker for each significant group
  sig_box_annotations <- whisk_df |>
    dplyr::left_join(
      pct_change_sims |>
        dplyr::select(metric, !!rlang::sym(grouping_by), significant) |>
        dplyr::distinct(),
      by = c("metric", grouping_by)
    ) |>
    dplyr::filter(.data$significant == TRUE)

  box_x_labels <- if (grouping_by == "harbour") {
    function(x) {
      x <- gsub("_", " ", x)
      dplyr::case_when(
        x == "Eureka" ~ "Eureka\u00b9",
        x == "Morro Bay" ~ "Morro Bay\u00b2",
        TRUE ~ x
      )
    }
  } else {
    function(x) gsub("_", " ", x)
  }

  box_caption <- if (grouping_by == "harbour") {
    "\u2731 Significant differences\n\u00b9 Closest port to Humboldt area\n\u00b2 Closest port to Morro Bay area"
  } else {
    "\u2731 Significant differences"
  }

  box_legend_guide <- if (grouping_by == "harbour") {
    ggplot2::guide_legend(title.position = "right", ncol = 1)
  } else {
    ggplot2::guide_legend(nrow = 1)
  }

  n_x <- length(unique(pct_change_sims[[grouping_by]]))
  n_facets <- length(unique(pct_change_sims$metric))

  x_axis_text <- if (grouping_by == "harbour") {
    x_levels <- levels(pct_change_sims[[grouping_by]])
    x_face <- ifelse(
      x_levels %in% c("Eureka", "Morro_Bay"),
      "bold",
      "plain"
    )
    ggplot2::element_text(angle = 45, hjust = 1, size = 12, face = x_face)
  } else {
    ggplot2::element_text(angle = 45, hjust = 1, size = 12)
  }

  diff_plot <- ggplot2::ggplot(
    pct_change_sims,
    ggplot2::aes(
      x = !!rlang::sym(grouping_by),
      y = .data$percent_change_plot
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.2) +
    ggplot2::geom_boxplot(
      ggplot2::aes(fill = .data$direction),
      width = 0.7,
      outlier.shape = NA,
      linewidth = 0.25
    ) +
    ggplot2::scale_fill_manual(
      breaks = c("positive", "negative"),
      values = c(
        "positive" = scales::alpha(
          palette$positive$color,
          palette$positive$alpha
        ),
        "negative" = scales::alpha(
          palette$negative$color,
          palette$negative$alpha
        )
      ),
      labels = c(
        "positive" = "Positive change",
        "negative" = "Negative change"
      ),
      name = box_caption,
      na.value = "grey70",
      guide = box_legend_guide
    ) +
    ggnewscale::new_scale_fill() +
    # Percent change of means - colored circle (defines direction)
    ggplot2::geom_point(
      data = pct_of_means_df,
      ggplot2::aes(
        x = !!rlang::sym(grouping_by),
        y = .data$pct_of_means,
        fill = .data$direction
      ),
      inherit.aes = FALSE,
      size = 2.5,
      shape = 21
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "positive" = palette$positive$color,
        "negative" = palette$negative$color
      ),
      guide = "none",
      na.value = "grey70"
    ) +
    # Significance asterisk at top of panel
    ggplot2::geom_text(
      data = sig_box_annotations,
      ggplot2::aes(x = !!rlang::sym(grouping_by), label = "*"),
      y = Inf,
      inherit.aes = FALSE,
      vjust = 1.5,
      size = 7,
      fontface = "plain"
    ) +
    ggplot2::scale_y_continuous(
      labels = function(x) {
        ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
      },
      expand = ggplot2::expansion(mult = c(0.1, 0.15))
    ) +
    ggplot2::scale_x_discrete(labels = box_x_labels) +
    ggplot2::labs(
      x = x_label,
      y = "Change (closure vs baseline)"
    ) +
    ggplot2::facet_wrap(~metric, scales = "free_y", ncol = 2) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = x_axis_text,
      strip.text = ggplot2::element_text(size = 12, face = "bold"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold"),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold"),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      legend.position = "top",
      legend.justification = "center",
      legend.key.width = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.4, "cm"),
      legend.key.spacing.y = grid::unit(0.1, "cm"),
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9)
    )

  # If odd number of facets, remove x-axis labels from the lone bottom-left panel
  n_facets <- length(unique(na.omit(pct_change_sims$metric)))
  if (n_facets %% 2 == 1) {
    gt <- ggplot2::ggplotGrob(diff_plot)
    panels <- gt$layout[grepl("^panel", gt$layout$name), ]
    last_row_t <- max(panels$t)
    lone_l <- min(panels$l[panels$t == last_row_t])
    axes_b <- gt$layout[grepl("^axis-b", gt$layout$name), ]
    target <- axes_b[axes_b$l == lone_l & axes_b$t > last_row_t, ]
    if (nrow(target) > 0) {
      target <- target[which.min(target$t), ]
      gt$grobs[[which(gt$layout$name == target$name[1])]] <- grid::nullGrob()
    }
    diff_plot <- cowplot::ggdraw() + cowplot::draw_grob(gt)
  }

  return(list(
    all_table = summary_display,
    significative_table = summary_significative_display,
    change_plot = diff_plot,
    test_results = test_results,
    # ---- ADDED IN THIS COPY (not in the repo original) ----
    # Expose the three data frames the figure plots so 01_extract_figure_data.R
    # can write the simplest tabular form. The boxplot/point/asterisk layers are
    # built from exactly these objects above; the change_plot ggdraw wrapper
    # (used when the facet count is odd) would otherwise hide them.
    plot_data = list(
      per_simulation_change   = pct_change_sims,    # boxplots
      percent_change_of_means = pct_of_means_df,    # points
      significant_groups      = sig_box_annotations # asterisks
    )
  ))
}

# ===== generate_lease_area_adjustments_figure (functions_paper.R L8551-8946) =====

generate_lease_area_adjustments_figure <- function(
  lease_area_versions_file,
  general_directories_updated,
  generate_harbors_oi,
  dis_graph_area_sf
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

  # DISPLACE graph segments (same parsing as create_study_area_figure).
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

  base_theme <- ggplot2::theme(
    axis.text = ggplot2::element_text(size = 7),
    axis.title = ggplot2::element_blank(),
    axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
    legend.text = ggplot2::element_text(size = 8),
    legend.title = ggplot2::element_text(size = 9),
    strip.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(size = 10, face = "bold"),
    panel.grid.major = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    panel.background = ggplot2::element_blank(),
    axis.line = ggplot2::element_line(colour = "black"),
    legend.key = ggplot2::element_rect(fill = NA, color = NA),
    legend.background = ggplot2::element_rect(
      fill = scales::alpha("blue", 0)
    )
  )

  okabe <- paletteer::paletteer_d("colorblindr::OkabeIto")
  version_palette <- c(
    "2016-Trident" = okabe[[3]],
    "2018" = okabe[[7]],
    "2021-Final" = okabe[[1]]
  )

  # Lease-version overlay used in the zoomed B/C panels (and to harvest the
  # shared legend).
  version_layers <- list(
    ggplot2::geom_sf(
      data = segments_sf,
      color = scales::alpha("blue", 0.35),
      lwd = 0.07
    ),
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
    ggplot2::scale_fill_manual(
      name = "Version:",
      values = version_palette
    )
  )

  # Panel A extent: tight to graph mesh on the west, tight to coast on the
  # east, with a small vertical margin so the lease-area labels fit.
  segments_bbox <- sf::st_bbox(segments_sf)
  california <- ggplot2::map_data("state", region = c("california"))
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

  # Identical-shape, identical-scale bboxes for the two inset maps. We union
  # all three versions per area to get each area's bbox, then build a window
  # of identical SIZE-ON-EARTH (degrees-latitude is uniform; we use it as
  # the unit and convert to a longitude span via cos(lat) so the rendered
  # map is visually SQUARE under coord_sf(crs = 4326)).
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
  centers_lat <- vapply(
    raw_bboxes,
    function(b) (b$ymin + b$ymax) / 2,
    numeric(1)
  )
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

  g_main <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = land,
      fill = "grey80",
      color = "white",
      lwd = 0.2,
      inherit.aes = FALSE
    ) +
    # Study-area outer boundary (contour only) — draw first so the graph
    # segments overlay on top.
    ggplot2::geom_sf(
      data = sf::st_cast(sf::st_geometry(dis_graph_area_sf), "MULTILINESTRING"),
      color = "blue",
      lwd = 0.05
    ) +
    ggplot2::geom_sf(data = segments_sf, color = "blue", lwd = 0.007) +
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
      size = 3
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
      size = 3,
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

  n_inset_ticks <- 3
  build_inset <- function(bbox, title) {
    x_breaks <- pretty(c(bbox$xmin, bbox$xmax), n = n_inset_ticks)
    y_breaks <- pretty(c(bbox$ymin, bbox$ymax), n = n_inset_ticks)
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
        size = 3.5,
        fontface = "bold"
      ) +
      ggplot2::scale_x_continuous(breaks = x_breaks) +
      ggplot2::scale_y_continuous(breaks = y_breaks) +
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
        axis.text.y = ggplot2::element_text(angle = 0, hjust = 1),
        legend.position = "none"
      ) +
      ggplot2::scale_fill_manual(
        name = "Version",
        values = version_palette,
        guide = "none"
      )
  }
  g_humboldt <- build_inset(zoom_bboxes$humboldt, "Humboldt")
  g_morro <- build_inset(zoom_bboxes$morrobay, "Morro Bay")

  # Shared vertical legend: keys on the right of right-justified labels,
  # transparent background.
  shared_legend_grob <- cowplot::get_legend(
    ggplot2::ggplot() +
      ggplot2::geom_sf(
        data = trident,
        ggplot2::aes(fill = version),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = data18,
        ggplot2::aes(fill = version),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = data22b,
        ggplot2::aes(fill = version),
        color = NA
      ) +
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
        legend.title = ggplot2::element_text(size = 9),
        legend.text = ggplot2::element_text(size = 8),
        legend.key.size = ggplot2::unit(0.35, "cm"),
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

  # Composition: inset maps + shared legend placed as patchwork insets
  # positioned relative to PANEL A's plotting area (align_to = "panel"),
  # so coordinates are always inside the main map's frame.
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
