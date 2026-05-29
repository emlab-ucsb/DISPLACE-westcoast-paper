# Validation functions ----

## Helpers ----

### Global pallete for species
landings_explicit_species_color_palette <- c(
  "Sablefish" = paletteer::paletteer_d("colorblindr::OkabeIto")[[1]],
  "Dover sole" = paletteer::paletteer_d("colorblindr::OkabeIto")[[2]],
  "Longspine thornyhead" = paletteer::paletteer_d("colorblindr::OkabeIto")[[3]],
  "Shortspine thornyhead" = paletteer::paletteer_d("colorblindr::OkabeIto")[[7]]
)

landings_implicit_species_color_palette <- c(
  "Petrale sole" = paletteer::paletteer_d("colorblindr::OkabeIto")[[5]],
  "Other" = paletteer::paletteer_d("colorblindr::OkabeIto")[[4]]
)

## Log axis helper
get_log_breaks <- function(axis_limits) {
  axis_min <- axis_limits[1]
  axis_max <- axis_limits[2]

  if (axis_max <= 0) {
    return(NULL)
  }

  # Find log10 of limits
  min_exp <- floor(log10(axis_min))
  max_exp <- ceiling(log10(axis_max))

  # Possible base multipliers (can refine if you want more ticks)
  multipliers <- c(1, 5)

  # Generate all breaks
  breaks <- c()
  for (exp in min_exp:max_exp) {
    breaks <- c(breaks, multipliers * 10^exp)
  }

  # Keep only those within the axis range
  breaks <- breaks[breaks >= axis_min & breaks <= axis_max]

  return(breaks)
}

# Export figures and tables
export_plots <- function(
  specs,
  out_dir = "/Users/Shared/Dropbox/mpa-outcomes/paper/figures",
  dpi = 300,
  bg = "white"
) {
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  for (s in specs) {
    ggplot2::ggsave(
      filename = file.path(out_dir, s$file),
      plot = s$plot,
      width = s$w,
      height = s$h,
      units = s$units %||% "in",
      dpi = dpi,
      bg = bg,
      device = s$device %||% NULL
    )
  }
  invisible(TRUE)
}

export_tables_to_csv <- function(
  named_tables,
  out_dir = "/Users/Shared/Dropbox/mpa-outcomes/paper/tables"
) {
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  paths <- character(length(named_tables))
  for (i in seq_along(named_tables)) {
    nm <- names(named_tables)[i]
    tbl <- named_tables[[i]]
    tbl <- tbl |>
      dplyr::mutate(dplyr::across(where(is.factor), as.character))
    path <- file.path(out_dir, paste0("tbl-", nm, ".csv"))
    readr::write_csv(tbl, path)
    paths[i] <- path
  }
  invisible(paths)
}

## Read Validation outputs ----

generate_loglike_validation_output <- function(
  displace_validation_outputs_path,
  updated_implicit_sp_inputs,
  implicit_ssp = c("EOJ", "OTH")
) {
  # List all matching files
  baseline_loglike_sim_files <- list.files(
    path = displace_validation_outputs_path,
    pattern = "^loglike_simu[0-9]+\\.dat$",
    full.names = TRUE
  )

  idx_spp <- updated_implicit_sp_inputs$updated_table_spp |> pull(idx) |> max()
  idx_exp_spp <- idx_spp -
    updated_implicit_sp_inputs$updated_table_spp |>
      filter(spp %in% implicit_ssp) |>
      nrow()
  # idx_spp <- 3
  # id_exp_spp <- 3

  column_names <- c(
    'tstep_dep',
    'tstep_arr',
    'reason_back',
    'cumsteaming',
    'idx_node',
    'idx_vessel',
    'VE_REF',
    'timeatsea',
    'fuelcons',
    'traveled_dist',
    paste('pop.', 0:idx_spp, sep = ''),
    "freq_metiers",
    "revenue",
    "rev_from_av_prices",
    "rev_explicit_from_av_prices",
    "fuelcost",
    "vpuf",
    "gav",
    "gradva",
    "sweptr",
    "revpersweptarea",
    paste('disc.', 0:idx_exp_spp, sep = ''),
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
    "NetPresentValue",
    "numTrips"
  )

  # Define explicit column types to ensure consistency across files
  column_classes <- c(
    'integer', # tstep_dep
    'integer', # tstep_arr
    'integer', # reason_back
    'integer', # cumsteaming
    'integer', # idx_node
    'integer', # idx_vessel
    'character', # VE_REF
    'integer', # timeatsea
    'integer', # fuelcons
    'integer', # traveled_dist
    rep('numeric', idx_spp + 1), # pop.0 .. pop.idx_spp
    'character', # freq_metiers
    'integer', # revenue
    'integer', # rev_from_av_prices
    'integer', # rev_explicit_from_av_prices
    'integer', # fuelcost
    'integer', # vpuf
    'integer', # gav
    'integer', # gradva
    'integer', # sweptr
    'numeric', # revpersweptarea
    rep('numeric', idx_exp_spp + 1), # disc.0 .. disc.idx_exp_spp
    'integer', # GVA
    'numeric', # GVAPerRevenue
    'integer', # LabourSurplus
    'integer', # GrossProfit
    'integer', # NetProfit
    'numeric', # NetProfitMargin
    'numeric', # GVAPerFTE
    'integer', # RoFTA
    'integer', # BER
    'numeric', # CRBER
    'integer', # NetPresentValue
    'integer' # numTrips
  )

  # Read all files and bind into one dataframe
  baseline_loglike_sim <- baseline_loglike_sim_files |>
    purrr::map(\(f) {
      sim_label <- stringr::str_extract(f, "simu\\d+")
      read.table(
        f,
        header = FALSE,
        col.names = column_names,
        colClasses = column_classes,
        na.strings = c("-", "NA", "N/A", "")
      ) |>
        dplyr::mutate(simulation = sim_label)
    }) |>
    dplyr::bind_rows()

  # Some simulations may have been shut off early.
  # Here we identify any that did not run for the full time series and exclude them.
  error_simu <- baseline_loglike_sim |>
    group_by(simulation) |>
    summarise(last_tstep = last(tstep_arr)) |>
    ungroup() |>
    mutate(
      is_off = is.na(last_tstep) |
        abs(last_tstep - max(last_tstep, na.rm = TRUE)) >= 4000
    ) |>
    filter(is_off) |>
    pull(simulation)

  baseline_loglike_sim <- baseline_loglike_sim |>
    filter(!simulation %in% error_simu)

  return(baseline_loglike_sim)
}


generate_vmslike_validation_output <- function(
  displace_validation_outputs_path
) {
  vmslike_sim_files <- list.files(
    path = displace_validation_outputs_path,
    pattern = "^vmslike_simu[0-9]+\\.dat$",
    full.names = TRUE
  )

  column_names <- c(
    'tstep',
    'VE_REF',
    'tstep_dep',
    'x',
    'y',
    'course',
    'cum_fuel',
    'SI_STATE' # 1 = fishing, 2 = steaming, 3 = arriving to port
  )

  # Read all files and bind into one dataframe
  vmslike_sim <- vmslike_sim_files |>
    purrr::map(\(f) {
      sim_label <- stringr::str_extract(f, "simu\\d+")
      read.table(f, header = FALSE, col.names = column_names) |>
        dplyr::mutate(simulation = sim_label)
    }) |>
    dplyr::bind_rows()

  # Some simulations may have been shut off early.
  # Here we identify any that did not run for the full time series and exclude them.
  error_simu <- vmslike_sim |>
    group_by(simulation) |>
    summarise(last_tstep = last(tstep)) |>
    ungroup() |>
    mutate(
      is_off = is.na(last_tstep) |
        abs(last_tstep - max(last_tstep, na.rm = TRUE)) >= 4000
    ) |>
    filter(is_off) |>
    pull(simulation)

  vmslike_sim <- vmslike_sim |>
    filter(!simulation %in% error_simu)

  return(vmslike_sim)
}

## Generate validation objects ----

### Observation aggregators (run in pipeline 01) ----
# The raw VMS+fish-ticket merge (filtered_vmstix_data) is confidential at the
# ping/trip/vessel level. Pipeline 01 reduces it into these small, aggregated
# objects so pipeline 02 never needs to load the raw merge.

generate_obs_validation_metrics <- function(
  filtered_vmstix_data,
  vessels_id_mapping
) {
  tix <- filtered_vmstix_data$filtered_tix_data_from_merge |>
    dplyr::distinct() |>
    dplyr::filter(vesselid %in% vessels_id_mapping$vesselid)
  vms <- filtered_vmstix_data$filtered_matched_vmstix |>
    dplyr::filter(vesselid %in% vessels_id_mapping$vesselid)

  tibble::tibble(
    numTrips = dplyr::n_distinct(tix$landingreceiptnum),
    total_catch = sum(tix$lbs, na.rm = TRUE) * 0.453592,
    timeatsea = sum(vms$tmdiff_hr, na.rm = TRUE),
    traveled_dist = sum(vms$segment_dist, na.rm = TRUE) / 1000,
    fishingtime = sum(vms$tmdiff_hr[vms$fishingornot == "fish"], na.rm = TRUE)
  )
}

generate_obs_lease_fe <- function(
  filtered_vmstix_data,
  closure_areas_file
) {
  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(.groups = "drop")

  filtered_merge_oi <- filtered_vmstix_data$filtered_matched_vmstix |>
    dplyr::filter(fishingornot == "fish")

  vms_points <- filtered_merge_oi |>
    dplyr::distinct(
      docnum,
      longitude,
      latitude,
      tmdiff_hr,
      vessel_doc_tripno
    ) |>
    sf::st_as_sf(
      coords = c("longitude", "latitude"),
      crs = 4326,
      remove = FALSE
    )

  int <- sf::st_intersection(vms_points, closure_areas_sf) |>
    suppressWarnings() |>
    suppressMessages() |>
    sf::st_drop_geometry()

  obs_total_cumhours <- sum(filtered_merge_oi$tmdiff_hr, na.rm = TRUE)

  lease_fe_obs <- int |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(obs_fe = sum(tmdiff_hr), .groups = "drop") |>
    dplyr::mutate(obs_fe_pct = obs_fe / obs_total_cumhours * 100)

  list(
    lease_fe_obs = lease_fe_obs,
    obs_total_cumhours = obs_total_cumhours
  )
}

generate_obs_effort_by_VesselId <- function(
  filtered_vmstix_data,
  vessels_id_mapping
) {
  filtered_vmstix_data$filtered_matched_vmstix |>
    dplyr::filter(vesselid %in% vessels_id_mapping$vesselid) |>
    dplyr::filter(fishingornot == "fish") |>
    dplyr::distinct(
      vesselid,
      landingreceiptnum,
      VMS_RECNO,
      date.time,
      tmdiff_hr
    ) |>
    dplyr::group_by(vesselid) |>
    dplyr::summarise(
      fishingtime = sum(tmdiff_hr, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(vessels_id_mapping, by = "vesselid") |>
    dplyr::group_by(VesselId) |>
    dplyr::summarise(
      fishingtime = sum(fishingtime, na.rm = TRUE),
      .groups = "drop"
    )
}

generate_obs_landings_by_VesselId <- function(
  filtered_vmstix_data,
  vessels_id_mapping
) {
  filtered_vmstix_data$filtered_tix_data_from_merge |>
    dplyr::filter(vesselid %in% vessels_id_mapping$vesselid) |>
    dplyr::mutate(kg = lbs * 0.453592) |>
    dplyr::group_by(vesselid) |>
    dplyr::summarise(catch_kg = sum(kg, na.rm = TRUE), .groups = "drop") |>
    dplyr::left_join(vessels_id_mapping, by = "vesselid") |>
    dplyr::group_by(VesselId) |>
    dplyr::summarise(catch_kg = sum(catch_kg, na.rm = TRUE), .groups = "drop")
}

generate_obs_landings_by_species <- function(
  filtered_vmstix_data,
  vessels_id_mapping,
  explicit_sp = c("sablefish", "dover", "thornyhead")
) {
  pattern_sp <- paste(explicit_sp, collapse = "|")

  filtered_vmstix_data$filtered_tix_data_from_merge |>
    dplyr::semi_join(
      vessels_id_mapping |> dplyr::distinct(vesselid),
      by = "vesselid"
    ) |>
    dplyr::mutate(
      kg = lbs * 0.453592,
      species = tolower(species)
    ) |>
    dplyr::group_by(species) |>
    dplyr::summarise(kg = sum(kg, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      sp_type = dplyr::if_else(
        grepl(pattern_sp, species, ignore.case = TRUE),
        "explicit_sp",
        "implicit_sp"
      )
    )
}

# Revenue share of the DTS focal species (sablefish, dover sole, thornyhead)
# against (a) the full groundfish complex and (b) total fish-ticket revenue,
# computed from raw fish-ticket records. Species names are matched with
# order-agnostic word-level lookaheads so e.g. "sole dover" matches "DOVER SOLE".
generate_groundfish_revenue_shares <- function(
  raw_tix_data_2011_2023,
  groundfish_species = c(
    "leopard shark",
    "sanddabs",
    "flounder starry",
    "flounder unspecified",
    "turbot",
    "sole bigmouth",
    "sole rock",
    "sole fantail",
    "sole sand",
    "sole english",
    "sole butter",
    "sole tongue",
    "halibut california",
    "cabezon",
    "scorpionfish",
    "staghorn sculpin",
    "yellowchin sculpin",
    "lingcod",
    "sole petrale",
    "halibut pacific",
    "north pacific hake",
    "flounder arrowtooth",
    "rockfish",
    "sablefish",
    "spiny dogfish",
    "sole dover",
    "sole rex",
    "thornyhead"
  ), # Goudnfish list based on Wang et al. (2024) (available in CDFW_process4match.R)
  focal_species = c("sablefish", "sole dover", "thornyhead")
) {
  make_pattern <- function(entries) {
    parts <- vapply(
      strsplit(entries, "\\s+"),
      function(words) {
        paste0("(?:", paste0("(?=.*", words, ")", collapse = ""), ".+)")
      },
      character(1)
    )
    paste(parts, collapse = "|")
  }

  pattern_all <- make_pattern(groundfish_species)
  pattern_focal <- make_pattern(focal_species)

  matched_groundfish_species <- raw_tix_data_2011_2023 |>
    dplyr::filter(grepl(
      pattern_all,
      SpeciesName,
      ignore.case = TRUE,
      perl = TRUE
    )) |>
    dplyr::distinct(SpeciesName) |>
    dplyr::arrange(SpeciesName)

  matched_focal_species <- raw_tix_data_2011_2023 |>
    dplyr::filter(grepl(
      pattern_focal,
      SpeciesName,
      ignore.case = TRUE,
      perl = TRUE
    )) |>
    dplyr::distinct(SpeciesName) |>
    dplyr::arrange(SpeciesName)

  summary <- raw_tix_data_2011_2023 |>
    dplyr::summarise(
      total_rev = sum(TotalPrice, na.rm = TRUE),
      groundfish_rev = sum(
        TotalPrice[grepl(
          pattern_all,
          SpeciesName,
          ignore.case = TRUE,
          perl = TRUE
        )],
        na.rm = TRUE
      ),
      focal_rev = sum(
        TotalPrice[grepl(
          pattern_focal,
          SpeciesName,
          ignore.case = TRUE,
          perl = TRUE
        )],
        na.rm = TRUE
      ),
      pct_of_total = 100 * focal_rev / total_rev,
      pct_of_groundfish = 100 * focal_rev / groundfish_rev
    )

  list(
    matched_groundfish_species = matched_groundfish_species,
    matched_focal_species = matched_focal_species,
    summary = summary
  )
}

# DTS-fishing partitioning numbers cited in the paper:
#   $main_text   pounds and % of DTS catch in three categories (directed DTS
#                fishing by DTS vessels, non-directed DTS fishing by DTS
#                vessels, DTS catch by non-DTS vessels).
#   $supplement  metier-level stats (n_trips_dts_other, % total catch in
#                dts_other, % DTS catch in non-DTS trawl, % DTS catch in
#                other non-DTS metiers).
compute_dts_paragraph_numbers <- function(
  dts_other_metier_summary,
  selection_oi_from_tix_2011_2023,
  raw_tix_data_2011_2023
) {
  dts_species <- c(
    "Sablefish",
    "Sole  Dover",
    "Thornyhead  longspine",
    "Thornyhead  shortspine",
    "Thornyheads"
  )

  s <- dts_other_metier_summary
  cm <- s$catch_dts_vs_non_dts
  pm <- s$pct_catch_by_metier

  lbs_directed <- sum(cm$total_lbs[grepl("^dts_", cm$metier)])
  lbs_non_directed <- sum(cm$total_lbs[grepl("^non_dts_", cm$metier)])

  lbs_non_dts_vsl <- raw_tix_data_2011_2023 |>
    dplyr::filter(
      !VesselID %in% selection_oi_from_tix_2011_2023$vessels_oi,
      SpeciesName %in% dts_species
    ) |>
    dplyr::summarise(lbs = sum(Pounds, na.rm = TRUE)) |>
    dplyr::pull(lbs)

  total_lbs <- lbs_directed + lbs_non_directed + lbs_non_dts_vsl

  main_text_table <- tibble::tibble(
    category = c(
      "Directed DTS fishing by DTS vessels",
      "Non-directed DTS fishing by DTS vessels",
      "DTS catch by non-DTS vessels"
    ),
    total_lbs = c(lbs_directed, lbs_non_directed, lbs_non_dts_vsl),
    pct_of_dts_catch = 100 * total_lbs / total_lbs |> sum()
  )

  supp_table <- tibble::tibble(
    metric = c(
      "n_trips_dts_other",
      "pct_total_catch_dts_other",
      "pct_dts_catch_non_dts_trawl",
      "pct_dts_catch_other_non_dts_metiers"
    ),
    value = c(
      s$n_trips_dts_other,
      pm |> dplyr::filter(metier == "dts_other") |> dplyr::pull(pct),
      cm |> dplyr::filter(metier == "non_dts_trawl") |> dplyr::pull(pct),
      cm |>
        dplyr::filter(
          metier %in%
            c(
              "non_dts_longline",
              "non_dts_trap",
              "non_dts_other"
            )
        ) |>
        dplyr::summarise(pct = sum(pct)) |>
        dplyr::pull(pct)
    ),
    unit = c("trips", "% of total catch", "% of DTS catch", "% of DTS catch")
  )

  list(
    main_text = main_text_table,
    supplement = supp_table
  )
}

# Observed-data fleet and per-port revenue contribution of trips that fished
# inside the lease areas. Mirrors assess_fishing_within_leases (whole-ticket
# attribution: a trip's full ex-vessel revenue counts when any VMS fishing
# ping falls inside the polygon), but reports revenue and adds a port
# breakdown via the port_grouping crosswalk.
#
# Produces the numbers backing the paragraph e.g.
#   "Only X% / Y% of fleetwide fishing revenues were associated with trips
#    that fished within the Humboldt and Morro Bay lease areas, respectively.
#    No individual port relied on trips fishing in the combined lease areas
#    for more than Z% of its revenues."
compute_lease_revenue_paragraph_numbers <- function(
  filtered_vmstix_data_2011_2023,
  closure_areas_file,
  port_grouping
) {
  vms <- filtered_vmstix_data_2011_2023$filtered_matched_vmstix
  tix <- filtered_vmstix_data_2011_2023$filtered_tix_data_from_merge

  lease_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        .data$PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(.groups = "drop") |>
    sf::st_transform(crs = 4326)

  # Trip-level revenue summed across species rows, plus the pre-assigned
  # primary port id (main_portid is portid grouped to the nearest primary).
  trip_rev <- tix |>
    dplyr::group_by(.data$landingreceiptnum, .data$main_portid) |>
    dplyr::summarise(trip_rev = sum(.data$rev, na.rm = TRUE), .groups = "drop")

  # Flag each trip with whether any fishing ping fell inside each lease area.
  vmstix_sf <- vms |>
    dplyr::filter(.data$fishingornot == "fish") |>
    dplyr::distinct(.data$landingreceiptnum, .data$latitude, .data$longitude) |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326)

  trips_in_lease <- vmstix_sf |>
    sf::st_join(lease_areas_sf, join = sf::st_within, left = FALSE) |>
    sf::st_drop_geometry() |>
    dplyr::distinct(.data$landingreceiptnum, .data$lease_area)

  humboldt_trips <- trips_in_lease$landingreceiptnum[
    trips_in_lease$lease_area == "Humboldt"
  ]
  morrobay_trips <- trips_in_lease$landingreceiptnum[
    trips_in_lease$lease_area == "Morro Bay"
  ]

  trip_flags <- trip_rev |>
    dplyr::mutate(
      in_humboldt = .data$landingreceiptnum %in% humboldt_trips,
      in_morrobay = .data$landingreceiptnum %in% morrobay_trips,
      in_any_lease = .data$in_humboldt | .data$in_morrobay
    )

  total_rev <- sum(trip_flags$trip_rev, na.rm = TRUE)

  fleet_revenue_shares <- tibble::tibble(
    lease_area = c("Humboldt", "Morro Bay", "Combined"),
    rev_in_lease = c(
      sum(trip_flags$trip_rev[trip_flags$in_humboldt], na.rm = TRUE),
      sum(trip_flags$trip_rev[trip_flags$in_morrobay], na.rm = TRUE),
      sum(trip_flags$trip_rev[trip_flags$in_any_lease], na.rm = TRUE)
    ),
    total_fleet_rev = total_rev
  ) |>
    dplyr::mutate(
      pct_of_fleet_rev = 100 * .data$rev_in_lease / .data$total_fleet_rev
    )

  # main_portid is the primary port id; resolve its label via the crosswalk.
  port_primary <- port_grouping$port_xwalk_df |>
    dplyr::distinct(
      main_portid = .data$nearest_primary_id,
      .data$primary_port_name
    )

  trip_flags_port <- trip_flags |>
    dplyr::left_join(port_primary, by = "main_portid") |>
    dplyr::filter(!is.na(.data$primary_port_name))

  port_revenue_shares <- trip_flags_port |>
    dplyr::group_by(.data$primary_port_name) |>
    dplyr::summarise(
      port_total_rev = sum(.data$trip_rev, na.rm = TRUE),
      rev_in_humboldt = sum(.data$trip_rev[.data$in_humboldt], na.rm = TRUE),
      rev_in_morrobay = sum(.data$trip_rev[.data$in_morrobay], na.rm = TRUE),
      rev_in_combined = sum(.data$trip_rev[.data$in_any_lease], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      pct_of_port_rev_humboldt = 100 *
        .data$rev_in_humboldt /
        .data$port_total_rev,
      pct_of_port_rev_morrobay = 100 *
        .data$rev_in_morrobay /
        .data$port_total_rev,
      pct_of_port_rev_combined = 100 *
        .data$rev_in_combined /
        .data$port_total_rev
    ) |>
    dplyr::arrange(dplyr::desc(.data$pct_of_port_rev_combined))

  list(
    fleet_revenue_shares = fleet_revenue_shares,
    port_revenue_shares = port_revenue_shares
  )
}

# Per-lease, per-port, and per-vessel revenue contribution computed from the
# matched VMS/fish-ticket object (rev_all is a " ::: "-delimited string of
# species-level revenues). Returns fleet-wide pct of revenue from trips inside
# each lease area, plus the single top-reliance port and vessel.
#
# proportional_effort = FALSE (default): a ticket counts its FULL revenue toward
#   a lease if any fishing ping for that trip falls inside the lease polygon.
# proportional_effort = TRUE: per ticket × lease, revenue is allocated by the
#   share of fishing TIME inside that lease (sum of tmdiff_hr for fishing pings
#   inside the lease / sum of tmdiff_hr for all fishing pings on the trip).
compute_matched_vmstix_lease_port_reliance <- function(
  matched_vmstix_2011_2023,
  closure_areas_file,
  port_grouping,
  proportional_effort = FALSE
) {
  port_lookup <- port_grouping$port_xwalk_df |>
    dplyr::distinct(.data$portid, .data$portname, .data$primary_port_name)

  lease_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        .data$PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(.data$lease_area) |>
    dplyr::summarise(.groups = "drop") |>
    sf::st_transform(crs = 4326)

  receipt_meta <- matched_vmstix_2011_2023 |>
    dplyr::distinct(
      .data$landingreceiptnum,
      .data$rev_all,
      .data$portid,
      .data$vesselid,
      .data$vessel_name
    ) |>
    dplyr::left_join(port_lookup, by = "portid") |>
    dplyr::mutate(
      rev = purrr::map_dbl(
        stringr::str_split(.data$rev_all, " ::: "),
        \(x) sum(suppressWarnings(as.numeric(x)), na.rm = TRUE)
      )
    )

  fishing_pings <- matched_vmstix_2011_2023 |>
    dplyr::filter(.data$fishingornot == "fish") |>
    dplyr::select(
      "landingreceiptnum",
      "latitude",
      "longitude",
      "tmdiff_hr"
    )

  fishtime_total <- fishing_pings |>
    dplyr::group_by(.data$landingreceiptnum) |>
    dplyr::summarise(
      fishtime_total = sum(.data$tmdiff_hr, na.rm = TRUE),
      .groups = "drop"
    )

  pings_in_lease <- fishing_pings |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    sf::st_join(lease_areas_sf, join = sf::st_within, left = FALSE) |>
    sf::st_drop_geometry()

  # Per-ticket × lease share of fishing TIME inside that lease.
  ticket_lease_share <- pings_in_lease |>
    dplyr::group_by(.data$landingreceiptnum, .data$lease_area) |>
    dplyr::summarise(
      fishtime_in_lease = sum(.data$tmdiff_hr, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(fishtime_total, by = "landingreceiptnum") |>
    dplyr::mutate(share = .data$fishtime_in_lease / .data$fishtime_total)

  # Weight applied to each ticket × lease pair when attributing revenue to a
  # lease: the effort share when proportional_effort = TRUE, else 1 (i.e. the
  # full ticket revenue counts as long as any ping is inside).
  ticket_lease_weight <- ticket_lease_share |>
    dplyr::mutate(
      weight = if (proportional_effort) .data$share else 1
    ) |>
    dplyr::select("landingreceiptnum", "lease_area", "weight")

  receipt_meta <- receipt_meta |>
    dplyr::mutate(
      in_lease = .data$landingreceiptnum %in%
        ticket_lease_weight$landingreceiptnum
    )

  fleetwide_rev <- sum(receipt_meta$rev, na.rm = TRUE)

  pct_by_lease <- ticket_lease_weight |>
    dplyr::left_join(
      receipt_meta |> dplyr::select("landingreceiptnum", "rev"),
      by = "landingreceiptnum"
    ) |>
    dplyr::group_by(.data$lease_area) |>
    dplyr::summarise(
      rev_in_lease = sum(.data$rev * .data$weight, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(pct_fleetwide = 100 * .data$rev_in_lease / fleetwide_rev)

  # Per-ticket attributed revenue across all leases (a ticket with effort in
  # both leases contributes from both). Used as the "lease_rev" numerator for
  # port- and vessel-level reliance.
  ticket_attributed <- ticket_lease_weight |>
    dplyr::left_join(
      receipt_meta |> dplyr::select("landingreceiptnum", "rev"),
      by = "landingreceiptnum"
    ) |>
    dplyr::group_by(.data$landingreceiptnum) |>
    dplyr::summarise(
      lease_rev = sum(.data$rev * .data$weight, na.rm = TRUE),
      .groups = "drop"
    )

  receipt_meta <- receipt_meta |>
    dplyr::left_join(ticket_attributed, by = "landingreceiptnum") |>
    dplyr::mutate(lease_rev = tidyr::replace_na(.data$lease_rev, 0))

  port_reliance <- receipt_meta |>
    dplyr::group_by(.data$portname, .data$primary_port_name) |>
    dplyr::summarise(
      total_rev = sum(.data$rev, na.rm = TRUE),
      lease_rev = sum(.data$lease_rev, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(pct = 100 * .data$lease_rev / .data$total_rev) |>
    dplyr::arrange(dplyr::desc(.data$pct))

  vessel_reliance <- receipt_meta |>
    dplyr::group_by(.data$vesselid, .data$vessel_name) |>
    dplyr::summarise(
      total_rev = sum(.data$rev, na.rm = TRUE),
      lease_rev = sum(.data$lease_rev, na.rm = TRUE),
      main_port = .data$portname[which.max(
        tabulate(match(.data$portname, unique(.data$portname)))
      )],
      .groups = "drop"
    ) |>
    dplyr::mutate(pct = 100 * .data$lease_rev / .data$total_rev) |>
    dplyr::arrange(dplyr::desc(.data$pct))

  list(
    pct_by_lease = pct_by_lease,
    max_port_pct = head(port_reliance, 1),
    max_vessel_pct = head(vessel_reliance, 1)
  )
}

### Validation summary table ----
generate_validation_summary_table <- function(
  loglike_validation_output,
  vmslike_validation_output,
  obs_validation_metrics,
  conf_level = 0.95,
  normality_alpha = 0.05,
  include_normality_p = FALSE
) {
  # Helper: t-based CI for the MEAN
  mean_t_ci <- function(x, conf = 0.95) {
    x <- x[is.finite(x)]
    n <- length(x)
    m <- mean(x)
    s <- stats::sd(x)
    se <- s / sqrt(n)
    alpha <- 1 - conf
    tcrit <- stats::qt(1 - alpha / 2, df = n - 1)

    tibble::tibble(
      n = n,
      mean = m,
      sd = s,
      se = se,
      ci_lower = m - tcrit * se,
      ci_upper = m + tcrit * se
    )
  }

  # Helper: Shapiro-Wilk normality flag on replicate-level values
  normality_flag <- function(x, alpha = 0.05) {
    x <- x[is.finite(x)]
    n <- length(x)
    p <- stats::shapiro.test(x)$p.value

    tibble::tibble(
      n = n,
      shapiro_p = p,
      normal = if (!is.na(p)) p > alpha else NA
    )
  }

  # ----------------------------
  # Simulated data (replicate-level)
  # ----------------------------
  loglike <- loglike_validation_output
  vmslike <- vmslike_validation_output

  # vmslike: one value per simulation replicate
  vmslike_by_sim <- vmslike |>
    dplyr::mutate(tdiff_h = 1) |>
    dplyr::group_by(simulation) |>
    dplyr::summarise(
      fishingtimevms = sum(
        dplyr::if_else(SI_STATE == 1, tdiff_h, 0),
        na.rm = TRUE
      ),
      timeatseavms = sum(
        dplyr::if_else(SI_STATE %in% c(1, 2), tdiff_h, 0),
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  # loglike: aggregate per vessel×simulation then per simulation
  sim_by_sim <- loglike |>
    dplyr::mutate(
      total_catch = rowSums(
        dplyr::across(dplyr::starts_with("pop")),
        na.rm = TRUE
      )
    ) |>
    dplyr::group_by(VE_REF, simulation) |>
    dplyr::summarise(
      timeatsea = sum(timeatsea, na.rm = TRUE),
      steamtime = sum(cumsteaming, na.rm = TRUE),
      fishingtime = timeatsea - steamtime,
      total_catch = sum(total_catch, na.rm = TRUE) / 1000,
      numTrips = dplyr::last(numTrips |> stats::na.omit()),
      traveled_dist = sum(traveled_dist, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(simulation) |>
    dplyr::summarise(
      fishingtime = sum(fishingtime, na.rm = TRUE),
      total_catch = sum(total_catch, na.rm = TRUE),
      numTrips = sum(numTrips, na.rm = TRUE),
      timeatsea = sum(timeatsea, na.rm = TRUE),
      traveled_dist = sum(traveled_dist, na.rm = TRUE),
      .groups = "drop"
    )

  # Combine replicate-level metrics for CI + normality checks
  rep_wide <- dplyr::full_join(sim_by_sim, vmslike_by_sim, by = "simulation")

  metric_map <- c(
    fishingtime = "Fishing time (h) (loglike)",
    fishingtimevms = "Fishing time (h) (vmslike)",
    total_catch = "Total catch (mt)",
    numTrips = "Number of trips",
    timeatsea = "Time at sea (h) (loglike)",
    timeatseavms = "Time at sea (h) (vmslike)",
    traveled_dist = "Distance traveled (km)"
  )

  rep_long <- rep_wide |>
    tidyr::pivot_longer(
      cols = -simulation,
      names_to = "variable",
      values_to = "value"
    )

  # CI (t-based) per metric
  sim_ci_tbl <- rep_long |>
    dplyr::group_by(variable) |>
    dplyr::group_modify(~ mean_t_ci(.x$value, conf = conf_level)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      Metric = dplyr::recode(variable, !!!metric_map),
      simulation_mean = mean,
      simulation_ci_lower = ci_lower,
      simulation_ci_upper = ci_upper,
      simulation_ci_halfwidth = (ci_upper - ci_lower) / 2,
      simulation_ci_halfwidth_pct = 100 *
        simulation_ci_halfwidth /
        simulation_mean
    ) |>
    dplyr::select(
      Metric,
      n,
      simulation_mean,
      simulation_ci_lower,
      simulation_ci_upper,
      simulation_ci_halfwidth,
      simulation_ci_halfwidth_pct
    )

  # Normality per metric (Shapiro-Wilk on replicate-level values)
  normality_tbl <- rep_long |>
    dplyr::group_by(variable) |>
    dplyr::group_modify(~ normality_flag(.x$value, alpha = normality_alpha)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      Metric = dplyr::recode(variable, !!!metric_map),
      Normality = dplyr::case_when(
        is.na(normal) ~ "NA",
        normal ~ "Yes",
        TRUE ~ "No"
      )
    ) |>
    dplyr::select(Metric, Normality, shapiro_p)

  # Merge CI + normality
  sim_summary_table <- sim_ci_tbl |>
    dplyr::left_join(normality_tbl, by = "Metric")

  # ----------------------------
  # Observed data (pre-aggregated in pipeline 01)
  # ----------------------------
  obs_summary_table <- data.frame(
    Metric = unname(metric_map),
    Observed = c(
      obs_validation_metrics$fishingtime,
      obs_validation_metrics$fishingtime,
      obs_validation_metrics$total_catch / 1000,
      obs_validation_metrics$numTrips,
      obs_validation_metrics$timeatsea,
      obs_validation_metrics$timeatsea,
      obs_validation_metrics$traveled_dist
    )
  )

  # ----------------------------
  # Final output table
  # ----------------------------
  out <- obs_summary_table |>
    dplyr::left_join(sim_summary_table, by = "Metric") |>
    dplyr::mutate(
      percent_diff = round(((simulation_mean - Observed) / Observed) * 100, 1),
      percent_diff_ci = round((simulation_ci_halfwidth / Observed) * 100, 1),

      Observed_fmt = formatC(
        Observed,
        format = "f",
        big.mark = ",",
        digits = 0
      ),
      simulation_mean_fmt = formatC(
        simulation_mean,
        format = "f",
        big.mark = ",",
        digits = 0
      ),
      simulation_ci_halfwidth_fmt = formatC(
        simulation_ci_halfwidth,
        format = "f",
        big.mark = ",",
        digits = 0
      ),

      Simulated = sprintf(
        "%s \u00B1 %s",
        simulation_mean_fmt,
        simulation_ci_halfwidth_fmt
      ),
      Difference = sprintf("%.1f \u00B1 %.1f", percent_diff, percent_diff_ci)
    )

  if (include_normality_p) {
    out <- out |>
      dplyr::mutate(Normality_p = round(shapiro_p, 3)) |>
      dplyr::select(
        Metric,
        Observed = Observed_fmt,
        Simulated,
        Difference,
        Normality,
        Normality_p
      )
  } else {
    out <- out |>
      dplyr::select(
        Metric,
        Observed = Observed_fmt,
        Simulated,
        Difference
      )
  }

  return(list(
    summary_table_df = out
  ))
}


assess_fe_within_closures <- function(
  vmslike_validation_output,
  obs_lease_fe,
  closure_areas_file,
  conf_level = 0.95
) {
  # Helper: t-based CI for the MEAN (consistent with validation summary table)
  mean_t_ci <- function(x, conf = 0.95) {
    x <- x[is.finite(x)]
    n <- length(x)
    m <- mean(x)
    s <- stats::sd(x)
    se <- s / sqrt(n)
    alpha <- 1 - conf
    tcrit <- stats::qt(1 - alpha / 2, df = n - 1)

    tibble::tibble(
      n = n,
      mean = m,
      sd = s,
      se = se,
      ci_lower = m - tcrit * se,
      ci_upper = m + tcrit * se,
      ci_halfwidth = tcrit * se
    )
  }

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

  # ----------------------------
  # Observed FE (pre-aggregated in pipeline 01)
  # ----------------------------
  lease_fe_obs <- obs_lease_fe$lease_fe_obs

  # ----------------------------
  # DISPLACE simulation FE (from vmslike output)
  # ----------------------------

  # Filter to fishing points and convert to sf (each row = 1h effort)
  vmslike_fishing <- vmslike_validation_output |>
    filter(SI_STATE == 1) |>
    st_as_sf(coords = c("x", "y"), crs = 4326)

  # Total FE per simulation (number of fishing rows = total hours)
  total_fe_df <- vmslike_fishing |>
    st_drop_geometry() |>
    group_by(simulation) |>
    summarise(total_fe = n(), .groups = "drop")

  # Intersect fishing points with lease areas
  lease_fe_by_sim <- st_intersection(vmslike_fishing, closure_areas_sf) |>
    suppressWarnings() |>
    suppressMessages() |>
    st_drop_geometry() |>
    group_by(simulation, lease_area) |>
    summarise(fe_leases = n(), .groups = "drop") |>
    left_join(total_fe_df, by = "simulation") |>
    mutate(fe_pct = fe_leases / total_fe * 100)

  # ----------------------------
  # t-based CIs per lease area (replicate-level)
  # ----------------------------
  lease_fe_ci <- lease_fe_by_sim |>
    group_by(lease_area) |>
    dplyr::group_modify(
      ~ {
        abs_ci <- mean_t_ci(.x$fe_leases, conf = conf_level)
        pct_ci <- mean_t_ci(.x$fe_pct, conf = conf_level)
        tibble::tibble(
          n = abs_ci$n,
          mean_fe_abs = abs_ci$mean,
          ci_halfwidth_fe_abs = abs_ci$ci_halfwidth,
          mean_fe_pct = pct_ci$mean,
          ci_halfwidth_fe_pct = pct_ci$ci_halfwidth
        )
      }
    ) |>
    dplyr::ungroup()

  # ----------------------------
  # Final output table
  # ----------------------------
  lease_fe_summary <- lease_fe_ci |>
    left_join(lease_fe_obs, by = "lease_area") |>
    mutate(
      percent_diff = round(
        ((mean_fe_abs - obs_fe) / obs_fe) * 100,
        1
      ),
      percent_diff_ci = round(
        (ci_halfwidth_fe_abs / obs_fe) * 100,
        1
      ),

      fe_cumT_obs = sprintf(
        "%s h (%s%%)",
        formatC(obs_fe, format = "f", big.mark = ",", digits = 0),
        formatC(obs_fe_pct, format = "f", digits = 2)
      ),
      fe_cumT_sim = sprintf(
        "%s \u00B1 %s h (%s \u00B1 %s%%)",
        formatC(mean_fe_abs, format = "f", big.mark = ",", digits = 0),
        formatC(ci_halfwidth_fe_abs, format = "f", big.mark = ",", digits = 0),
        formatC(mean_fe_pct, format = "f", digits = 2),
        formatC(ci_halfwidth_fe_pct, format = "f", digits = 2)
      ),
      Difference = sprintf("%.1f \u00B1 %.1f", percent_diff, percent_diff_ci)
    ) |>
    dplyr::select(lease_area, fe_cumT_obs, fe_cumT_sim, Difference)

  return(lease_fe_summary)
}

### Validation fit plots ----

# ============================================================
# Plot function (single legend: species names show color+shape)
# ============================================================

generate_validation_fit_plots <- function(
  loglike_validation_output,
  vmslike_validation_output,
  obs_effort_by_VesselId,
  obs_landings_by_VesselId,
  obs_landings_by_species,
  explicit_sp = c('sablefish', 'dover', 'thornyhead')
) {
  # Inputs
  loglike <- loglike_validation_output
  vmslike <- vmslike_validation_output

  ### Vessel-specific fit ----
  # Helpers
  make_loglog_bin_fit_plot <- function(
    df,
    x_col,
    y_col,
    xlab,
    ylab,
    bins = 15,
    fill_limits = c(3, NA)
  ) {
    # Keep R^2 on raw scale despite representing data on log scale
    lm_model <- stats::lm(
      stats::as.formula(paste0(y_col, " ~ ", x_col)),
      data = df
    )
    r_squared <- summary(lm_model)$r.squared

    # Safety filter for plotting only
    plot_df <- df |>
      dplyr::filter(is.finite(.data[[x_col]]), is.finite(.data[[y_col]])) |>
      dplyr::filter(.data[[x_col]] > 0, .data[[y_col]] > 0)

    axis_limits <- range(
      plot_df[[x_col]],
      plot_df[[y_col]],
      na.rm = TRUE
    )
    axis_limits[1] <- max(axis_limits[1], 0.01)
    log_breaks <- get_log_breaks(axis_limits)

    # Dynamic discrete fill: exactly 5 evenly-spaced integer buckets. Extend
    # the upper limit to align with the last break so all 5 color blocks show
    # in the legend. Palette starts one shade darker than the default lightest.
    n_buckets <- 5
    step <- max(ceiling((fill_limits[2] - fill_limits[1]) / n_buckets), 1)
    fill_breaks <- seq(
      fill_limits[1],
      fill_limits[1] + n_buckets * step,
      by = step
    )
    scale_limits <- c(fill_limits[1], fill_breaks[length(fill_breaks)])
    fill_palette <- grDevices::colorRampPalette(
      RColorBrewer::brewer.pal(9, "Blues")[2:9]
    )(n_buckets)

    ggplot2::ggplot(
      plot_df,
      ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]])
    ) +
      ggplot2::geom_bin2d(
        bins = bins,
        ggplot2::aes(
          fill = ggplot2::after_stat(count),
          alpha = ggplot2::after_stat(ifelse(count < 3, 0, 1))
        )
      ) +
      ggplot2::scale_alpha_identity() +
      ggplot2::scale_fill_stepsn(
        colours = fill_palette,
        limits = scale_limits,
        na.value = "transparent",
        breaks = fill_breaks,
        name = "Count",
        guide = ggplot2::guide_coloursteps(
          direction = "horizontal",
          title.position = "top",
          title.hjust = 0.5,
          barwidth = grid::unit(2.2, "cm"),
          barheight = grid::unit(0.25, "cm")
        )
      ) +
      ggplot2::geom_smooth(
        method = "lm",
        linewidth = 0.5,
        color = "black",
        linetype = "solid",
        se = FALSE
      ) +
      ggplot2::geom_abline(
        slope = 1,
        intercept = 0,
        linetype = "dashed",
        color = "grey"
      ) +
      ggplot2::scale_x_log10(
        limits = axis_limits,
        breaks = log_breaks,
        labels = log_breaks
      ) +
      ggplot2::scale_y_log10(
        limits = axis_limits,
        breaks = log_breaks,
        labels = log_breaks
      ) +
      ggplot2::coord_fixed(ratio = 1, clip = "on") +
      ggplot2::labs(x = xlab, y = ylab) +
      ggplot2::annotate(
        "text",
        x = axis_limits[1],
        y = axis_limits[2],
        label = paste0("R² = ", round(r_squared, 2)),
        hjust = 0,
        size = 4
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.line = ggplot2::element_line(color = "black"),
        axis.ticks = ggplot2::element_line(color = "black"),
        axis.ticks.length = grid::unit(0.25, "cm"),
        legend.position = c(0.98, 0.02),
        legend.justification = c(1, 0),
        legend.background = ggplot2::element_rect(
          fill = scales::alpha("white", 0.7),
          color = NA
        ),
        legend.title = ggplot2::element_text(size = 8),
        legend.text = ggplot2::element_text(size = 7),
        legend.margin = ggplot2::margin(2, 4, 2, 4),
        axis.text.x = ggplot2::element_text(
          angle = 45,
          hjust = 1,
          vjust = 1,
          size = 7
        ),
        aspect.ratio = 1
      )
  }

  # =========================
  # 1) Fishing effort fit
  # =========================
  sim_effort_vessel <- vmslike |>
    dplyr::filter(SI_STATE == 1) |>
    dplyr::mutate(tdiff_h = 1) |> # Each row represents a tstep which is equivalent to 1 hour
    dplyr::group_by(VE_REF, simulation) |>
    dplyr::summarise(fishingtime = sum(tdiff_h), .groups = "drop") |>
    dplyr::group_by(VE_REF) |>
    dplyr::summarise(fishingtime = mean(fishingtime), .groups = "drop") |>
    dplyr::rename(VesselId = VE_REF)

  # Observed effort per VesselId (pre-aggregated in pipeline 01)
  # Express as annual averages over the 13-year simulation period.
  combined_effort <- sim_effort_vessel |>
    dplyr::left_join(
      obs_effort_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      fishingtime_sim = fishingtime_sim / 13,
      fishingtime_obs = fishingtime_obs / 13
    )

  # =========================
  # 2) Landings fit (data prep before plotting so we can share fill limits with panel A)
  # =========================
  sim_landings_vessel <- loglike |>
    dplyr::mutate(
      total_catch = rowSums(
        dplyr::across(dplyr::starts_with("pop")),
        na.rm = TRUE
      )
    ) |>
    dplyr::group_by(VE_REF, simulation) |>
    dplyr::summarise(
      catch_kg = sum(total_catch, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(VE_REF) |>
    dplyr::summarise(
      catch_kg = mean(catch_kg, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::rename(VesselId = VE_REF)

  # Observed landings per VesselId (pre-aggregated in pipeline 01)
  # Express as annual averages over the 13-year simulation period.
  combined_landings <- sim_landings_vessel |>
    dplyr::left_join(
      obs_landings_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      tons_sim = (catch_kg_sim / 1000) / 13,
      tons_obs = (catch_kg_obs / 1000) / 13
    )

  # Compute a shared upper fill limit so panels A and B use identical color steps
  max_bin_count <- function(df, x_col, y_col, bins) {
    plot_df <- df |>
      dplyr::filter(
        is.finite(.data[[x_col]]),
        is.finite(.data[[y_col]]),
        .data[[x_col]] > 0,
        .data[[y_col]] > 0
      )
    p <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]])
    ) +
      ggplot2::geom_bin2d(bins = bins) +
      ggplot2::scale_x_log10() +
      ggplot2::scale_y_log10()
    suppressWarnings(suppressMessages(
      max(ggplot2::ggplot_build(p)$data[[1]]$count, na.rm = TRUE)
    ))
  }

  shared_max <- max(
    max_bin_count(combined_effort, "fishingtime_obs", "fishingtime_sim", 15),
    max_bin_count(combined_landings, "tons_obs", "tons_sim", 20)
  )
  shared_fill_limits <- c(3, shared_max)

  vessel_fe_plot_rule3 <- make_loglog_bin_fit_plot(
    df = combined_effort,
    x_col = "fishingtime_obs",
    y_col = "fishingtime_sim",
    xlab = "Observed average annual fishing effort (h)",
    ylab = "Simulated average annual fishing effort (h)",
    bins = 15,
    fill_limits = shared_fill_limits
  )

  vessel_landings_plot_rule3 <- make_loglog_bin_fit_plot(
    df = combined_landings,
    x_col = "tons_obs",
    y_col = "tons_sim",
    xlab = "Observed average annual landings (mt)",
    ylab = "Simulated average annual landings (mt)",
    bins = 20,
    fill_limits = shared_fill_limits
  )

  # =========================
  # Total landings fit ----
  # =========================
  pattern_sp <- paste(explicit_sp, collapse = "|")

  # Helpers (log-scale limits)
  round_up_nice <- function(x) {
    base <- 10^floor(log10(x))
    ceiling(x / base) * base
  }
  round_down_nice <- function(x) {
    base <- 10^floor(log10(x))
    floor(x / base) * base
  }

  # --- Simulated landings (totals) ---
  sim_species_map <- c(
    "pop.0" = "sablefish",
    "pop.1" = "sole  dover",
    "pop.2" = "thornyhead  longspine",
    "pop.3" = "thornyhead  shortspine",
    "pop.4" = "sole  petrale",
    "pop.5" = "other"
  )

  sim_landings <- loglike |>
    dplyr::group_by(simulation) |>
    dplyr::summarise(
      dplyr::across(
        dplyr::all_of(names(sim_species_map)),
        ~ sum(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    ) |>
    tidyr::pivot_longer(
      cols = -simulation,
      names_to = "species",
      values_to = "kg"
    ) |>
    dplyr::mutate(
      species = dplyr::recode(species, !!!sim_species_map),
      sp_type = dplyr::if_else(
        grepl(pattern_sp, species, ignore.case = TRUE),
        "explicit_sp",
        "implicit_sp"
      )
    )

  # --- Observed landings (pre-aggregated in pipeline 01) ---
  # Express as annual averages over the 13-year simulation period.
  combined_data <- sim_landings |>
    dplyr::left_join(
      obs_landings_by_species,
      by = "species",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      tons_sim = (kg_sim / 1000) / 13,
      tons_obs = (kg_obs / 1000) / 13
    )

  # --- Summarise simulation ensemble by species ---
  summary_data <- combined_data |>
    dplyr::group_by(species, tons_obs, sp_type_obs) |>
    dplyr::summarise(
      median_sim = stats::median(tons_sim, na.rm = TRUE),
      p2.5 = stats::quantile(tons_sim, 0.025, na.rm = TRUE),
      p97.5 = stats::quantile(tons_sim, 0.975, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(
      is.finite(tons_obs),
      is.finite(median_sim),
      is.finite(p2.5),
      is.finite(p97.5),
      tons_obs > 0,
      median_sim > 0,
      p2.5 > 0,
      p97.5 > 0
    )

  # --- Axis limits ---
  axis_limits <- range(
    c(
      summary_data$tons_obs,
      summary_data$median_sim,
      summary_data$p2.5,
      summary_data$p97.5
    ),
    na.rm = TRUE
  )
  axis_limits[1] <- max(axis_limits[1], 0.01)
  log_breaks <- get_log_breaks(axis_limits)
  # Half-decade breaks (1, 2, 5 per decade) for denser ticks on panel C
  decade_exponents <- seq(
    floor(log10(axis_limits[1])),
    ceiling(log10(axis_limits[2]))
  )
  dense_breaks <- as.vector(outer(c(1, 2, 5), 10^decade_exponents))
  dense_breaks <- dense_breaks[
    dense_breaks >= axis_limits[1] & dense_breaks <= axis_limits[2]
  ]
  fmt_break <- function(x) {
    ifelse(
      x >= 1,
      formatC(x, format = "d", big.mark = ""),
      formatC(x, format = "g")
    )
  }

  # --- R^2 on same data used for points/line ---
  lm_model <- stats::lm(median_sim ~ tons_obs, data = summary_data)
  r_squared <- summary(lm_model)$r.squared

  # --- Pretty labels/order ---
  species_labels <- c(
    "sablefish" = "Sablefish",
    "sole  dover" = "Dover sole",
    "thornyhead  longspine" = "Longspine thornyhead",
    "thornyhead  shortspine" = "Shortspine thornyhead",
    "sole  petrale" = "Petrale sole",
    "other" = "Other"
  )

  custom_order <- c(
    "Sablefish",
    "Dover sole",
    "Longspine thornyhead",
    "Shortspine thornyhead",
    "Petrale sole",
    "Other"
  )

  summary_data <- summary_data |>
    dplyr::mutate(
      species = dplyr::recode(species, !!!species_labels),
      species = factor(species, levels = custom_order)
    ) |>
    dplyr::arrange(species)

  # --- Build full palette for plotted species ---
  all_levels <- levels(summary_data$species)
  color_values <- c(
    landings_explicit_species_color_palette,
    landings_implicit_species_color_palette
  )

  missing_levels <- setdiff(all_levels, names(color_values))
  if (length(missing_levels) > 0) {
    color_values <- c(
      color_values,
      stats::setNames(rep("grey60", length(missing_levels)), missing_levels)
    )
  }
  color_values <- color_values[all_levels]

  # --- Species -> shape mapping (explicit vs implicit), but legend is per-species ---
  species_shape_values <- ifelse(
    all_levels %in% names(landings_explicit_species_color_palette),
    16, # explicit
    17 # implicit
  )
  names(species_shape_values) <- all_levels

  # --- Plot: map BOTH color and shape to species => single legend ---
  overall_landings_fit_plot <- ggplot2::ggplot(
    summary_data,
    ggplot2::aes(x = tons_obs, y = median_sim)
  ) +
    ggplot2::geom_point(
      ggplot2::aes(color = species, shape = species),
      size = 3
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = p2.5, ymax = p97.5),
      width = 0,
      color = "grey50"
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "grey"
    ) +
    ggplot2::geom_smooth(
      method = "lm",
      linewidth = 0.5,
      color = "grey",
      linetype = "solid",
      se = FALSE,
      fullrange = TRUE
    ) +
    ggplot2::scale_color_manual(
      values = color_values,
      drop = FALSE,
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = species_shape_values,
      drop = FALSE,
      name = NULL
    ) +
    ggplot2::scale_x_log10(
      limits = c(
        round_down_nice(axis_limits[1]),
        round_up_nice(axis_limits[2])
      ),
      breaks = dense_breaks,
      labels = fmt_break(dense_breaks)
    ) +
    ggplot2::scale_y_log10(
      limits = c(
        round_down_nice(axis_limits[1]),
        round_up_nice(axis_limits[2])
      ),
      breaks = dense_breaks,
      labels = fmt_break(dense_breaks)
    ) +
    ggplot2::annotate(
      "text",
      x = round_down_nice(axis_limits[1]),
      y = round_up_nice(axis_limits[2]),
      label = paste0("R² = ", round(r_squared, 3)),
      hjust = 0,
      vjust = 1,
      size = 4
    ) +
    ggplot2::coord_fixed() +
    ggplot2::labs(
      x = "Observed average annual landings (mt)",
      y = "Simulated average annual landings (mt)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "black"),
      axis.ticks = ggplot2::element_line(color = "black"),
      axis.ticks.length = grid::unit(0.25, "cm"),
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        size = 7
      ),

      # Legend inside plot, below R² (top-left)
      legend.position = c(0.02, 0.9),
      legend.justification = c(0, 1),
      legend.direction = "vertical",
      legend.box = "vertical",
      legend.key = ggplot2::element_rect(fill = NA, color = NA),
      legend.text = ggplot2::element_text(size = 9)
    ) +
    ggplot2::guides(
      # Hide the duplicate legend so you only get ONE (from color)
      shape = "none",
      color = ggplot2::guide_legend(
        override.aes = list(size = 3),
        ncol = 1
      )
    )

  # =========================
  # Combine
  # =========================
  fit_plots <- cowplot::plot_grid(
    vessel_fe_plot_rule3,
    vessel_landings_plot_rule3,
    overall_landings_fit_plot,
    labels = c("A", "B", "C"),
    label_size = 12,
    ncol = 3,
    align = "hv"
  )

  return(fit_plots)
}


### Spatial validation ----

# Old version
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

# Updated version (testing)
# generate_vmslike_sf <- function(
#   vmslike_validation_output,
#   spatial_grid_path
# ) {
#   # 1. Read the GRID in its native CRS
#   spatial_grid <- suppressMessages(sf::st_read(
#     spatial_grid_path,
#     quiet = TRUE
#   )) |>
#     sf::st_zm() |>
#     dplyr::mutate(Index = dplyr::row_number())

#   grid_crs <- sf::st_crs(spatial_grid)

#   # 2. Filter and prep points, then transform to the grid's CRS for the join
#   pts_sf <- vmslike_validation_output |>
#     dplyr::filter(SI_STATE == 1) |>
#     sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE) |>
#     sf::st_transform(grid_crs)

#   # 3. Spatial Join
#   pts_with_index <- sf::st_join(
#     pts_sf,
#     spatial_grid[, "Index"], # Only join the Index column to save memory
#     join = sf::st_intersects,
#     left = FALSE
#   )

#   # 4. Fast aggregation using n() instead of summing a dummy column
#   fe_by_cell <- pts_with_index |>
#     sf::st_drop_geometry() |>
#     dplyr::group_by(simulation, Index) |>
#     dplyr::summarise(fe = as.numeric(dplyr::n()), .groups = "drop")

#   # 5. Zero-fill only over Index values present in fe_by_cell (matches old version)
#   geom_by_index <- spatial_grid |>
#     dplyr::select(Index, geometry) |>
#     dplyr::distinct()

#   combined_complete <- fe_by_cell |>
#     tidyr::complete(simulation, Index, fill = list(fe = 0)) |>
#     # 6. Re-attach geometry at the very end
#     dplyr::left_join(geom_by_index, by = "Index") |>
#     sf::st_as_sf(sf_column_name = "geometry", crs = grid_crs)

#   return(combined_complete)
# }

generate_spatial_fe_validation <- function(
  vmslike_validation_sf,
  vms_cumtime_leaseblock_vessel,
  spatial_grid_path,
  mask_3rule,
  closure_areas_file,
  generate_harbors_oi,
  fe_variable = "fe_cumT",
  rule_3 = TRUE,
  break_type = "quantile",
  prob_method = "norm",
  even_color_spread = FALSE
) {
  ports_sf <- generate_harbors_oi |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)
  # ---- 0) Read/prepare static layers (ONCE) ----
  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_union()

  # Use a single, authoritative geometry lookup by Index
  geometry_lookup <- suppressMessages(sf::st_read(
    spatial_grid_path,
    quiet = TRUE
  )) |>
    sf::st_zm() |>
    dplyr::mutate(Index = dplyr::row_number()) |>
    dplyr::select(Index, geometry)

  grid_crs <- sf::st_crs(geometry_lookup)

  # Helper: attach geometry to an Index-keyed data.frame/tibble -> sf
  attach_geometry <- function(df, geometry_lookup, crs) {
    out <- dplyr::left_join(
      df,
      sf::st_drop_geometry(geometry_lookup),
      by = "Index"
    )

    # If geometry was dropped above, we need to join it from the sf object directly:
    out <- dplyr::left_join(
      out,
      dplyr::select(geometry_lookup, Index, geometry),
      by = "Index"
    )

    sf::st_as_sf(out, sf_column_name = "geometry", crs = crs)
  }

  # ---- 1) OBS inputs ----
  # vms_cumtime_leaseblock_vessel is a list with:
  #   $spatial    per-Index + geometry, masked to n_ship >= 3 (map panel)
  #   $aggregate  per-Index fe_cumT, all non-empty cells (panels b/c)
  obs_spatial <- vms_cumtime_leaseblock_vessel$spatial
  obs_aggregate <- vms_cumtime_leaseblock_vessel$aggregate

  if (!("Index" %in% names(obs_spatial))) {
    stop(
      "vms_cumtime_leaseblock_vessel$spatial must contain column 'Index'."
    )
  }
  if (!(fe_variable %in% names(obs_spatial))) {
    stop(sprintf(
      "vms_cumtime_leaseblock_vessel$spatial does not contain fe_variable '%s'.",
      fe_variable
    ))
  }

  # Express as annual averages over the 13-year simulation period.
  obs_sum_spatial <- obs_spatial |>
    sf::st_drop_geometry() |>
    dplyr::select(Index, fe_cumT = dplyr::all_of(fe_variable)) |>
    dplyr::filter(fe_cumT != 0) |>
    dplyr::mutate(fe_cumT = fe_cumT / 13)

  obs_sum_aggregate <- obs_aggregate |>
    dplyr::select(Index, fe_cumT) |>
    dplyr::filter(fe_cumT != 0) |>
    dplyr::mutate(fe_cumT = fe_cumT / 13)

  ca_fe_grouped_to_plot <- attach_geometry(
    obs_sum_spatial,
    geometry_lookup,
    grid_crs
  ) |>
    dplyr::mutate(source = "obs")

  # ---- 2) Aggregate SIM by Index ----
  if (!("Index" %in% names(vmslike_validation_sf))) {
    stop("Sim input (vmslike_validation_sf) must contain column 'Index'.")
  }
  if (!("fe" %in% names(vmslike_validation_sf))) {
    stop("Sim input (vmslike_validation_sf) must contain column 'fe'.")
  }

  # Express as annual averages over the 13-year simulation period.
  sim_sum <- vmslike_validation_sf |>
    sf::st_drop_geometry() |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe_cumT = mean(fe, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(fe_cumT > 0) |>
    dplyr::mutate(fe_cumT = fe_cumT / 13)

  fe_displace_to_plot <- attach_geometry(sim_sum, geometry_lookup, grid_crs) |>
    dplyr::mutate(source = "sim")

  # Harmonize CRS between obs/sim/closure areas for plotting
  # (plotting in WGS84 is easiest since states map_data is lon/lat)
  plot_crs <- sf::st_crs(4326)

  ca_fe_grouped_to_plot <- sf::st_transform(ca_fe_grouped_to_plot, plot_crs)
  fe_displace_to_plot <- sf::st_transform(fe_displace_to_plot, plot_crs)
  closure_areas_sf <- sf::st_transform(closure_areas_sf, plot_crs)

  # ---- 3) Optional rule-3 filtering: use Index, not geometry ----
  if (isTRUE(rule_3)) {
    if (!("Index" %in% names(mask_3rule))) {
      stop("mask_3rule must contain column 'Index' when rule_3 = TRUE.")
    }
    idx_keep <- unique(mask_3rule$Index)

    ca_fe_grouped_to_plot <- ca_fe_grouped_to_plot |>
      dplyr::filter(Index %in% idx_keep)

    fe_displace_to_plot <- fe_displace_to_plot |>
      dplyr::filter(Index %in% idx_keep)
  }

  # Combine for shared breaks/categories
  fe_to_plot <- dplyr::bind_rows(ca_fe_grouped_to_plot, fe_displace_to_plot)

  # ---- 4) Breaks + categories (fix decimal_places bug) ----
  # 6 main bins span [min, Q99] (using `break_type`, e.g. quantile);
  # an additional outlier bin spans (Q99, max] in a darker red.
  custom_palette <- c(
    "#d9d9d9",
    "#b2e2e2",
    "#66c2a4",
    "#fecc5c",
    "#fd8d3c",
    "#f03b20",
    "#a3001a"
  )

  q99 <- as.numeric(stats::quantile(
    fe_to_plot$fe_cumT,
    probs = 0.99,
    na.rm = TRUE
  ))
  max_val <- max(fe_to_plot$fe_cumT, na.rm = TRUE)

  main_vals <- fe_to_plot$fe_cumT[
    !is.na(fe_to_plot$fe_cumT) & fe_to_plot$fe_cumT <= q99
  ]

  main_breaks <- classInt::classIntervals(
    var = main_vals,
    n = length(custom_palette) - 1,
    style = break_type
  )$brks

  # Ensure the upper edge of the main range is exactly Q99, then append outlier bin
  main_breaks[length(main_breaks)] <- q99
  breaks <- c(main_breaks, max_val)

  decimal_places <- 0
  rounded_breaks <- round(breaks, decimal_places)

  while (length(unique(rounded_breaks)) < length(breaks)) {
    decimal_places <- decimal_places + 1
    rounded_breaks <- round(breaks, decimal_places)
  }

  labels <- paste(
    head(rounded_breaks, -1),
    tail(rounded_breaks, -1),
    sep = "-"
  )
  # Mark the Q99 boundary (end of the last main bin / start of the outlier bin)
  q99_idx <- length(labels) - 1
  labels[q99_idx] <- paste0(labels[q99_idx], " (Q99)")

  fe_to_plot$fe_cat <- cut(
    fe_to_plot$fe_cumT,
    breaks = breaks,
    include.lowest = TRUE,
    labels = labels
  )

  # ---- 5) California polygon (Natural Earth, includes Channel Islands) + bbox ----
  ca_sf <- rnaturalearth::ne_states(
    country = "United States of America",
    returnclass = "sf"
  ) |>
    dplyr::filter(name == "California") |>
    sf::st_transform(4326)
  ca_bbox <- sf::st_bbox(ca_sf)
  xmin <- ca_bbox[["xmin"]]
  xmax <- ca_bbox[["xmax"]]
  ymin <- ca_bbox[["ymin"]]
  ymax <- ca_bbox[["ymax"]]

  facet_labels <- c(
    "sim" = "Simulated",
    "obs" = "Observed",
    "diff" = "Difference"
  )

  fe_main_subset <- fe_to_plot |>
    dplyr::select(geometry, fe_cumT, source) |>
    dplyr::mutate(source = factor(source, levels = c("obs", "sim")))

  # Color stop placement on the pseudo-log scale.
  # - Default: anchor stops to the quantile breaks (more colors where data
  #   is dense), preserving the discrete-version visual emphasis.
  # - even_color_spread = TRUE: spread the palette uniformly across the
  #   pseudo-log range so each order of magnitude gets a comparable share.
  if (isTRUE(even_color_spread)) {
    fill_stops <- NULL
  } else {
    stops_breaks <- c(0, breaks[-1])
    pl_breaks <- ggallin::pseudolog10_trans$transform(stops_breaks)
    fill_stops <- (pl_breaks - pl_breaks[1]) /
      (pl_breaks[length(pl_breaks)] - pl_breaks[1])
  }

  decade_breaks <- 10^seq(1, ceiling(log10(breaks[length(breaks)])))
  decade_breaks <- decade_breaks[decade_breaks <= breaks[length(breaks)]]
  legend_breaks <- c(0, decade_breaks)
  legend_labels <- as.character(legend_breaks)

  fe_map_sim_vs_obs <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = fe_main_subset,
      ggplot2::aes(fill = fe_cumT),
      color = NA
    ) +
    ggplot2::geom_sf(
      data = ca_sf,
      fill = "grey90",
      color = "white",
      linewidth = 0.1
    ) +
    ggplot2::scale_fill_gradientn(
      colours = custom_palette,
      values = fill_stops,
      trans = ggallin::pseudolog10_trans,
      limits = c(0, breaks[length(breaks)]),
      breaks = legend_breaks,
      labels = legend_labels,
      name = "Average annual\nfishing effort (h)",
      na.value = "transparent"
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_colorbar(
        barwidth = grid::unit(6, "cm"),
        barheight = grid::unit(0.3, "cm"),
        title.position = "left",
        title.vjust = 1,
        title.theme = ggplot2::element_text(
          size = 9,
          margin = ggplot2::margin(r = 10)
        ),
        frame.colour = "black",
        frame.linewidth = 0.1,
        ticks.colour = "black",
        ticks.linewidth = 0.1
      )
    ) +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      fill = "white",
      color = "blue",
      alpha = 0.1
    ) +
    ggplot2::geom_sf(data = ports_sf, color = "black", size = 0.9) +
    ggrepel::geom_text_repel(
      data = ports_sf,
      ggplot2::aes(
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
    ggplot2::facet_wrap(
      ~source,
      labeller = ggplot2::as_labeller(facet_labels)
    ) +
    ggplot2::coord_sf(
      xlim = c(xmin - 0.2, xmax - 1.8),
      ylim = c(ymin - 0.1, ymax)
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
      strip.text = ggplot2::element_text(hjust = 0.15, vjust = 0, size = 12),
      panel.spacing = grid::unit(-5, "lines"),
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.key.size = grid::unit(0.5, "cm"),
      legend.position = "bottom",
      legend.background = ggplot2::element_rect(
        fill = scales::alpha("white", 0.6),
        color = NA
      ),
      legend.box = "horizontal",
      legend.direction = "horizontal"
    )

  # ---- 6) Differences (Index-based join; no st_equals; faster + robust) ----
  # Use the aggregate (unmasked) obs view for non-spatial panels (b and c):
  # these don't expose per-cell vessel counts, so the n_ship >= 3 mask is
  # not required.
  sim_idx <- sim_sum |>
    dplyr::rename(fe_cumT_sim = fe_cumT)

  obs_idx <- obs_sum_aggregate |>
    dplyr::rename(fe_cumT_obs = fe_cumT)

  diff_df <- dplyr::full_join(sim_idx, obs_idx, by = "Index") |>
    dplyr::mutate(
      fe_cumT_sim = tidyr::replace_na(fe_cumT_sim, 0),
      fe_cumT_obs = tidyr::replace_na(fe_cumT_obs, 0),
      fe_cumT = fe_cumT_sim - fe_cumT_obs,
      source = "diff"
    ) |>
    dplyr::select(Index, fe_cumT, source)

  difference_to_plot <- attach_geometry(diff_df, geometry_lookup, grid_crs) |>
    sf::st_transform(plot_crs)

  qs <- stats::quantile(
    difference_to_plot$fe_cumT,
    probs = c(0.25, 0.75),
    na.rm = TRUE
  )
  qdf <- data.frame(x = "", y = as.numeric(qs), lab = c("Q25", "Q75"))

  # ---- Large plot ----
  # Q1 / Q99 points only
  q <- stats::quantile(
    difference_to_plot$fe_cumT,
    probs = c(0.01, 0.99),
    na.rm = TRUE
  )

  d <- stats::density(difference_to_plot$fe_cumT, na.rm = TRUE)
  qy <- stats::approx(d$x, d$y, xout = q)$y

  marker_df <- data.frame(
    x = as.numeric(q),
    y = as.numeric(qy),
    lab = c("Q1", "Q99")
  )

  p_main <- difference_to_plot |>
    ggplot2::ggplot(ggplot2::aes(x = fe_cumT)) +
    ggplot2::geom_density(
      fill = "gray85",
      color = "black",
      linewidth = 0.4,
      adjust = 1
    ) +
    ggplot2::geom_point(
      data = marker_df,
      ggplot2::aes(x = x, y = y),
      shape = 21,
      size = 2.0,
      stroke = 0.5,
      fill = "white",
      color = "black",
      inherit.aes = FALSE
    ) +
    ggplot2::geom_text(
      data = marker_df,
      ggplot2::aes(x = x, y = y, label = lab),
      vjust = -0.9,
      hjust = c(1.2, 0),
      size = 3,
      inherit.aes = FALSE
    ) +
    ggplot2::labs(
      title = "",
      x = "Distribution of Δ average annual fishing effort (h)",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_line(linewidth = 0.2),
      axis.ticks.length.x = grid::unit(0.07, "cm"),
      axis.title.x = ggplot2::element_text(
        size = 9,
        margin = ggplot2::margin(t = 8)
      )
    )

  bx_stats <- grDevices::boxplot.stats(difference_to_plot$fe_cumT)$stats
  whisker_lims <- range(bx_stats, na.rm = TRUE)
  sym_lim <- max(abs(whisker_lims))
  sym_lims <- c(-sym_lim, sym_lim)

  p_inset <- ggplot2::ggplot(
    difference_to_plot,
    ggplot2::aes(x = "", y = fe_cumT)
  ) +
    ggplot2::stat_boxplot(geom = "errorbar", width = 0.08) +
    ggplot2::geom_boxplot(
      width = 0.7,
      fill = "white",
      alpha = 0.95,
      outlier.shape = NA
    ) +
    ggplot2::geom_text(
      data = qdf,
      ggplot2::aes(x = 1.12, y = y, label = lab),
      color = "black",
      size = 2.8,
      hjust = c(1.2, -0.2),
      vjust = -1,
      inherit.aes = FALSE
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_y_continuous(
      breaks = c(sym_lims[1], 0, sym_lims[2]),
      labels = function(x) as.character(round(x))
    ) +
    ggplot2::coord_flip(ylim = sym_lims, clip = "off") +
    ggplot2::labs(
      x = "Δ average annual fishing effort detail (h)",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = 8),
      axis.ticks.x = ggplot2::element_line(linewidth = 0.25),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(2, 12, 2, 2)
    )

  distribution_differences <-
    p_main +
    patchwork::inset_element(
      p_inset,
      left = 0.42,
      bottom = 0.45,
      right = 0.99,
      top = 1.0,
      align_to = "plot"
    )

  # ---- 7) Fit plot (use Index inner-join; better axis limits) ----
  fe_wider <- dplyr::inner_join(sim_idx, obs_idx, by = "Index") |>
    dplyr::rename(
      fishingtime_sim = fe_cumT_sim,
      fishingtime_obs = fe_cumT_obs
    )

  lm_model <- stats::lm(fishingtime_sim ~ fishingtime_obs, data = fe_wider)
  r_squared <- summary(lm_model)$r.squared

  axis_limits <- range(
    c(fe_wider$fishingtime_obs, fe_wider$fishingtime_sim),
    na.rm = TRUE
  )

  cell_fit_plot <- ggplot2::ggplot(
    fe_wider,
    ggplot2::aes(x = fishingtime_obs, y = fishingtime_sim)
  ) +
    ggplot2::geom_point(
      size = 2,
      alpha = 0.4,
      color = "dodgerblue3",
      stroke = 0
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "grey"
    ) +
    ggplot2::geom_smooth(
      method = "lm",
      linewidth = 0.5,
      color = "black",
      linetype = "solid",
      se = FALSE
    ) +
    ggplot2::coord_fixed(ratio = 1, clip = "on") +
    ggplot2::scale_x_continuous(limits = c(0, axis_limits[2])) +
    ggplot2::scale_y_continuous(limits = c(0, axis_limits[2])) +
    ggplot2::labs(
      x = "Observed average annual fishing effort (h)",
      y = "Simulated average annual fishing effort (h)"
    ) +
    ggplot2::annotate(
      "text",
      x = axis_limits[2],
      y = 0,
      label = paste0("R\u00b2 = ", round(r_squared, 3)),
      hjust = 1,
      vjust = 0,
      size = 4
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "black"),
      axis.ticks = ggplot2::element_line(color = "black"),
      axis.ticks.length = grid::unit(0.25, "cm"),
      legend.position = "none",
      axis.title = ggplot2::element_text(size = 9),
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        size = 7
      ),
      aspect.ratio = 1
    )

  # ---- 8) Assemble final ----
  final_plot <- cowplot::plot_grid(
    fe_map_sim_vs_obs,
    cowplot::plot_grid(
      distribution_differences,
      cell_fit_plot,
      labels = c("B", "C"),
      label_size = 12,
      ncol = 1,
      rel_heights = c(0.33, 0.67),
      align = "hv"
    ),
    labels = c("A", ""),
    label_size = 12,
    ncol = 2,
    rel_widths = c(0.65, 0.35),
    align = "hv"
  )

  return(list(
    spatial_validation_figure = final_plot,
    quantile_values = marker_df
  ))
}


### Supplementary figures ----

#### FE differences map ----
generate_validation_fe_differences_map <- function(
  vmslike_validation_sf,
  vms_cumtime_leaseblock_vessel,
  spatial_grid_path,
  mask_3rule,
  closure_areas_file,
  generate_harbors_oi,
  fe_variable = "fe_cumT",
  rule_3 = TRUE,
  break_type = "quantile",
  prob_method = "norm"
) {
  ports_sf <- generate_harbors_oi |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)
  # ---- Read + standardize spatial grid (authoritative Index -> geometry lookup) ----
  spatial_grid <- sf::st_read(spatial_grid_path, quiet = TRUE) |>
    sf::st_zm() |>
    dplyr::mutate(Index = dplyr::row_number())

  # Single plotting CRS to avoid mixed CRS issues with state polygons
  spatial_grid <- sf::st_transform(spatial_grid, 4326)

  geometry_lookup <- spatial_grid |>
    dplyr::select(Index, geometry) |>
    dplyr::distinct(Index, .keep_all = TRUE)

  # ---- Closure areas (also in 4326) ----
  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_transform(4326) |>
    sf::st_union()

  # ---- OBS: spatial view only (map panel); masked to n_ship >= 3 by pipeline 01 ----
  ca_raw <- vms_cumtime_leaseblock_vessel$spatial

  # summarise as a plain tibble (no geometry)
  # Express as annual averages over the 13-year simulation period.
  ca_sum <- ca_raw |>
    sf::st_transform(4326) |>
    sf::st_drop_geometry() |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe_len = sum(.data$fe_len, na.rm = TRUE),
      fe_cumT = sum(.data$fe_cumT, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$fe_len != 0, .data$fe_cumT != 0) |>
    dplyr::mutate(fe_cumT = .data$fe_cumT / 13)

  # join geometry back in (keep sfc column!) then convert to sf
  ca_fe_grouped <- ca_sum |>
    dplyr::left_join(geometry_lookup, by = "Index") |>
    sf::st_as_sf(crs = sf::st_crs(geometry_lookup))

  ca_fe_grouped_to_plot <- ca_fe_grouped |>
    dplyr::mutate(source = "obs")

  # ---- SIM: summarize by Index (avoid grouping by geometry); honor fe_variable ----
  sim_sf_4326 <- sf::st_transform(vmslike_validation_sf, 4326)

  sim_df <- sim_sf_4326 |>
    sf::st_drop_geometry()

  sim_value_col <- if (fe_variable %in% names(sim_df)) fe_variable else "fe"

  # Express as annual averages over the 13-year simulation period.
  sim_sum <- sim_df |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe = mean(.data[[sim_value_col]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$fe > 0) |>
    dplyr::mutate(fe = .data$fe / 13)

  gridded_fe_distributions <- sim_sum |>
    dplyr::left_join(geometry_lookup, by = "Index") |>
    sf::st_as_sf(crs = sf::st_crs(geometry_lookup))

  fe_displace_to_plot <- gridded_fe_distributions |>
    dplyr::transmute(Index, geometry, fe_cumT = .data$fe, source = "sim")

  # ---- DIFF: full join by Index (no spatial joins; robust) ----
  obs_for_join <- ca_fe_grouped_to_plot |>
    dplyr::select(Index, fe_cumT_obs = .data$fe_cumT) |>
    sf::st_drop_geometry()

  sim_for_join <- fe_displace_to_plot |>
    dplyr::select(Index, fe_cumT_sim = .data$fe_cumT) |>
    sf::st_drop_geometry()

  difference_to_plot <- dplyr::full_join(
    sim_for_join,
    obs_for_join,
    by = "Index"
  ) |>
    dplyr::mutate(
      fe_cumT_sim = tidyr::replace_na(.data$fe_cumT_sim, 0),
      fe_cumT_obs = tidyr::replace_na(.data$fe_cumT_obs, 0),
      fe_cumT = .data$fe_cumT_sim - .data$fe_cumT_obs,
      source = "diff"
    ) |>
    dplyr::left_join(geometry_lookup, by = "Index") |>
    sf::st_as_sf(crs = sf::st_crs(geometry_lookup))

  # ---- Rule-3 mask: filter by Index when possible; otherwise spatial predicate ----
  if (isTRUE(rule_3)) {
    if ("Index" %in% names(mask_3rule)) {
      keep_idx <- unique(mask_3rule$Index)
    } else {
      mask_3rule_4326 <- sf::st_transform(mask_3rule, 4326)
      keep_idx <- geometry_lookup |>
        sf::st_join(mask_3rule_4326, join = sf::st_intersects, left = FALSE) |>
        sf::st_drop_geometry() |>
        dplyr::pull(Index) |>
        unique()
    }

    difference_to_plot <- difference_to_plot |>
      dplyr::filter(.data$Index %in% keep_idx)
  }

  # ---- California polygon (Natural Earth, includes Channel Islands) + bbox ----
  ca_sf <- rnaturalearth::ne_states(
    country = "United States of America",
    returnclass = "sf"
  ) |>
    dplyr::filter(name == "California") |>
    sf::st_transform(4326)

  ca_bbox <- sf::st_bbox(ca_sf)
  states_bbox <- list(
    xmin = ca_bbox[["xmin"]],
    xmax = ca_bbox[["xmax"]],
    ymin = ca_bbox[["ymin"]],
    ymax = ca_bbox[["ymax"]]
  )

  # ---- Cap diff at P1/P99 (percentiles) ----
  fe_diff_fake <- difference_to_plot |>
    dplyr::transmute(Index, geometry, source = "diff", fe_diff = .data$fe_cumT)

  q <- stats::quantile(
    fe_diff_fake$fe_diff,
    probs = c(0.01, 0.99),
    na.rm = TRUE
  )

  fe_diff_fake_q <- fe_diff_fake |>
    dplyr::mutate(fe_diff = pmax(q[[1]], pmin(q[[2]], .data$fe_diff)))

  # ---- Map plot ----
  fe_map_sim_vs_obs <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = fe_diff_fake_q,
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
    ggplot2::geom_sf(data = ports_sf, color = "black", size = 1.5) +
    ggplot2::geom_sf_text(
      data = ports_sf,
      ggplot2::aes(label = gsub("_", " ", port_name)),
      nudge_x = 0.35,
      hjust = 0.1,
      vjust = -0.3,
      bg.color = scales::alpha("white", 0.6),
      bg.r = 0.1,
      size = 2.2
    ) +
    ggplot2::scale_fill_gradient2(
      low = "black",
      mid = "white",
      high = "red",
      midpoint = 0,
      name = "Δ Average annual fishing effort (h)\nSimulated - Observed",
      trans = "identity",
      breaks = {
        mid <- round(min(abs(q[[1]]), q[[2]]) / 2 / 5) * 5
        c(q[[1]], -mid, 0, mid, q[[2]])
      },
      labels = {
        mid <- round(min(abs(q[[1]]), q[[2]]) / 2 / 5) * 5
        c("Q1", as.character(-mid), "0", as.character(mid), "Q99")
      },
      na.value = "transparent",
      guide = ggplot2::guide_colourbar(
        title.position = "left",
        title.vjust = 1,
        label.position = "bottom",
        barwidth = grid::unit(12, "lines"),
        barheight = grid::unit(0.8, "lines"),
        label.theme = ggplot2::element_text(size = 8),
        title.theme = ggplot2::element_text(
          size = 9,
          margin = ggplot2::margin(r = 10)
        ),
        frame.colour = "black",
        frame.linewidth = 0.1,
        ticks.colour = "black",
        ticks.linewidth = 0.1
      )
    ) +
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

  # ---- Distribution inset (facet var must exist in plotted data) ----
  fe_diff_fake <- fe_diff_fake |>
    dplyr::mutate(
      plot_title = "Full distribution of Δ average annual effort (h)"
    )

  diff_distribution <- fe_diff_fake |>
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
    ggplot2::facet_grid(. ~ .data$plot_title) +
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

  # ---- Compose final ----
  final_plot <- cowplot::ggdraw(fe_map_sim_vs_obs) +
    cowplot::draw_plot(
      diff_distribution,
      x = 0.35,
      y = 0.60,
      width = 0.40,
      height = 0.17
    )

  return(final_plot)
}

#### SSB fit ----

generate_popstats_dis_baseline_output <- function(
  displace_validation_outputs_path,
  pop_names,
  analysis_time_range
) {
  # List all matching files
  pop_sim_files <- list.files(
    path = displace_validation_outputs_path,
    pattern = "^popstats_simu[0-9]+\\.dat$",
    full.names = TRUE
  )

  column_names <- c(
    "tstep",
    "stk",
    paste0("N", 0:13),
    paste0("W", 0:13),
    paste0("SSB", 0:13)
  )

  # Read all files and bind into one dataframe
  pop_stats <- pop_sim_files |>
    purrr::map(\(f) {
      sim_label <- stringr::str_extract(f, "simu\\d+")
      read.table(f, header = FALSE, col.names = column_names) |>
        dplyr::mutate(simulation = sim_label)
    }) |>
    dplyr::bind_rows()

  pop_stats <- pop_stats |>
    left_join(pop_names, by = c("stk" = "idx")) |>
    mutate(stknames = spp)

  # Some simulations may have been shut off early.
  # Here we identify any that did not run for the full time series and exclude them.
  error_simu <- pop_stats |>
    group_by(simulation) |>
    summarise(last_tstep = last(tstep)) |>
    ungroup() |>
    mutate(
      is_off = abs(last_tstep - max(last_tstep)) >= 4000
    ) |>
    filter(is_off) |>
    pull(simulation)

  agg_pop_stats <- pop_stats |>
    rowwise() |>
    mutate(
      totN = sum(c_across(starts_with("N"))),
      meanW = mean(c_across(starts_with("W"))),
      totSSB = sum(c_across(starts_with("SSB")))
    ) |>
    ungroup() |>
    dplyr::select(tstep, stk, totN, meanW, totSSB, spp, simulation)

  agg_pop_stats_year_sim <- agg_pop_stats |>
    mutate(
      year_code = floor(tstep / 8762) + 1,
      year = as.numeric(analysis_time_range[1]) - 1 + year_code
    ) |>
    group_by(year, spp, simulation) |>
    summarise(
      SSB = first(totSSB) / 1000
    ) |>
    ungroup() |>
    group_by(year, spp) |>
    summarise(
      SSB = mean(SSB)
    ) |>
    ungroup()

  return(list(
    agg_pop_stats = agg_pop_stats,
    agg_pop_stats_year_sim = agg_pop_stats_year_sim
  ))
}


generate_ssb_fit_plot <- function(
  stock_assessment_data_folder,
  agg_pop_stats_year_sim,
  pop_prop_ca
) {
  # ---- Read inputs ----
  shortspine_path <- file.path(
    stock_assessment_data_folder,
    "shortspine_ssb_timeseries_in_mt.Rds"
  )
  dts_path <- file.path(
    stock_assessment_data_folder,
    "DTS_spawning_stock_biomass.Rds"
  )

  shortspine_ssb_timeseries_in_mt <- readRDS(shortspine_path) |>
    dplyr::transmute(
      species = "Shortspine thornyhead",
      year,
      ssb_mt
    )

  DTS_spawning_stock_biomass <- readRDS(dts_path)

  # ---- Observations (assessment) ----
  agg_pop_stats_year_obs <- DTS_spawning_stock_biomass |>
    dplyr::filter(!species %in% c("Shortspine thornyhead", "Petrale sole")) |>
    dplyr::select(species, year, ssb_mt) |>
    dplyr::bind_rows(shortspine_ssb_timeseries_in_mt) |>
    dplyr::transmute(
      year,
      spp = species,
      SSB_obs = ssb_mt
    )

  pop_prop_ca <- pop_prop_ca |>
    dplyr::mutate(
      spp = dplyr::recode(
        spp,
        "SAB" = "Sablefish",
        "SJU" = "Shortspine thornyhead",
        "SJZ" = "Longspine thornyhead",
        "MIP" = "Dover sole"
      )
    )
  # ---- Combine with simulations + scaling ----
  combined_pop_stats <- agg_pop_stats_year_sim |>
    dplyr::transmute(
      year,
      spp = dplyr::recode(
        spp,
        "SAB" = "Sablefish",
        "SJU" = "Shortspine thornyhead",
        "SJZ" = "Longspine thornyhead",
        "MIP" = "Dover sole"
      ) |>
        as.character(),
      SSB_sim = SSB
    ) |>
    dplyr::left_join(agg_pop_stats_year_obs, by = c("year", "spp")) |>
    dplyr::left_join(dplyr::select(pop_prop_ca, spp, prop_ca), by = "spp") |>
    dplyr::mutate(
      # Scale SSB from assessments (only females) to CA
      SSB_obs = SSB_obs * prop_ca,
      # Scale simulated SSB to females (50:50)
      SSB_sim = SSB_sim / 2
    ) |>
    dplyr::select(-prop_ca) |>
    dplyr::arrange(spp, year)

  # ---- R^2 ----
  lm_model <- stats::lm(SSB_sim ~ SSB_obs, data = combined_pop_stats)
  r_squared <- summary(lm_model)$r.squared

  # ---- Axis limits + breaks ----
  axis_limits <- range(
    combined_pop_stats$SSB_obs,
    combined_pop_stats$SSB_sim,
    na.rm = TRUE
  )
  axis_limits[1] <- max(axis_limits[1], 0.01)
  log_breaks <- get_log_breaks(axis_limits)

  # ---- Plot ----
  ggplot2::ggplot(
    combined_pop_stats |>
      dplyr::mutate(spp = as.character(spp)), # avoid factor/levels surprises
    ggplot2::aes(x = SSB_obs, y = SSB_sim, color = spp)
  ) +
    ggplot2::geom_point(size = 3, alpha = 0.6, stroke = 0) +
    ggplot2::geom_smooth(
      method = "lm",
      linewidth = 0.5,
      color = "black",
      linetype = "solid",
      se = FALSE
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "grey"
    ) +
    ggplot2::scale_color_manual(
      values = landings_explicit_species_color_palette,
      name = NULL,
      breaks = names(landings_explicit_species_color_palette),
      drop = FALSE
    ) +
    ggplot2::scale_x_log10(
      limits = axis_limits,
      breaks = log_breaks,
      labels = log_breaks
    ) +
    ggplot2::scale_y_log10(
      limits = axis_limits,
      breaks = log_breaks,
      labels = log_breaks
    ) +
    ggplot2::coord_fixed(ratio = 1, clip = "on") +
    ggplot2::labs(x = "Observed SSB (mT)", y = "Simulated SSB (mT)") +
    ggplot2::annotate(
      "text",
      x = axis_limits[1],
      y = axis_limits[2],
      label = paste0("R² = ", round(r_squared, 3)),
      hjust = 0,
      size = 4
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "black"),
      axis.ticks = ggplot2::element_line(color = "black"),
      axis.ticks.length = grid::unit(0.25, "cm"),
      legend.position = "right",
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        size = 7
      ),
      aspect.ratio = 1
    )
}

# Scenario functions ----
## Read scenarios outputs ----

generate_vmslike_scenarios_outputs <- function(
  displace_outputs_paths
) {
  displace_vmslike_list <- lapply(
    names(displace_outputs_paths),
    function(scenario) {
      main_path <- displace_outputs_paths[[scenario]]

      vmslike_sim_files <- list.files(
        path = main_path,
        pattern = "^vmslike_simu[0-9]+\\.dat$",
        full.names = TRUE
      )

      column_names <- c(
        'tstep',
        'VE_REF',
        'tstep_dep',
        'x',
        'y',
        'course',
        'cum_fuel',
        'SI_STATE'
      )

      # We use "numeric" instead of "integer" for columns that might have
      # character placeholders like "-" or "NaN".
      # R can convert "-" to NA more easily if the target is numeric.
      column_classes <- c(
        'tstep' = "numeric",
        'VE_REF' = "character",
        'tstep_dep' = "numeric",
        'x' = "numeric",
        'y' = "numeric",
        'course' = "numeric",
        'cum_fuel' = "numeric",
        'SI_STATE' = "numeric"
      )

      vmslike_sim <- vmslike_sim_files |>
        purrr::map(\(f) {
          sim_label <- stringr::str_extract(f, "simu\\d+")

          # We add na.strings = "-" to tell R that a hyphen means "Missing"
          read.table(
            f,
            header = FALSE,
            col.names = column_names,
            colClasses = column_classes,
            na.strings = c("NA", "-", "")
          ) |>
            dplyr::mutate(simulation = sim_label)
        }) |>
        dplyr::bind_rows()

      # Some simulations may have been shut off early.
      # Here we identify any that did not run for the full time series and exclude them.
      error_simu <- vmslike_sim |>
        group_by(simulation) |>
        summarise(last_tstep = last(tstep)) |>
        ungroup() |>
        mutate(
          is_off = abs(last_tstep - max(last_tstep)) >= 4000
        ) |>
        filter(is_off) |>
        pull(simulation)

      vmslike_sim <- vmslike_sim |>
        filter(!simulation %in% error_simu)

      return(vmslike_sim)
    }
  )

  # Name the list with the scenarios
  names(displace_vmslike_list) <- names(displace_outputs_paths)

  return(displace_vmslike_list)
}


generate_loglike_scenarios_outputs <- function(
  displace_outputs_paths,
  updated_implicit_sp_inputs,
  implicit_ssp = c("EOJ", "OTH")
) {
  displace_loglike_list <- lapply(
    names(displace_outputs_paths),
    function(scenario) {
      # Get the main path for this scenario
      main_path <- displace_outputs_paths[[scenario]]

      loglike_sim_files <- list.files(
        path = main_path,
        pattern = "^loglike_simu[0-9]+\\.dat$",
        full.names = TRUE
      )

      idx_spp <- updated_implicit_sp_inputs$updated_table_spp |>
        pull(idx) |>
        max()

      idx_exp_spp <- idx_spp -
        updated_implicit_sp_inputs$updated_table_spp |>
          filter(spp %in% implicit_ssp) |>
          nrow()
      # idx_spp <- 3
      # id_exp_spp <- 3

      column_names <- c(
        'tstep_dep',
        'tstep_arr',
        'reason_back',
        'cumsteaming',
        'idx_node',
        'idx_vessel',
        'VE_REF',
        'timeatsea',
        'fuelcons',
        'traveled_dist',
        paste('pop.', 0:idx_spp, sep = ''),
        "freq_metiers",
        "revenue",
        "rev_from_av_prices",
        "rev_explicit_from_av_prices",
        "fuelcost",
        "vpuf",
        "gav",
        "gradva",
        "sweptr",
        "revpersweptarea",
        paste('disc.', 0:idx_exp_spp, sep = ''),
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
        "NetPresentValue",
        "numTrips"
      )

      # Read all files and bind into one dataframe
      # loglike_sim <- loglike_sim_files |>
      #   purrr::map(\(f) {
      #     sim_label <- stringr::str_extract(f, "simu\\d+")
      #     read.table(f, header = FALSE, col.names = column_names) |>
      #       dplyr::mutate(simulation = sim_label)
      #   }) |>
      #   dplyr::bind_rows()

      # Read all files and bind into one dataframe
      loglike_sim <- loglike_sim_files |>
        purrr::map(\(f) {
          sim_label <- stringr::str_extract(f, "simu\\d+")
          read.table(f, header = FALSE, col.names = column_names) |>
            dplyr::mutate(
              # ---- integers
              dplyr::across(
                c(
                  tstep_dep,
                  tstep_arr,
                  reason_back,
                  cumsteaming,
                  idx_node,
                  idx_vessel,
                  timeatsea,
                  fuelcons,
                  traveled_dist,
                  revenue,
                  rev_from_av_prices,
                  rev_explicit_from_av_prices,
                  fuelcost,
                  vpuf,
                  gav,
                  gradva,
                  sweptr,
                  GVA,
                  LabourSurplus,
                  GrossProfit,
                  NetProfit,
                  RoFTA,
                  BER,
                  NetPresentValue,
                  numTrips
                ),
                ~ as.integer(.x)
              ),

              # ---- numerics
              dplyr::across(
                c(
                  dplyr::starts_with("pop."),
                  revpersweptarea,
                  dplyr::starts_with("disc."),
                  GVAPerRevenue,
                  NetProfitMargin,
                  GVAPerFTE,
                  CRBER
                ),
                ~ as.numeric(.x)
              ),

              # ---- characters
              VE_REF = as.character(VE_REF),
              freq_metiers = as.character(freq_metiers),

              # ---- add simulation label
              simulation = as.character(sim_label)
            )
        }) |>
        dplyr::bind_rows()

      # Some simulations may have been shut off early.
      # Here we identify any that did not run for the full time series and exclude them.
      error_simu <- loglike_sim |>
        group_by(simulation) |>
        summarise(last_tstep = last(tstep_arr)) |>
        ungroup() |>
        mutate(
          is_off = abs(last_tstep - max(last_tstep)) >= 4000
        ) |>
        filter(is_off) |>
        pull(simulation)

      loglike_sim <- loglike_sim |>
        filter(!simulation %in% error_simu)

      return(loglike_sim)
    }
  )

  # Name the list with the scenarios
  names(displace_loglike_list) <- names(displace_outputs_paths)

  return(displace_loglike_list)
}

## Generate scenarios objects ----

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

# Old version
# generate_metier_disagregated_loglike_scenarios_outputs <- function(
#   loglike_scenarios_outputs,
#   metiers_names,
#   names_harbours_file,
#   vessels_fishing_in_closures
# ) {
#   names_harbours <- read.table(names_harbours_file, header = TRUE) |>
#     rename(idx_node = node, harbour = name)

#   loglike <- loglike_scenarios_outputs

#   loglike_list <- lapply(names(loglike), function(scenario) {
#     # Parse metier and frequency
#     parsed_metiers <- loglike[[scenario]] |>
#       left_join(names_harbours, by = "idx_node") |>
#       mutate(
#         lease_vessel = ifelse(
#           VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_closures,
#           TRUE,
#           FALSE
#         ),
#         which_lease = case_when(
#           VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_humboldt ~
#             "Humboldt",
#           VE_REF %in% vessels_fishing_in_closures$vessels_fishing_in_morrobay ~
#             "Morro Bay",
#           TRUE ~ "None"
#         )
#       ) |>
#       mutate(freq_info = str_extract(freq_metiers, "(?<=_).*")) |> # after first "_"
#       mutate(freq_info = ifelse(is.na(freq_info), "", freq_info)) |>
#       rowwise() |>
#       mutate(parsed = list(str_split(freq_info, "_")[[1]])) |>
#       unnest(parsed) |>
#       mutate(
#         metier_idx = as.numeric(str_extract(parsed, "^[0-9]+")),
#         metier_freq = as.numeric(str_extract(parsed, "(?<=:)[0-9.]+"))
#       ) |>
#       ungroup() |>
#       # Fill missing from single-metier trips (e.g. "M(3)")
#       mutate(
#         metier_idx = ifelse(
#           is.na(metier_idx),
#           as.numeric(str_extract(freq_metiers, "(?<=M\\()\\d+(?=\\))")),
#           metier_idx
#         ),
#         metier_freq = ifelse(is.na(metier_freq), 1, metier_freq)
#       )

#     # Identify which combinations need adjustment
#     adjust_freq <- loglike[[scenario]] |>
#       mutate(nb_metier_trip = str_count(freq_metiers, "_")) |>
#       filter(nb_metier_trip > 1) |>
#       mutate(freq_adjust = 0.01 / nb_metier_trip) |>
#       dplyr::select(
#         VE_REF,
#         numTrips,
#         freq_metiers,
#         simulation,
#         freq_adjust,
#       )

#     # Join and adjust
#     parsed_metiers_adjusted <- parsed_metiers |>
#       left_join(
#         adjust_freq,
#         by = c("VE_REF", "numTrips", "freq_metiers", "simulation")
#       ) |>
#       mutate(
#         freq_adjust = replace_na(freq_adjust, 0),
#         metier_freq = metier_freq + freq_adjust,
#         nb_metier_trip = str_count(freq_metiers, "_"),
#         scenario = ifelse(scenario == "diffusePopN", "closure", scenario)
#       ) |>
#       dplyr::select(
#         -freq_adjust,
#         -freq_info,
#         -parsed
#       ) |>
#       mutate(across(
#         c(
#           "pop.0",
#           "pop.1",
#           "pop.2",
#           "pop.3",
#           "pop.4",
#           "pop.5",
#           "timeatsea",
#           "fuelcons",
#           "traveled_dist",
#           "revenue",
#           "rev_from_av_prices",
#           "rev_explicit_from_av_prices",
#           "fuelcost",
#           "vpuf",
#           "gav",
#           "gradva",
#           "sweptr",
#           "revpersweptarea",
#           "disc.0",
#           "disc.1",
#           "disc.2",
#           "disc.3",
#           "GVA",
#           "GVAPerRevenue",
#           "LabourSurplus",
#           "GrossProfit",
#           "NetProfit",
#           "NetProfitMargin",
#           "GVAPerFTE",
#           "RoFTA",
#           "BER",
#           "CRBER",
#           "NetPresentValue"
#         ),
#         ~ ifelse(.x != 0, .x * metier_freq, .x)
#       ))

#     parsed_metiers_adjusted |>
#       left_join(
#         metiers_names |>
#           mutate(metier = sub("_[0-9]+$", "", name)),
#         by = c("metier_idx" = "idx")
#       ) |>
#       dplyr::select(-name)
#   })

#   names(loglike_list) <- names(loglike)

#   return(loglike_list)
# }

# Updated version (testing)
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
        tdiff_h = tdiff_h / 13,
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

## Combine spatial diff with gradient plots ----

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

generate_detail_spatial_diff_with_gradient_humboldt <- function(
  scenario_diff_maps,
  gradient_fe_plots,
  gradient_fe_plots_ref = NULL
) {
  left_col <- scenario_diff_maps$humboldt_spatial_diff_figure

  ref_df <- NULL
  if (!is.null(gradient_fe_plots_ref)) {
    ref_plot <- gradient_fe_plots_ref$response_humboldt
    ref_df <- ref_plot$data |>
      dplyr::arrange(distance) |>
      dplyr::mutate(
        .ref_y = exp(.diff) / exp(.baseline),
        .ref_significant = ifelse(
          as.character(.significant) %in% c("Yes", "Significant"),
          "Significant",
          "Non-significant"
        ),
        .ref_segment = cumsum(
          .ref_significant !=
            dplyr::lag(
              .ref_significant,
              default = dplyr::first(.ref_significant)
            )
        )
      )
  }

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

  base_humboldt <- restyle_panel_b(gradient_fe_plots$response_humboldt) +
    ggplot2::labs(title = NULL)

  scenario_colours <- c(
    "Closure with no-exchange" = "black",
    "Closure with exchange" = "red"
  )

  if (!is.null(ref_df)) {
    ncd_df <- gradient_fe_plots$response_humboldt$data |>
      dplyr::arrange(distance) |>
      dplyr::mutate(
        .ncd_y = exp(.diff) / exp(.baseline),
        .scenario = "Closure with no-exchange"
      )
    ref_df <- ref_df |>
      dplyr::mutate(.scenario = "Closure with exchange")

    base_humboldt$layers <- c(
      list(
        ggplot2::geom_line(
          data = ncd_df,
          mapping = ggplot2::aes(x = distance, y = .ncd_y),
          colour = "white",
          linewidth = 2.2,
          lineend = "round",
          inherit.aes = FALSE
        )
      ),
      base_humboldt$layers
    )

    p_humboldt <- base_humboldt +
      ggnewscale::new_scale("linetype") +
      ggplot2::geom_line(
        data = ref_df,
        mapping = ggplot2::aes(
          x = distance,
          y = .ref_y,
          linetype = .ref_significant,
          colour = .scenario,
          group = .ref_segment
        ),
        linewidth = 0.8,
        inherit.aes = FALSE,
        show.legend = FALSE
      ) +
      ggplot2::scale_linetype_manual(
        values = c("Significant" = "solid", "Non-significant" = "longdash"),
        guide = "none"
      ) +
      ggplot2::geom_line(
        data = dplyr::bind_rows(
          ncd_df |> dplyr::transmute(distance, .y = .ncd_y, .scenario),
          ref_df |> dplyr::transmute(distance, .y = .ref_y, .scenario)
        ),
        mapping = ggplot2::aes(x = distance, y = .y, colour = .scenario),
        alpha = 0,
        linewidth = 0.8,
        key_glyph = "path",
        inherit.aes = FALSE
      ) +
      ggplot2::scale_colour_manual(
        values = scenario_colours,
        name = "Scenario",
        breaks = c("Closure with no-exchange", "Closure with exchange"),
        guide = ggplot2::guide_legend(
          override.aes = list(
            alpha = 1,
            linewidth = 0.8,
            linetype = "solid"
          ),
          order = 1
        )
      ) +
      ggplot2::theme(
        legend.position = "bottom",
        legend.box = "vertical",
        legend.box.spacing = grid::unit(2, "pt"),
        legend.spacing.y = grid::unit(0, "pt"),
        legend.margin = ggplot2::margin(0, 0, 0, 0)
      )
  } else {
    p_humboldt <- base_humboldt
  }

  response_legend <- cowplot::get_legend(
    p_humboldt +
      ggplot2::theme(
        legend.position = "bottom",
        legend.justification = "center",
        legend.direction = "horizontal",
        legend.box = "vertical"
      )
  )

  p_humboldt <- p_humboldt + ggplot2::theme(legend.position = "none")

  shared_y_label <- cowplot::ggdraw() +
    cowplot::draw_label(
      "Fishing effort (proportion of reference level)",
      angle = 90,
      size = 10
    )

  right_plots <- cowplot::plot_grid(
    shared_y_label,
    p_humboldt,
    ncol = 2,
    rel_widths = c(0.08, 1)
  )

  left_col_padded <- left_col +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 15, r = 30, b = 5, l = 5))

  right_col <- cowplot::plot_grid(
    right_plots,
    response_legend,
    ncol = 1,
    rel_heights = c(1, 0.12)
  ) +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 20))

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
    rel_widths = c(1 / 3, 2 / 3)
  ) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

## Gradient FE analysis ----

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

generate_scenario_summary_table <- function(
  loglike_scenarios_outputs,
  paired = FALSE,
  test_method = "ttest",
  conf_level = 0.95,
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  B = 1e+05,
  seed = 1
) {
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
        conf.low = NA_real_,
        conf.high = NA_real_,
        method = "paired sign-flip permutation test"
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

    # CI from t-distribution for the estimate
    se <- stats::sd(d) / sqrt(n)
    tcrit <- stats::qt((1 + conf_level) / 2, df = n - 1)

    tibble::tibble(
      n = n,
      estimate = obs,
      p.value = p,
      conf.low = obs - tcrit * se,
      conf.high = obs + tcrit * se,
      method = "paired sign-flip permutation test"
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
        conf.low = NA_real_,
        conf.high = NA_real_,
        method = "paired t-test"
      ))
    }

    ttest_result <- stats::t.test(d, conf.level = conf_level)

    tibble::tibble(
      n = n,
      estimate = as.numeric(ttest_result$estimate),
      p.value = ttest_result$p.value,
      conf.low = ttest_result$conf.int[1],
      conf.high = ttest_result$conf.int[2],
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

  # Normality on paired differences (Shapiro-Wilk)
  shapiro_on_diffs <- function(d) {
    d <- d[is.finite(d)]
    n <- length(d)

    if (n < 3 || n > 5000) {
      return(tibble::tibble(
        shapiro_p = NA_real_,
        normal = NA
      ))
    }

    p <- stats::shapiro.test(d)$p.value
    tibble::tibble(
      shapiro_p = p,
      normal = p > 0.05
    )
  }

  # Unpaired two-sample t-test (equal variance)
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
        conf.low = NA_real_,
        conf.high = NA_real_,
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
      conf.low = ttest_result$conf.int[1],
      conf.high = ttest_result$conf.int[2],
      method = "Welch's unpaired two-sample t-test"
    )
  }

  # Unpaired label-permutation test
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
        conf.low = NA_real_,
        conf.high = NA_real_,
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

    # CI from pooled two-sample t for the estimate
    sp2 <- ((n_b - 1) *
      stats::var(x_baseline) +
      (n_c - 1) * stats::var(x_closure)) /
      (n_total - 2)
    se <- sqrt(sp2 * (1 / n_b + 1 / n_c))
    df_val <- n_total - 2
    tcrit <- stats::qt((1 + conf_level) / 2, df = df_val)

    tibble::tibble(
      n = n_total,
      estimate = obs,
      p.value = p,
      conf.low = obs - tcrit * se,
      conf.high = obs + tcrit * se,
      method = "unpaired label-permutation test"
    )
  }

  # Shapiro-Wilk normality check for unpaired (per-group)
  shapiro_per_group <- function(x) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 3 || n > 5000) {
      return(tibble::tibble(shapiro_p = NA_real_, normal = NA))
    }
    p <- stats::shapiro.test(x)$p.value
    tibble::tibble(shapiro_p = p, normal = p > 0.05)
  }

  # -------------------------
  # 1) Build per-scenario aggregated metrics
  # -------------------------
  loglike <- loglike_scenarios_outputs

  loglike_list <- lapply(names(loglike), function(scenario) {
    loglike_scenario <- loglike[[scenario]]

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
        total_explicit_catch = rowSums(
          dplyr::across(dplyr::all_of(pop_explicit_variables)),
          na.rm = TRUE
        ),
        revenue_per_fuel_unit = rev_from_av_prices / fuelcost
      ) |>
      dplyr::group_by(VE_REF, simulation) |>
      dplyr::summarise(
        total_timeatsea = sum(timeatsea, na.rm = TRUE),
        steamtime = sum(cumsteaming),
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
      dplyr::group_by(simulation) |>
      dplyr::summarise(
        total_fishing_effort = sum(fishingtime, na.rm = TRUE),
        steaming_effort = sum(steamtime, na.rm = TRUE),
        total_catch = sum(total_catch, na.rm = TRUE),
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE),
        numTrips = sum(numTrips),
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
          scenario == "diffusePopN",
          "closure",
          scenario
        ),
        non_dts_catch = total_catch - total_explicit_catch,
        non_dts_revenue = total_revenue - total_explicit_revenue
      )

    sim_trips
  })

  df <- dplyr::bind_rows(loglike_list)

  # Metrics excluded from the summary table and its multiple-testing family.
  excluded_metrics <- c(
    "numTrips",
    "mean_trip_duration",
    "total_fuel_consumption",
    "vpuf",
    "gva"
  )

  df_long <- df |>
    tidyr::pivot_longer(
      cols = c(-simulation, -scenario),
      names_to = "metric",
      values_to = "value"
    ) |>
    dplyr::filter(!.data$metric %in% excluded_metrics)

  # -------------------------
  # 2) Prepare data for testing & 3) Check normality & 4) Run test
  # -------------------------
  set.seed(seed)

  df_test <- df_long |>
    dplyr::filter(.data$scenario %in% c("baseline", "closure"))

  if (paired) {
    # -- Paired pathway (original) --
    df_wide_for_test <- df_test |>
      tidyr::pivot_wider(names_from = scenario, values_from = value) |>
      dplyr::filter(is.finite(.data$baseline), is.finite(.data$closure)) |>
      dplyr::mutate(d = .data$closure - .data$baseline)

    # Normality on paired differences
    normality_results <- df_wide_for_test |>
      dplyr::group_by(metric) |>
      dplyr::group_modify(~ shapiro_on_diffs(.x$d)) |>
      dplyr::ungroup()

    all_normal <- all(normality_results$normal, na.rm = TRUE)

    use_ttest <- switch(
      test_method,
      "ttest" = TRUE,
      "permutation" = FALSE,
      "auto" = all_normal
    )

    if (use_ttest) {
      test_results <- df_wide_for_test |>
        dplyr::group_by(metric) |>
        dplyr::group_modify(~ paired_ttest(.x$d, conf_level = conf_level)) |>
        dplyr::ungroup()
    } else {
      test_results <- df_wide_for_test |>
        dplyr::group_by(metric) |>
        dplyr::group_modify(
          ~ paired_signflip_test_mean(.x$d, B = B, alternative = "two.sided")
        ) |>
        dplyr::ungroup()
    }
  } else {
    # -- Unpaired pathway --
    # Normality per group (both must pass for a metric to be "normal")
    normality_results <- df_test |>
      dplyr::group_by(metric, scenario) |>
      dplyr::group_modify(~ shapiro_per_group(.x$value)) |>
      dplyr::ungroup() |>
      dplyr::group_by(metric) |>
      dplyr::summarise(
        shapiro_p = min(shapiro_p, na.rm = TRUE),
        normal = all(normal, na.rm = TRUE),
        .groups = "drop"
      )

    all_normal <- all(normality_results$normal, na.rm = TRUE)

    use_ttest <- switch(
      test_method,
      "ttest" = TRUE,
      "permutation" = FALSE,
      "auto" = all_normal
    )

    if (use_ttest) {
      test_results <- df_test |>
        dplyr::group_by(metric) |>
        dplyr::group_modify(
          ~ {
            x_b <- .x$value[.x$scenario == "baseline"]
            x_c <- .x$value[.x$scenario == "closure"]
            unpaired_ttest(x_b, x_c, conf_level = conf_level)
          }
        ) |>
        dplyr::ungroup()
    } else {
      test_results <- df_test |>
        dplyr::group_by(metric) |>
        dplyr::group_modify(
          ~ {
            x_b <- .x$value[.x$scenario == "baseline"]
            x_c <- .x$value[.x$scenario == "closure"]
            unpaired_label_perm_test(
              x_b,
              x_c,
              B = B,
              alternative = "two.sided"
            )
          }
        ) |>
        dplyr::ungroup()
    }
  }

  # Add normality info to test results
  test_results <- test_results |>
    dplyr::left_join(normality_results, by = "metric")

  # Apply multiple-testing correction (all metrics as one family)
  if (p_adjust_method != "none") {
    test_results <- test_results |>
      dplyr::mutate(
        p.value.raw = .data$p.value,
        p.value = stats::p.adjust(.data$p.value, method = p_adjust_method)
      )
  }

  # -------------------------
  # 5) Scenario summaries (mean ± t-CI across simulations)
  # -------------------------
  group_cis <- df_long |>
    dplyr::filter(.data$scenario %in% c("baseline", "closure")) |>
    dplyr::group_by(metric, scenario) |>
    dplyr::group_modify(~ mean_ci(.x$value, conf = conf_level)) |>
    dplyr::ungroup() |>
    tidyr::pivot_wider(
      names_from = scenario,
      values_from = c(center, ci_low, ci_high, n),
      names_glue = "{.value}_{scenario}"
    )

  # -------------------------
  # 6) Build summary table with percent change from means
  # -------------------------
  summary_results <- group_cis |>
    dplyr::left_join(
      test_results |>
        dplyr::select(
          metric,
          p.value,
          method,
          estimate,
          conf.low,
          conf.high,
          n,
          shapiro_p,
          normal
        ),
      by = "metric"
    ) |>
    dplyr::mutate(
      baseline_value = .data$center_baseline,
      closure_value = .data$center_closure,

      # Percent change from mean values: (closure - baseline) / |baseline| * 100
      percent_diff = 100 *
        (.data$closure_value - .data$baseline_value) /
        abs(.data$baseline_value),

      ci_halfwidth_baseline = (.data$ci_high_baseline - .data$ci_low_baseline) /
        2,
      ci_halfwidth_closure = (.data$ci_high_closure - .data$ci_low_closure) / 2,

      # CI for percent change based on the paired difference CI
      # Transform CI bounds to percentage scale
      ci_percent_low = 100 * .data$conf.low / abs(.data$baseline_value),
      ci_percent_high = 100 * .data$conf.high / abs(.data$baseline_value),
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
      mean_baseline = paste0(.data$baseline_str, " ± ", .data$ci_baseline_str),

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
      mean_closure = paste0(.data$closure_str, " ± ", .data$ci_closure_str),

      percent_diff_pm = paste0(
        sprintf(
          "%+0.2f±%0.1f",
          .data$percent_diff,
          .data$ci_percent_halfwidth
        ),
        "%"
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

      normal_label = dplyr::if_else(.data$normal, "Yes", "No"),
      p_adjustment = p_adjust_method
    ) |>
    dplyr::select(
      metric,
      mean_baseline,
      mean_closure,
      percent_diff_pm,
      p.value = p.value_round,
      significant,
      method,
      normality = normal_label,
      p_adjustment
    )

  metric_labels <- c(
    "net_profit" = "Net Profit (USD)",
    "steaming_effort" = "Steaming Effort (h)",
    "total_timeatsea" = "Total Time at Sea (h)",
    "total_catch" = "Total Catch (mt)",
    "total_explicit_catch" = "Catch of DTS species (mt)",
    "non_dts_catch" = "Catch of non-DTS species (mt)",
    "total_fishing_effort" = "Fishing Effort (h)",
    "total_revenue" = "Total Revenue (USD)",
    "total_explicit_revenue" = "Revenue from DTS species (USD)",
    "non_dts_revenue" = "Revenue from non-DTS species (USD)",
    "traveled_dist" = "Distance Traveled (km)"
  )

  custom_order <- c(
    "Fishing Effort (h)",
    "Steaming Effort (h)",
    "Total Time at Sea (h)",
    "Distance Traveled (km)",
    "Total Catch (mt)",
    "Catch of DTS species (mt)",
    "Catch of non-DTS species (mt)",
    "Total Revenue (USD)",
    "Revenue from DTS species (USD)",
    "Revenue from non-DTS species (USD)",
    "Net Profit (USD)"
  )

  summary_results <- summary_results |>
    dplyr::mutate(
      metric = metric_labels[metric],
      metric = factor(metric, levels = custom_order)
    ) |>
    dplyr::arrange(metric)

  return(summary_results)
}


generate_change_report_table_disaggregated <- function(
  loglike_by_metier_scenarios_outputs,
  grouping_by = "metier",
  paired = FALSE,
  test_method = "ttest",
  conf_level = 0.95,
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  B = 1e+05,
  seed = 1,
  profit_units = "both"
) {
  stopifnot(profit_units %in% c("percent", "absolute", "both"))
  test_method <- match.arg(test_method, c("auto", "ttest", "permutation"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )
  # -------------------------
  # Helpers (paired sign-flip permutation test on MEAN difference)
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

  # Normality on paired differences (Shapiro-Wilk)
  shapiro_on_diffs <- function(d) {
    d <- d[is.finite(d)]
    n <- length(d)

    # Shapiro requires 3..5000 observations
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

  # Paired t-test on differences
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

  # Shapiro-Wilk normality check for unpaired (per-group)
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

  # Unpaired two-sample t-test (equal variance)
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

  # Unpaired label-permutation test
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
    # Check normality on paired differences across all (metric × group)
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
    # Check normality per group (both must pass per metric × group)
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
          # CI for the difference (pooled two-sample t)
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
          # Normality per this group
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
  # 5) Build summary table (now uses mean of per-simulation changes)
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

      # Percent change of means (not mean of per-simulation % changes)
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

  net_profit_label <- if (profit_units == "absolute") {
    "Net profit change (M USD)"
  } else {
    "Net profit (%)"
  }

  metric_labels <- c(
    "net_profit" = net_profit_label,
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
    metric_labels["net_profit_abs"] <- "Net profit (M USD)"
  }

  custom_order <- c(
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
    net_profit_label
  )

  if (profit_units == "both") {
    custom_order <- c(custom_order, "Net profit (M USD)")
  }

  summary_results <- summary_results |>
    dplyr::mutate(
      metric = metric_labels[metric],
      metric = factor(metric, levels = custom_order)
    ) |>
    dplyr::arrange(!!rlang::sym(grouping_by), metric)

  summary_display <- summary_results |>
    dplyr::mutate(metric = as.character(.data$metric)) |>
    dplyr::select(-significant, -p.value, -method)

  summary_significative_display <- summary_results |>
    dplyr::filter(.data$significant == "Yes") |>
    dplyr::mutate(metric = as.character(.data$metric))

  # -------------------------
  # 7) Plots - NOW uses mean of per-simulation percent changes
  #    For net_profit: absolute difference in M USD
  # -------------------------
  by_keys <- c("metric", grouping_by)

  # For "both": duplicate net_profit test results as net_profit_abs for plot joins
  test_results_plot <- test_results
  if (profit_units == "both") {
    np_test_abs <- test_results |>
      dplyr::filter(metric == "net_profit") |>
      dplyr::mutate(metric = "net_profit_abs")
    test_results_plot <- dplyr::bind_rows(test_results, np_test_abs)
  }

  # Compute per-simulation percent changes for plotting
  pct_change_df <- pct_change_by_sim |>
    dplyr::left_join(
      test_results_plot |>
        dplyr::select(metric, !!rlang::sym(grouping_by), p.value),
      by = by_keys
    ) |>
    dplyr::mutate(significant = .data$p.value < alpha_sig) |>
    dplyr::filter(
      !.data$metric %in%
        c(
          "gva",
          "mean_trip_duration",
          "numTrips",
          "total_fuel_consumption",
          "vpuf"
        )
    )

  # Summarize for bar plot: mean of percent changes per group
  pct_change_summary_plot <- pct_change_df |>
    dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
    dplyr::summarise(
      percent_change = mean(.data$pct_change, na.rm = TRUE),
      significant = dplyr::first(.data$significant),
      .groups = "drop"
    )

  # Order x by net_profit change: when "both", sort by absolute (M USD) values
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
    all_harbours <- unique(as.character(pct_change_summary_plot[[grouping_by]]))
    sorted_levels <- port_order_ns[port_order_ns %in% all_harbours]
    remaining <- setdiff(all_harbours, sorted_levels)
    if (length(remaining) > 0) sorted_levels <- c(sorted_levels, remaining)
  } else {
    sorted_levels <- pct_change_summary_plot |>
      dplyr::filter(.data$metric == sort_metric_name) |>
      dplyr::arrange(.data$percent_change) |>
      dplyr::pull(!!rlang::sym(grouping_by)) |>
      unique()
  }

  pct_change_summary_plot <- pct_change_summary_plot |>
    dplyr::mutate(
      !!grouping_by := if (length(sorted_levels) > 0) {
        factor(!!rlang::sym(grouping_by), levels = sorted_levels)
      } else {
        factor(!!rlang::sym(grouping_by))
      },
      metric = metric_labels[metric],
      metric = factor(metric, levels = custom_order)
    )

  if (grouping_by == "metier") {
    metier_labels <- c(
      "DTS trawl" = "dts_trawl",
      "DTS longline" = "dts_longline",
      "DTS trap" = "dts_trap",
      "Non-DTS other" = "non_dts_other",
      "Non-DTS trawl" = "non_dts_trawl"
    )
    pct_change_summary_plot <- pct_change_summary_plot |>
      dplyr::mutate(
        metier = forcats::fct_recode(.data$metier, !!!metier_labels)
      )
    x_label <- "Métier"
  } else if (grouping_by == "harbour") {
    x_label <- "Ports"
  } else {
    x_label <- stringr::str_to_title(gsub("_", " ", grouping_by))
  }

  pct_change_summary_plot <- pct_change_summary_plot |>
    dplyr::mutate(
      direction = dplyr::if_else(
        .data$percent_change >= 0,
        "positive",
        "negative"
      )
    )

  sig_bars <- dplyr::filter(pct_change_summary_plot, .data$significant == TRUE)

  bar_x_labels <- if (grouping_by == "harbour") {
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

  bar_caption <- if (grouping_by == "harbour") {
    "* Significant differences\n\u00b9 Closest port to Humboldt area\n\u00b2 Closest port to Morro Bay area"
  } else {
    "* Significant differences"
  }

  bar_legend_guide <- if (grouping_by == "harbour") {
    ggplot2::guide_legend(title.position = "right", ncol = 1)
  } else {
    ggplot2::guide_legend(title.position = "right", nrow = 1)
  }

  diff_plot <- ggplot2::ggplot(
    pct_change_summary_plot,
    ggplot2::aes(
      x = !!rlang::sym(grouping_by),
      y = .data$percent_change,
      fill = .data$direction
    )
  ) +
    ggplot2::geom_bar(
      stat = "identity",
      position = ggplot2::position_dodge(width = 0.9)
    ) +
    ggplot2::geom_text(
      data = sig_bars,
      ggplot2::aes(x = !!rlang::sym(grouping_by), label = "*"),
      y = Inf,
      inherit.aes = FALSE,
      vjust = 1.5,
      size = 7,
      fontface = "bold"
    ) +
    ggplot2::scale_y_continuous(
      labels = function(x) {
        ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
      },
      expand = ggplot2::expansion(mult = c(0.15, 0.2))
    ) +
    ggplot2::scale_x_discrete(labels = bar_x_labels) +
    ggplot2::scale_fill_manual(
      values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
      labels = c(
        "positive" = "Positive change",
        "negative" = "Negative change"
      ),
      name = bar_caption,
      na.value = "grey70",
      guide = bar_legend_guide
    ) +
    ggplot2::labs(
      x = x_label,
      y = "Change (closure vs baseline)"
    ) +
    ggplot2::facet_wrap(~metric, scales = "free_y", ncol = 2) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 12),
      strip.text = ggplot2::element_text(size = 12, face = "bold"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold"),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold"),
      legend.position = "top",
      legend.justification = "center",
      legend.key.width = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.4, "cm"),
      legend.key.spacing.y = grid::unit(0.1, "cm"),
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9)
    )

  # If odd number of facets, remove x-axis labels from the lone bottom-left panel
  n_facets <- length(unique(na.omit(pct_change_summary_plot$metric)))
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
    test_results = test_results
  ))
}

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
    test_results = test_results
  ))
}


generate_scenario_summary_comparison_boxplot <- function(
  loglike_scenarios_outputs_list,
  run_labels = names(loglike_scenarios_outputs_list),
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  conf_level = 0.95,
  profit_units = "percent",
  paired = TRUE,
  test_method = "ttest"
) {
  stopifnot(length(run_labels) == length(loglike_scenarios_outputs_list))
  stopifnot(profit_units %in% c("percent", "absolute"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )
  test_method <- match.arg(test_method, c("ttest", "permutation"))

  # Per-simulation aggregation (mirrors generate_scenario_summary_table)
  aggregate_sims <- function(loglike) {
    lapply(names(loglike), function(scenario_name) {
      loglike_scenario <- loglike[[scenario_name]]
      cols <- names(loglike_scenario)
      disc_suffixes <- stringr::str_remove(
        stringr::str_subset(cols, "^disc\\."),
        "^disc\\."
      )
      pop_explicit_variables <- paste0("pop.", disc_suffixes)

      loglike_scenario |>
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
          }
        ) |>
        dplyr::group_by(VE_REF, simulation) |>
        dplyr::summarise(
          total_timeatsea = sum(timeatsea, na.rm = TRUE),
          steamtime = sum(cumsteaming, na.rm = TRUE),
          fishingtime = total_timeatsea - steamtime,
          total_catch = sum(total_catch, na.rm = TRUE) / 1000,
          total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE) / 1000,
          traveled_dist = sum(traveled_dist, na.rm = TRUE),
          total_revenue = sum(rev_from_av_prices, na.rm = TRUE),
          total_explicit_revenue = sum(
            rev_explicit_from_av_prices,
            na.rm = TRUE
          ),
          net_profit = dplyr::last(NetProfit),
          .groups = "drop"
        ) |>
        dplyr::group_by(simulation) |>
        dplyr::summarise(
          total_fishing_effort = sum(fishingtime, na.rm = TRUE),
          steaming_effort = sum(steamtime, na.rm = TRUE),
          total_catch = sum(total_catch, na.rm = TRUE),
          total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE),
          total_timeatsea = sum(total_timeatsea, na.rm = TRUE),
          traveled_dist = sum(traveled_dist, na.rm = TRUE),
          total_revenue = sum(total_revenue, na.rm = TRUE),
          total_explicit_revenue = sum(total_explicit_revenue, na.rm = TRUE),
          net_profit = sum(net_profit, na.rm = TRUE),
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
    }) |>
      dplyr::bind_rows()
  }

  # Tukey whisker limits for boxplot clipping
  whisk_limits <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 1) {
      return(tibble::tibble(whisk_low = NA_real_, whisk_high = NA_real_))
    }
    qs <- stats::quantile(x, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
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

  # Build per-run, per-simulation percent change for every metric
  pct_change_list <- lapply(
    seq_along(loglike_scenarios_outputs_list),
    function(i) {
      run_label <- run_labels[i]
      df <- aggregate_sims(loglike_scenarios_outputs_list[[i]])

      df_long <- df |>
        tidyr::pivot_longer(
          cols = -c(simulation, scenario),
          names_to = "metric",
          values_to = "value"
        )

      df_long |>
        dplyr::filter(.data$scenario %in% c("baseline", "closure")) |>
        tidyr::pivot_wider(names_from = scenario, values_from = value) |>
        dplyr::filter(is.finite(.data$baseline), is.finite(.data$closure)) |>
        dplyr::mutate(
          pct_change = dplyr::case_when(
            metric == "net_profit" & profit_units == "absolute" ~
              (.data$closure - .data$baseline) / 1e6,
            is.finite(.data$baseline) & .data$baseline != 0 ~
              100 * (.data$closure - .data$baseline) / abs(.data$baseline),
            TRUE ~ NA_real_
          ),
          run_type = run_label
        )
    }
  )

  pct_change_by_sim <- dplyr::bind_rows(pct_change_list)

  # Per-metric, per-run test. Honours `paired` (one-sample on diffs vs
  # two-sample unpaired) and `test_method` (t-test vs sign-flip / label-shuffle
  # permutation on the mean / mean diff).
  B_perm <- 1e+05
  run_test <- function(baseline, closure) {
    baseline <- baseline[is.finite(baseline)]
    closure <- closure[is.finite(closure)]
    if (paired) {
      d <- closure - baseline
      d <- d[is.finite(d)]
      if (length(d) < 2) return(NA_real_)
      if (test_method == "ttest") {
        return(stats::t.test(d, conf.level = conf_level)$p.value)
      }
      # Sign-flip permutation on the mean of paired differences
      obs <- mean(d)
      n <- length(d)
      signs <- matrix(
        sample(c(-1, 1), size = B_perm * n, replace = TRUE),
        nrow = B_perm
      )
      perm <- rowMeans(signs * rep(d, each = B_perm))
      return((sum(abs(perm) >= abs(obs)) + 1) / (B_perm + 1))
    }
    # Unpaired
    if (length(baseline) < 2 || length(closure) < 2) return(NA_real_)
    if (test_method == "ttest") {
      # Welch's two-sample t-test (var.equal = FALSE) — does not assume
      # equal variances between baseline and closure simulations.
      return(
        stats::t.test(
          closure,
          baseline,
          var.equal = FALSE,
          conf.level = conf_level
        )$p.value
      )
    }
    # Label-shuffle permutation on the difference of means
    obs <- mean(closure) - mean(baseline)
    combined <- c(baseline, closure)
    n_b <- length(baseline)
    n_total <- length(combined)
    perm <- replicate(B_perm, {
      idx <- sample.int(n_total)
      mean(combined[idx[(n_b + 1):n_total]]) -
        mean(combined[idx[1:n_b]])
    })
    (sum(abs(perm) >= abs(obs)) + 1) / (B_perm + 1)
  }

  test_results <- pct_change_by_sim |>
    dplyr::group_by(run_type, metric) |>
    dplyr::group_modify(
      ~ tibble::tibble(p.value = run_test(.x$baseline, .x$closure))
    ) |>
    dplyr::ungroup()

  if (p_adjust_method != "none") {
    test_results <- test_results |>
      dplyr::group_by(run_type) |>
      dplyr::mutate(
        p.value = stats::p.adjust(.data$p.value, method = p_adjust_method)
      ) |>
      dplyr::ungroup()
  }

  test_results <- test_results |>
    dplyr::mutate(significant = .data$p.value < alpha_sig)

  # Metric labels & order (percent-based; drops net_profit if absolute requested later)
  metric_labels <- c(
    "total_fishing_effort" = "Fishing effort",
    "steaming_effort" = "Steaming effort",
    "total_timeatsea" = "Total time at sea",
    "traveled_dist" = "Distance traveled",
    "total_catch" = "Total catch",
    "total_explicit_catch" = "Catch of\nDTS species",
    "non_dts_catch" = "Catch of\nnon-DTS species",
    "total_revenue" = "Total revenue",
    "total_explicit_revenue" = "Revenue from\nDTS species",
    "non_dts_revenue" = "Revenue from\nnon-DTS species",
    "net_profit" = "Net profit"
  )

  metric_order <- c(
    "Fishing effort",
    "Steaming effort",
    "Total time at sea",
    "Distance traveled",
    "Total catch",
    "Catch of\nDTS species",
    "Catch of\nnon-DTS species",
    "Total revenue",
    "Revenue from\nDTS species",
    "Revenue from\nnon-DTS species",
    "Net profit"
  )

  metric_group_levels <- c("Other metrics", "Net profit")

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::filter(.data$metric %in% names(metric_labels)) |>
    dplyr::mutate(
      metric_label = metric_labels[metric],
      metric_label = factor(.data$metric_label, levels = metric_order),
      run_type = factor(.data$run_type, levels = run_labels),
      metric_group = dplyr::if_else(
        .data$metric == "net_profit",
        "Net profit",
        "Other metrics"
      ),
      metric_group = factor(.data$metric_group, levels = metric_group_levels)
    )

  # Clip to Tukey whiskers for display (whiskers computed across runs so both share scale)
  whisk_df <- pct_change_by_sim |>
    dplyr::group_by(metric_label) |>
    dplyr::group_modify(~ whisk_limits(.x$pct_change)) |>
    dplyr::ungroup()

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::left_join(whisk_df, by = "metric_label") |>
    dplyr::mutate(
      percent_change_plot = dplyr::if_else(
        is.finite(.data$pct_change) &
          is.finite(.data$whisk_low) &
          is.finite(.data$whisk_high),
        pmin(pmax(.data$pct_change, .data$whisk_low), .data$whisk_high),
        .data$pct_change
      )
    )

  # Per-(run_type, metric) mean-of-sim-changes and change-of-means, + direction
  mean_df <- pct_change_by_sim |>
    dplyr::group_by(run_type, metric_label, metric_group) |>
    dplyr::summarise(
      mean_pct = mean(.data$pct_change, na.rm = TRUE),
      .groups = "drop"
    )

  pct_of_means_df <- pct_change_by_sim |>
    dplyr::group_by(run_type, metric_label, metric_group, metric) |>
    dplyr::summarise(
      mean_baseline = mean(.data$baseline, na.rm = TRUE),
      mean_closure = mean(.data$closure, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      pct_of_means = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          (.data$mean_closure - .data$mean_baseline) / 1e6,
        is.finite(.data$mean_baseline) & .data$mean_baseline != 0 ~
          100 *
          (.data$mean_closure - .data$mean_baseline) /
          abs(.data$mean_baseline),
        TRUE ~ NA_real_
      ),
      direction = dplyr::if_else(
        is.finite(.data$pct_of_means) & .data$pct_of_means >= 0,
        "positive",
        "negative"
      )
    )

  # Significance markers (per run_type, per metric)
  sig_annotations <- test_results |>
    dplyr::mutate(
      metric_label = metric_labels[metric],
      metric_label = factor(.data$metric_label, levels = metric_order),
      run_type = factor(.data$run_type, levels = run_labels),
      metric_group = dplyr::if_else(
        .data$metric == "net_profit",
        "Net profit",
        "Other metrics"
      ),
      metric_group = factor(.data$metric_group, levels = metric_group_levels)
    ) |>
    dplyr::filter(!is.na(.data$metric_label), .data$significant)

  # Shared y-limits per metric_group across runs (based on whisker-clipped values)
  y_limits_by_group <- pct_change_by_sim |>
    dplyr::group_by(metric_group) |>
    dplyr::summarise(
      y_min = min(percent_change_plot, na.rm = TRUE),
      y_max = max(percent_change_plot, na.rm = TRUE),
      .groups = "drop"
    )

  get_ylim <- function(group_label) {
    row <- dplyr::filter(y_limits_by_group, .data$metric_group == group_label)
    if (nrow(row) == 0 || !is.finite(row$y_min) || !is.finite(row$y_max)) {
      return(NULL)
    }
    span <- row$y_max - row$y_min
    pad <- if (span > 0) span * 0.15 else 1
    c(row$y_min - pad, row$y_max + pad)
  }

  build_subplot <- function(group_label, run_label, show_legend, show_x) {
    sub_pct <- pct_change_by_sim |>
      dplyr::filter(
        .data$metric_group == group_label,
        .data$run_type == run_label
      ) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_mean <- mean_df |>
      dplyr::filter(
        .data$metric_group == group_label,
        .data$run_type == run_label
      ) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_pom <- pct_of_means_df |>
      dplyr::filter(
        .data$metric_group == group_label,
        .data$run_type == run_label
      ) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_sig <- sig_annotations |>
      dplyr::filter(
        .data$metric_group == group_label,
        .data$run_type == run_label
      ) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))

    p <- ggplot2::ggplot(
      sub_pct,
      ggplot2::aes(x = .data$metric_label, y = .data$percent_change_plot)
    ) +
      ggplot2::geom_hline(yintercept = 0, linewidth = 0.2) +
      ggplot2::geom_boxplot(
        fill = "grey88",
        width = 0.6,
        outlier.shape = NA,
        linewidth = 0.25
      ) +
      ggplot2::geom_point(
        data = sub_mean,
        ggplot2::aes(x = .data$metric_label, y = .data$mean_pct),
        inherit.aes = FALSE,
        size = 1.5,
        shape = 19,
        color = "grey60"
      ) +
      ggplot2::geom_point(
        data = sub_pom,
        ggplot2::aes(
          x = .data$metric_label,
          y = .data$pct_of_means,
          fill = .data$direction
        ),
        inherit.aes = FALSE,
        size = 2.5,
        shape = 23
      ) +
      ggplot2::geom_text(
        data = sub_sig,
        ggplot2::aes(x = .data$metric_label, label = "*"),
        y = Inf,
        inherit.aes = FALSE,
        vjust = 1.5,
        size = 7,
        fontface = "bold"
      ) +
      ggplot2::scale_y_continuous(
        labels = function(x) {
          ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
        },
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::coord_cartesian(ylim = get_ylim(group_label)) +
      ggplot2::scale_fill_manual(
        values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
        labels = c(
          "positive" = "Positive change",
          "negative" = "Negative change"
        ),
        name = "* Significant differences",
        na.value = "grey70",
        guide = if (show_legend) ggplot2::guide_legend(nrow = 1) else "none"
      ) +
      ggplot2::labs(x = NULL, y = NULL) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = if (show_x) {
          ggplot2::element_text(angle = 45, hjust = 1, size = 11)
        } else {
          ggplot2::element_blank()
        },
        axis.ticks.x = if (show_x) {
          ggplot2::element_line()
        } else {
          ggplot2::element_blank()
        },
        axis.title.y = ggplot2::element_blank(),
        legend.position = if (show_legend) "top" else "none",
        legend.justification = "center",
        legend.key.width = grid::unit(0.5, "cm"),
        legend.key.height = grid::unit(0.4, "cm"),
        legend.text = ggplot2::element_text(size = 9),
        legend.title = ggplot2::element_text(size = 9),
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
    p
  }

  n_left <- length(unique(
    dplyr::filter(
      pct_change_by_sim,
      .data$metric_group == "Other metrics"
    )$metric_label
  ))
  n_right <- length(unique(
    dplyr::filter(
      pct_change_by_sim,
      .data$metric_group == "Net profit"
    )$metric_label
  ))

  add_title <- function(plot, title_text) {
    plot +
      ggplot2::ggtitle(title_text) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(
          size = 12,
          face = "bold",
          hjust = 0.5,
          margin = ggplot2::margin(b = 2)
        )
      )
  }

  subplots <- list()
  for (i in seq_along(run_labels)) {
    run_label <- run_labels[i]
    show_x <- (i == length(run_labels))
    left_p <- build_subplot(
      "Other metrics",
      run_label,
      show_legend = FALSE,
      show_x = show_x
    )
    right_p <- build_subplot(
      "Net profit",
      run_label,
      show_legend = FALSE,
      show_x = show_x
    )
    # Title on the left plot of each row (appears centered over that panel)
    left_p <- add_title(left_p, run_label)
    subplots <- c(subplots, list(left_p, right_p))
  }

  body_plot <- patchwork::wrap_plots(
    subplots,
    ncol = 2,
    widths = c(max(n_left, 1), max(n_right, 1)),
    heights = rep(1, length(run_labels))
  )

  # Single legend: render a one-row dummy plot with only the legend
  legend_plot <- ggplot2::ggplot(
    pct_of_means_df,
    ggplot2::aes(
      x = .data$metric_label,
      y = .data$pct_of_means,
      fill = .data$direction
    )
  ) +
    ggplot2::geom_point(shape = 23, size = 2.5) +
    ggplot2::scale_fill_manual(
      values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
      labels = c(
        "positive" = "Positive change",
        "negative" = "Negative change"
      ),
      name = "* Significant differences",
      na.value = "grey70",
      guide = ggplot2::guide_legend(nrow = 1)
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "center",
      legend.key.width = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.4, "cm"),
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9)
    )
  legend_grob <- cowplot::get_legend(legend_plot)

  # Shared rotated y-axis title on the left
  y_title_grob <- grid::textGrob(
    "Change (closure vs baseline, %)",
    rot = 90,
    gp = grid::gpar(fontsize = 12, fontface = "bold")
  )

  body_with_y <- patchwork::wrap_plots(
    patchwork::wrap_elements(y_title_grob),
    body_plot,
    nrow = 1,
    widths = c(0.03, 1)
  )

  diff_plot <- patchwork::wrap_plots(
    patchwork::wrap_elements(legend_grob),
    body_with_y,
    ncol = 1,
    heights = c(0.06, 1)
  )

  return(list(
    change_plot = diff_plot,
    test_results = test_results,
    pct_change_by_sim = pct_change_by_sim
  ))
}

# Slope / dumbbell variant of generate_scenario_summary_comparison_boxplot ----
#
# Reuses the exact same aggregation and significance machinery, but instead of
# stacked boxplot rows it shows, per metric, a horizontal segment connecting two
# dots: left = run 1 (e.g. Movement) % change vs BAU, right = run 2
# (e.g. No-closure-diffusion) % change vs BAU. The slope length and direction
# reads as the movement effect.
generate_scenario_summary_slope_plot <- function(
  loglike_scenarios_outputs_list,
  run_labels = names(loglike_scenarios_outputs_list),
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  conf_level = 0.95,
  profit_units = "percent",
  paired = TRUE,
  test_method = "ttest",
  palette = list(
    positive = list(color = "#bb4949", alpha = 0.45),
    negative = list(color = "#2166AC", alpha = 0.20)
  )
) {
  stopifnot(length(loglike_scenarios_outputs_list) == 2)
  stopifnot(length(run_labels) == 2)

  # Delegate to the existing function for all the data work (aggregation,
  # significance machinery, metric labels). `paired`, `test_method`, and
  # `p_adjust_method` are forwarded so the slope figure uses the same test
  # the caller wants.
  base <- generate_scenario_summary_comparison_boxplot(
    loglike_scenarios_outputs_list = loglike_scenarios_outputs_list,
    run_labels = run_labels,
    alpha_sig = alpha_sig,
    p_adjust_method = p_adjust_method,
    conf_level = conf_level,
    profit_units = profit_units,
    paired = paired,
    test_method = test_method
  )

  pct_change_by_sim <- base$pct_change_by_sim
  test_results <- base$test_results

  # Collapse multi-line metric labels (\n) into single-line versions and reorder
  # so catch / revenue pairs sit next to each other within each grouping.
  label_recode <- c(
    "Catch of\nDTS species" = "Catch of DTS species",
    "Revenue from\nDTS species" = "Revenue from DTS species",
    "Catch of\nnon-DTS species" = "Catch of non-DTS species",
    "Revenue from\nnon-DTS species" = "Revenue from non-DTS species"
  )
  custom_metric_order <- c(
    "Fishing effort",
    "Steaming effort",
    "Total time at sea",
    "Distance traveled",
    "Total catch",
    "Total revenue",
    "Catch of DTS species",
    "Revenue from DTS species",
    "Catch of non-DTS species",
    "Revenue from non-DTS species",
    "Net profit"
  )
  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::mutate(
      metric_label = as.character(.data$metric_label),
      metric_label = dplyr::if_else(
        .data$metric_label %in% names(label_recode),
        label_recode[.data$metric_label],
        .data$metric_label
      ),
      metric_label = factor(
        .data$metric_label,
        levels = intersect(
          custom_metric_order,
          unique(.data$metric_label)
        )
      )
    )

  # Mean % change vs BAU per (run_type, metric_label) — reduce sims to a single
  # point per run so the slope is readable.
  point_df <- pct_change_by_sim |>
    dplyr::group_by(run_type, metric_label, metric_group, metric) |>
    dplyr::summarise(
      mean_pct = mean(.data$pct_change, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      run_type = factor(.data$run_type, levels = run_labels)
    )

  # Wide table for the connecting segments: one row per metric with the two
  # endpoints. Names are the (sanitized) run_labels.
  segment_df <- point_df |>
    dplyr::select(metric_label, metric_group, metric, run_type, mean_pct) |>
    tidyr::pivot_wider(
      names_from = run_type,
      values_from = mean_pct
    ) |>
    dplyr::rename(
      x_first = !!run_labels[1],
      x_second = !!run_labels[2]
    ) |>
    dplyr::mutate(
      gap = .data$x_second - .data$x_first,
      gap_direction = dplyr::if_else(.data$gap >= 0, "positive", "negative")
    )

  # Per-run significance: attach each run's t-test flag to its own point so the
  # asterisk can sit next to the dot it belongs to.
  point_df <- point_df |>
    dplyr::left_join(
      dplyr::select(
        test_results,
        .data$run_type,
        .data$metric,
        .data$significant
      ),
      by = c("run_type", "metric")
    ) |>
    dplyr::mutate(
      significant = dplyr::coalesce(.data$significant, FALSE)
    )

  # Reverse metric order so the first metric ends up at the top when flipped to y-axis.
  metric_levels_now <- levels(point_df$metric_label)
  point_df <- point_df |>
    dplyr::mutate(
      metric_label = factor(.data$metric_label, levels = rev(metric_levels_now))
    )
  segment_df <- segment_df |>
    dplyr::mutate(
      metric_label = factor(.data$metric_label, levels = rev(metric_levels_now))
    )

  # Colour scheme: keep the increase/decrease semantics, define a dark (point)
  # and light (segment) shade per direction so the line "fades into" the dot.
  # Dark shades come from the shared `palette` arg (defaults to the same
  # red/blue used by the boxplots); the light shade for the segment is
  # derived by lightening the base colour.
  lighten_hex <- function(hex, amount = 0.65) {
    rgb_mat <- grDevices::col2rgb(hex) / 255
    light <- rgb_mat + (1 - rgb_mat) * amount
    grDevices::rgb(light[1], light[2], light[3])
  }
  dir_palette <- list(
    positive = list(
      dark = palette$positive$color,
      light = lighten_hex(palette$positive$color)
    ),
    negative = list(
      dark = palette$negative$color,
      light = lighten_hex(palette$negative$color)
    )
  )

  segment_df <- segment_df |>
    dplyr::mutate(
      seg_color = dplyr::if_else(
        .data$gap_direction == "positive",
        dir_palette$positive$light,
        dir_palette$negative$light
      )
    )

  # Anchor point (first scenario) — filled disc in the light direction shade
  # (matches the segment). Endpoint point (second scenario) — filled disc in
  # the dark direction shade.
  point_df <- point_df |>
    dplyr::left_join(
      dplyr::select(segment_df, .data$metric_label, .data$gap_direction),
      by = "metric_label"
    ) |>
    dplyr::mutate(
      is_endpoint = .data$run_type == run_labels[2],
      pt_dark = dplyr::if_else(
        .data$gap_direction == "positive",
        dir_palette$positive$dark,
        dir_palette$negative$dark
      ),
      pt_light = dplyr::if_else(
        .data$gap_direction == "positive",
        dir_palette$positive$light,
        dir_palette$negative$light
      ),
      pt_fill = dplyr::if_else(.data$is_endpoint, .data$pt_dark, .data$pt_light)
    )

  # Single panel — metrics on the y-axis, % change on the x-axis. Net profit
  # shares the same x-scale so the dominant range (~ -20 / +30) sets the
  # extents and the small metrics compress naturally toward zero.
  slope_plot <- ggplot2::ggplot() +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.3,
      color = "grey60",
      linetype = "dashed"
    ) +
    ggplot2::geom_segment(
      data = segment_df,
      ggplot2::aes(
        y = .data$metric_label,
        yend = .data$metric_label,
        x = .data$x_first,
        xend = .data$x_second,
        color = .data$gap_direction
      ),
      linewidth = 2.5,
      lineend = "round"
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(point_df, !.data$is_endpoint),
      ggplot2::aes(
        y = .data$metric_label,
        x = .data$mean_pct
      ),
      colour = dplyr::filter(point_df, !.data$is_endpoint)$pt_fill,
      shape = 19,
      size = 3.8
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(point_df, .data$is_endpoint),
      ggplot2::aes(
        y = .data$metric_label,
        x = .data$mean_pct
      ),
      colour = dplyr::filter(point_df, .data$is_endpoint)$pt_fill,
      shape = 19,
      size = 4
    ) +
    ggplot2::geom_text(
      data = dplyr::filter(point_df, .data$significant),
      ggplot2::aes(
        y = .data$metric_label,
        x = .data$mean_pct,
        label = "*"
      ),
      nudge_x = 0.1,
      nudge_y = 0.2,
      size = 5,
      fontface = "plain"
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "positive" = dir_palette$positive$light,
        "negative" = dir_palette$negative$light
      ),
      labels = c("positive" = "Increase", "negative" = "Decrease"),
      name = "Change direction:"
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(
      labels = function(x) {
        ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
      },
      expand = ggplot2::expansion(mult = c(0.05, 0.08))
    ) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(1.5, 1.5))) +
    ggplot2::labs(x = "Mean change relative to BAU (%)", y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 10),
      axis.text.x = ggplot2::element_text(size = 10),
      axis.ticks.length.x = grid::unit(0, "pt"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold"),
      legend.position = "top",
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 9),
      plot.margin = ggplot2::margin(4, 8, 4, 4)
    )

  # Scenario legend — two filled discs distinguished by shade (light = first
  # run, dark = second run). Drawn off-canvas via a zero-size geom_point and
  # revived through override.aes so it serves purely as a legend swatch.
  scenario_legend_df <- data.frame(
    run_type = factor(run_labels, levels = run_labels)
  )
  scenario_swatch <- stats::setNames(c("grey75", "grey25"), run_labels)

  slope_plot <- slope_plot +
    ggplot2::geom_point(
      data = scenario_legend_df,
      ggplot2::aes(x = 0, y = 1, alpha = .data$run_type),
      size = 0,
      inherit.aes = FALSE
    ) +
    ggplot2::scale_alpha_manual(
      values = stats::setNames(c(1, 1), run_labels),
      name = "Scenario:",
      guide = ggplot2::guide_legend(
        order = 1,
        override.aes = list(
          size = 3.4,
          shape = 21,
          color = NA,
          fill = scenario_swatch
        )
      )
    ) +
    ggplot2::guides(
      color = ggplot2::guide_legend(
        order = 2,
        override.aes = list(
          linewidth = 3,
          lineend = "round"
        )
      )
    )

  list(
    slope_plot = slope_plot,
    point_df = point_df,
    segment_df = segment_df,
    test_results = test_results
  )
}

# Direct comparison: no-closure-diffusion closure vs movement closure ----
#
# Same metrics and styling as generate_scenario_summary_comparison_boxplot, but
# computes percent change between the two *closure* runs paired by simulation
# (reference = movement closure, contrast = no-closure-diffusion closure)
# instead of each scenario vs its baseline. Single-row plot (no per-run rows).
generate_closure_vs_closure_comparison_boxplot <- function(
  loglike_reference_closure,
  loglike_contrast_closure,
  reference_label = "Movement closure",
  contrast_label = "No-closure-difussion closure",
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  conf_level = 0.95,
  profit_units = "percent"
) {
  stopifnot(profit_units %in% c("percent", "absolute"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )

  # Per-simulation aggregation for a single closure scenario data frame.
  aggregate_sims_one <- function(loglike_scenario) {
    cols <- names(loglike_scenario)
    disc_suffixes <- stringr::str_remove(
      stringr::str_subset(cols, "^disc\\."),
      "^disc\\."
    )
    pop_explicit_variables <- paste0("pop.", disc_suffixes)

    loglike_scenario |>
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
        }
      ) |>
      dplyr::group_by(VE_REF, simulation) |>
      dplyr::summarise(
        total_timeatsea = sum(timeatsea, na.rm = TRUE),
        steamtime = sum(cumsteaming, na.rm = TRUE),
        fishingtime = total_timeatsea - steamtime,
        total_catch = sum(total_catch, na.rm = TRUE) / 1000,
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE) / 1000,
        traveled_dist = sum(traveled_dist, na.rm = TRUE),
        total_revenue = sum(rev_from_av_prices, na.rm = TRUE),
        total_explicit_revenue = sum(
          rev_explicit_from_av_prices,
          na.rm = TRUE
        ),
        net_profit = dplyr::last(NetProfit),
        .groups = "drop"
      ) |>
      dplyr::group_by(simulation) |>
      dplyr::summarise(
        total_fishing_effort = sum(fishingtime, na.rm = TRUE),
        steaming_effort = sum(steamtime, na.rm = TRUE),
        total_catch = sum(total_catch, na.rm = TRUE),
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE),
        total_timeatsea = sum(total_timeatsea, na.rm = TRUE),
        traveled_dist = sum(traveled_dist, na.rm = TRUE),
        total_revenue = sum(total_revenue, na.rm = TRUE),
        total_explicit_revenue = sum(total_explicit_revenue, na.rm = TRUE),
        net_profit = sum(net_profit, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        non_dts_catch = total_catch - total_explicit_catch,
        non_dts_revenue = total_revenue - total_explicit_revenue
      )
  }

  whisk_limits <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 1) {
      return(tibble::tibble(whisk_low = NA_real_, whisk_high = NA_real_))
    }
    qs <- stats::quantile(x, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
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

  # Pull the closure data frame from a scenarios list (named "diffusePopN" or
  # "closure"), so we accept the same per-run structure used elsewhere.
  pick_closure <- function(loglike_scenarios) {
    nm <- names(loglike_scenarios)
    pick <- intersect(c("closure", "diffusePopN"), nm)
    if (length(pick) == 0) {
      stop("Could not find a closure scenario (closure/diffusePopN) in input.")
    }
    loglike_scenarios[[pick[1]]]
  }

  ref_df <- aggregate_sims_one(pick_closure(loglike_reference_closure))
  con_df <- aggregate_sims_one(pick_closure(loglike_contrast_closure))

  to_long <- function(df) {
    tidyr::pivot_longer(
      df,
      cols = -simulation,
      names_to = "metric",
      values_to = "value"
    )
  }

  pct_change_by_sim <- dplyr::inner_join(
    to_long(ref_df) |> dplyr::rename(reference = value),
    to_long(con_df) |> dplyr::rename(contrast = value),
    by = c("simulation", "metric")
  ) |>
    dplyr::filter(is.finite(.data$reference), is.finite(.data$contrast)) |>
    dplyr::mutate(
      pct_change = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          (.data$contrast - .data$reference) / 1e6,
        is.finite(.data$reference) & .data$reference != 0 ~
          100 * (.data$contrast - .data$reference) / abs(.data$reference),
        TRUE ~ NA_real_
      )
    )

  # Paired t-test per metric (contrast - reference)
  test_results <- pct_change_by_sim |>
    dplyr::group_by(metric) |>
    dplyr::group_modify(
      ~ {
        d <- .x$contrast - .x$reference
        d <- d[is.finite(d)]
        if (length(d) < 2) {
          tibble::tibble(p.value = NA_real_)
        } else {
          tibble::tibble(
            p.value = stats::t.test(d, conf.level = conf_level)$p.value
          )
        }
      }
    ) |>
    dplyr::ungroup()

  if (p_adjust_method != "none") {
    test_results <- test_results |>
      dplyr::mutate(
        p.value = stats::p.adjust(.data$p.value, method = p_adjust_method)
      )
  }

  test_results <- test_results |>
    dplyr::mutate(significant = .data$p.value < alpha_sig)

  metric_labels <- c(
    "total_fishing_effort" = "Fishing effort",
    "steaming_effort" = "Steaming effort",
    "total_timeatsea" = "Total time at sea",
    "traveled_dist" = "Distance traveled",
    "total_catch" = "Total catch",
    "total_explicit_catch" = "Catch of\nDTS species",
    "non_dts_catch" = "Catch of\nnon-DTS species",
    "total_revenue" = "Total revenue",
    "total_explicit_revenue" = "Revenue from\nDTS species",
    "non_dts_revenue" = "Revenue from\nnon-DTS species",
    "net_profit" = "Net profit"
  )

  metric_order <- c(
    "Fishing effort",
    "Steaming effort",
    "Total time at sea",
    "Distance traveled",
    "Total catch",
    "Catch of\nDTS species",
    "Catch of\nnon-DTS species",
    "Total revenue",
    "Revenue from\nDTS species",
    "Revenue from\nnon-DTS species",
    "Net profit"
  )

  metric_group_levels <- c("Other metrics", "Net profit")

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::filter(.data$metric %in% names(metric_labels)) |>
    dplyr::mutate(
      metric_label = metric_labels[metric],
      metric_label = factor(.data$metric_label, levels = metric_order),
      metric_group = dplyr::if_else(
        .data$metric == "net_profit",
        "Net profit",
        "Other metrics"
      ),
      metric_group = factor(.data$metric_group, levels = metric_group_levels)
    )

  whisk_df <- pct_change_by_sim |>
    dplyr::group_by(metric_label) |>
    dplyr::group_modify(~ whisk_limits(.x$pct_change)) |>
    dplyr::ungroup()

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::left_join(whisk_df, by = "metric_label") |>
    dplyr::mutate(
      percent_change_plot = dplyr::if_else(
        is.finite(.data$pct_change) &
          is.finite(.data$whisk_low) &
          is.finite(.data$whisk_high),
        pmin(pmax(.data$pct_change, .data$whisk_low), .data$whisk_high),
        .data$pct_change
      )
    )

  mean_df <- pct_change_by_sim |>
    dplyr::group_by(metric_label, metric_group) |>
    dplyr::summarise(
      mean_pct = mean(.data$pct_change, na.rm = TRUE),
      .groups = "drop"
    )

  pct_of_means_df <- pct_change_by_sim |>
    dplyr::group_by(metric_label, metric_group, metric) |>
    dplyr::summarise(
      mean_reference = mean(.data$reference, na.rm = TRUE),
      mean_contrast = mean(.data$contrast, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      pct_of_means = dplyr::case_when(
        metric == "net_profit" & profit_units == "absolute" ~
          (.data$mean_contrast - .data$mean_reference) / 1e6,
        is.finite(.data$mean_reference) & .data$mean_reference != 0 ~
          100 *
          (.data$mean_contrast - .data$mean_reference) /
          abs(.data$mean_reference),
        TRUE ~ NA_real_
      ),
      direction = dplyr::if_else(
        is.finite(.data$pct_of_means) & .data$pct_of_means >= 0,
        "positive",
        "negative"
      )
    )

  sig_annotations <- test_results |>
    dplyr::mutate(
      metric_label = metric_labels[metric],
      metric_label = factor(.data$metric_label, levels = metric_order),
      metric_group = dplyr::if_else(
        .data$metric == "net_profit",
        "Net profit",
        "Other metrics"
      ),
      metric_group = factor(.data$metric_group, levels = metric_group_levels)
    ) |>
    dplyr::filter(!is.na(.data$metric_label), .data$significant)

  y_limits_by_group <- pct_change_by_sim |>
    dplyr::group_by(metric_group) |>
    dplyr::summarise(
      y_min = min(percent_change_plot, na.rm = TRUE),
      y_max = max(percent_change_plot, na.rm = TRUE),
      .groups = "drop"
    )

  get_ylim <- function(group_label) {
    row <- dplyr::filter(y_limits_by_group, .data$metric_group == group_label)
    if (nrow(row) == 0 || !is.finite(row$y_min) || !is.finite(row$y_max)) {
      return(NULL)
    }
    span <- row$y_max - row$y_min
    pad <- if (span > 0) span * 0.15 else 1
    c(row$y_min - pad, row$y_max + pad)
  }

  build_subplot <- function(group_label, show_x) {
    sub_pct <- pct_change_by_sim |>
      dplyr::filter(.data$metric_group == group_label) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_mean <- mean_df |>
      dplyr::filter(.data$metric_group == group_label) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_pom <- pct_of_means_df |>
      dplyr::filter(.data$metric_group == group_label) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))
    sub_sig <- sig_annotations |>
      dplyr::filter(.data$metric_group == group_label) |>
      dplyr::mutate(metric_label = droplevels(.data$metric_label))

    ggplot2::ggplot(
      sub_pct,
      ggplot2::aes(x = .data$metric_label, y = .data$percent_change_plot)
    ) +
      ggplot2::geom_hline(yintercept = 0, linewidth = 0.2) +
      ggplot2::geom_boxplot(
        fill = "grey88",
        width = 0.6,
        outlier.shape = NA,
        linewidth = 0.25
      ) +
      ggplot2::geom_point(
        data = sub_mean,
        ggplot2::aes(x = .data$metric_label, y = .data$mean_pct),
        inherit.aes = FALSE,
        size = 1.5,
        shape = 19,
        color = "grey60"
      ) +
      ggplot2::geom_point(
        data = sub_pom,
        ggplot2::aes(
          x = .data$metric_label,
          y = .data$pct_of_means,
          fill = .data$direction
        ),
        inherit.aes = FALSE,
        size = 2.5,
        shape = 23
      ) +
      ggplot2::geom_text(
        data = sub_sig,
        ggplot2::aes(x = .data$metric_label, label = "*"),
        y = Inf,
        inherit.aes = FALSE,
        vjust = 1.5,
        size = 7,
        fontface = "bold"
      ) +
      ggplot2::scale_y_continuous(
        labels = function(x) {
          ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
        },
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::coord_cartesian(ylim = get_ylim(group_label)) +
      ggplot2::scale_fill_manual(
        values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
        labels = c(
          "positive" = "Positive change",
          "negative" = "Negative change"
        ),
        name = "* Significant differences",
        na.value = "grey70",
        guide = "none"
      ) +
      ggplot2::labs(x = NULL, y = NULL) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = if (show_x) {
          ggplot2::element_text(angle = 45, hjust = 1, size = 11)
        } else {
          ggplot2::element_blank()
        },
        axis.ticks.x = if (show_x) {
          ggplot2::element_line()
        } else {
          ggplot2::element_blank()
        },
        axis.title.y = ggplot2::element_blank(),
        legend.position = "none",
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
  }

  n_left <- length(unique(
    dplyr::filter(
      pct_change_by_sim,
      .data$metric_group == "Other metrics"
    )$metric_label
  ))
  n_right <- length(unique(
    dplyr::filter(
      pct_change_by_sim,
      .data$metric_group == "Net profit"
    )$metric_label
  ))

  left_p <- build_subplot("Other metrics", show_x = TRUE)
  right_p <- build_subplot("Net profit", show_x = TRUE)

  body_plot <- patchwork::wrap_plots(
    list(left_p, right_p),
    ncol = 2,
    widths = c(max(n_left, 1), max(n_right, 1))
  )

  legend_plot <- ggplot2::ggplot(
    pct_of_means_df,
    ggplot2::aes(
      x = .data$metric_label,
      y = .data$pct_of_means,
      fill = .data$direction
    )
  ) +
    ggplot2::geom_point(shape = 23, size = 2.5) +
    ggplot2::scale_fill_manual(
      values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
      labels = c(
        "positive" = "Positive change",
        "negative" = "Negative change"
      ),
      name = "* Significant differences",
      na.value = "grey70",
      guide = ggplot2::guide_legend(nrow = 1)
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "center",
      legend.key.width = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.4, "cm"),
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9)
    )
  legend_grob <- cowplot::get_legend(legend_plot)

  y_title_grob <- grid::textGrob(
    sprintf("Change (%s vs %s, %%)", contrast_label, reference_label),
    rot = 90,
    gp = grid::gpar(fontsize = 12, fontface = "bold")
  )

  body_with_y <- patchwork::wrap_plots(
    patchwork::wrap_elements(y_title_grob),
    body_plot,
    nrow = 1,
    widths = c(0.03, 1)
  )

  diff_plot <- patchwork::wrap_plots(
    patchwork::wrap_elements(legend_grob),
    body_with_y,
    ncol = 1,
    heights = c(0.08, 1)
  )

  list(
    change_plot = diff_plot,
    test_results = test_results,
    pct_change_by_sim = pct_change_by_sim
  )
}

# Study area figures ----

create_study_area_figure <- function(
  general_directories_updated,
  closure_areas_file,
  generate_harbors_oi,
  dis_graph_area_sf
) {
  general <- general_directories_updated

  dts_port_oi_location <- generate_harbors_oi |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)

  coord_path <- file.path(
    general$main.path.param.gis,
    "GRAPH",
    "coord2.dat"
  )
  graph_path <- file.path(
    general$main.path.param.gis,
    "GRAPH",
    "graph2.dat"
  )

  coord <- unlist(read.table(coord_path))
  graph <- unlist(read.table(graph_path))

  part_length <- length(coord) %/% 3
  coord <- cbind(
    x = as.numeric(coord[1:part_length]),
    y = as.numeric(coord[(part_length + 1):(2 * part_length)]),
    harb = as.numeric(coord[(2 * part_length + 1):(3 * part_length)]),
    pt_graph = 1:part_length
  )

  part_length <- length(graph) %/% 3
  graph <- cbind(
    x = as.numeric(graph[1:part_length]),
    y = as.numeric(graph[(part_length + 1):(2 * part_length)]),
    harb = as.numeric(graph[(2 * part_length + 1):(3 * part_length)])
  )

  points_sf <- st_as_sf(
    data.frame(x = coord[, 1], y = coord[, 2]),
    coords = c("x", "y"),
    crs = 4326
  )
  segments_sf <- st_sfc(
    mapply(
      function(i, j) {
        st_linestring(rbind(coord[i + 1, ], coord[j + 1, ]))
      },
      graph[, 1],
      graph[, 2],
      SIMPLIFY = FALSE
    ),
    crs = 4326
  )

  points_sf <- st_zm(points_sf)
  segments_sf <- st_zm(segments_sf)

  california <- map_data("state", region = c("california"))

  california_bbox <- sf::st_bbox(sf::st_as_sf(
    california,
    coords = c("long", "lat"),
    crs = 4326
  ))

  closure_areas_sf <- st_read(closure_areas_file, quiet = TRUE) |>
    st_union() |>
    st_cast("POLYGON") |>
    st_sf(geometry = _) |>
    mutate(lease_area = c("Morro Bay \nlease area", "Humboldt \nlease area"))

  base_map <- ggplot() +
    geom_polygon(
      data = california,
      aes(x = long, y = lat, group = group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    geom_sf(
      data = closure_areas_sf,
      aes(geometry = geometry),
      fill = "grey",
      color = "blue",
      alpha = 0.9,
      lwd = 0.1
    ) +
    geom_sf_text(
      data = closure_areas_sf,
      aes(label = gsub("_", " ", lease_area)),
      nudge_x = -0.3,
      hjust = 1.2,
      bg.color = scales::alpha("white", 0.6),
      bg.r = 0.1,
      size = 3.5
    ) +
    geom_sf(data = dts_port_oi_location, color = "black", size = 1.5) +
    geom_sf_text(
      data = dts_port_oi_location,
      aes(label = gsub("_", " ", port_name)),
      nudge_x = 0.5,
      hjust = 0.1,
      vjust = -0.3,
      bg.color = scales::alpha("white", 0.6),
      bg.r = 0.1,
      size = 3
    ) +
    coord_sf(
      xlim = c(california_bbox["xmin"] - 4, california_bbox["xmax"]),
      ylim = c(california_bbox["ymin"], california_bbox["ymax"])
    ) +
    theme_minimal() +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(size = 12, face = "bold"),
      strip.text = element_text(hjust = 0, vjust = 3),
      panel.grid = element_blank(),
      panel.border = element_blank(),
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      legend.key.size = unit(0.5, "cm"),
      legend.spacing.y = unit(0.1, "cm"),
      legend.position = "top",
      legend.background = element_rect(
        fill = scales::alpha("white", 0.6),
        color = NA
      ),
      legend.box = "horizontal",
      plot.caption.position = "panel"
    )

  study_area_figure <- base_map +
    geom_sf(data = segments_sf, color = "blue", lwd = 0.01) +
    coord_sf(
      xlim = c(california_bbox["xmin"] - 4, california_bbox["xmax"]),
      ylim = c(california_bbox["ymin"], california_bbox["ymax"])
    )

  study_area_figure_zoom <- ggplot() +
    geom_sf(data = segments_sf, color = "blue", lwd = 0.05) +
    geom_sf(
      data = closure_areas_sf,
      aes(geometry = geometry),
      fill = "grey",
      color = "blue",
      alpha = 0.9,
      lwd = 0.1
    ) +
    theme_minimal() +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(size = 12, face = "bold"),
      strip.text = element_text(hjust = 0, vjust = 3),
      panel.grid = element_blank(),
      panel.border = element_blank(),
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background = element_rect(fill = "transparent", color = NA),
      legend.background = element_rect(
        fill = scales::alpha("white", 0.6),
        color = NA
      ),
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      legend.key.size = unit(0.5, "cm"),
      legend.spacing.y = unit(0.1, "cm"),
      legend.position = "top",
      legend.box = "horizontal",
      plot.caption.position = "panel"
    )

  bbox_list <- lapply(1:nrow(closure_areas_sf), function(i) {
    as.list(st_bbox(closure_areas_sf[i, ]))
  })
  names(bbox_list) <- gsub("\\s+", "_", closure_areas_sf$lease_area)

  adjust_bbox_list_custom_margin <- function(
    bbox_list,
    margin_left = 0.2,
    margin_right = 0.5,
    margin_bottom = 0.2,
    margin_top = 0.2
  ) {
    bbox_df <- do.call(
      rbind,
      lapply(bbox_list, function(b) {
        data.frame(xmin = b$xmin, xmax = b$xmax, ymin = b$ymin, ymax = b$ymax)
      })
    )
    bbox_df$width <- bbox_df$xmax - bbox_df$xmin
    bbox_df$height <- bbox_df$ymax - bbox_df$ymin
    max_width <- max(bbox_df$width)
    max_height <- max(bbox_df$height)
    adjusted_bbox_list <- lapply(seq_len(nrow(bbox_df)), function(i) {
      row <- bbox_df[i, ]
      cx <- (row$xmin + row$xmax) / 2
      cy <- (row$ymin + row$ymax) / 2
      list(
        xmin = cx - max_width * (0.5 + margin_left),
        xmax = cx + max_width * (0.5 + margin_right),
        ymin = cy - max_height * (0.5 + margin_bottom),
        ymax = cy + max_height * (0.5 + margin_top)
      )
    })
    names(adjusted_bbox_list) <- names(bbox_list)
    adjusted_bbox_list
  }

  adjusted_bboxes <- adjust_bbox_list_custom_margin(bbox_list)

  zoomed_plot_list <- list()
  for (bbox_name in names(adjusted_bboxes)) {
    bbox <- adjusted_bboxes[[bbox_name]]
    zoomed_plot_list[[bbox_name]] <- study_area_figure_zoom +
      coord_sf(xlim = c(bbox$xmin, bbox$xmax), ylim = c(bbox$ymin, bbox$ymax)) +
      ggtitle(gsub("_", " ", bbox_name)) +
      theme(plot.title = element_text(size = 10, face = "bold"))
  }

  column_plot <- wrap_plots(zoomed_plot_list[c(2, 1)], ncol = 1) +
    plot_layout(guides = "collect") &
    theme(plot.margin = margin(10, 1, 1, 1))

  displace_study_area_figure <- plot_grid(
    study_area_figure,
    ggdraw() +
      draw_plot(column_plot, x = -0.65, y = 0.05, width = 1.1, height = 1.1),
    ncol = 2,
    rel_widths = c(3, 1)
  )

  return(list(
    displace_study_area_figure = displace_study_area_figure
  ))
}


# Abundance change comparison (closure effect: scenario vs ncdscenario) ----
#
# Reproduces panels A and B from
# r/checks/abundance_grid_all_scenario_vs_ncdscenario.png:
#   Panel A = "Closure effect (scenario)"    — within run_version_a
#   Panel B = "Closure effect (ncdscenario)" — within run_version_b
# Each panel shows % change between final absolute abundance values
# (closure vs baseline), aggregated across all explicit species, by area
# (Total, Rest of domain, Humboldt, Morro Bay) at the terminal timestep.
# Parse all popnodes_inc_<simu>.dat files in a single (run, scenario) folder
# into one combined data.table. Used by pipeline 01 to materialize
# popnodes_*.rds intermediates so pipeline 02 doesn't have to reparse the
# raw .dat files at every run.
read_popnodes_outputs <- function(
  scenario_path,
  simus = paste0("simu", 1:50),
  nbstks = 6
) {
  all_data <- list()
  for (sim in simus) {
    fpath <- file.path(scenario_path, paste0("popnodes_inc_", sim, ".dat"))
    if (!file.exists(fpath)) {
      next
    }
    dt <- data.table::fread(fpath, header = FALSE, showProgress = FALSE)
    if (nrow(dt) == 0 || ncol(dt) == 0) {
      next
    }
    expected_ncol <- 4 + nbstks * 2
    if (ncol(dt) > expected_ncol) {
      dt <- dt[, 1:expected_ncol, with = FALSE]
    }
    stk_cols <- paste(
      rep(0:(nbstks - 1), each = 2),
      rep(c("N0", "B0"), nbstks),
      sep = "_"
    )
    colnames(dt) <- c("tstep", "idx_node", "long", "lat", stk_cols)
    dt[, simu := sim]
    all_data[[sim]] <- dt
  }
  data.table::rbindlist(all_data, use.names = TRUE)
}

generate_abundance_change_comparison <- function(
  species_distribution,
  closure_areas_file,
  popnodes_outputs,
  displace_raw_inputs_path,
  run_version_a = "california_scenario_paper_2.0",
  run_version_b = "california_ncdscenario_paper_2.0",
  scenarios = c("baseline", "closure"),
  paired_simus = NULL,
  target_tstep = 70129,
  popnodes_metric = "B0"
) {
  wgs84 <- "+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0"

  explicit_stocks <- data.frame(
    stk_id = 0:3,
    fao_code = c("SAB", "MIP", "SJZ", "SJU"),
    label = c(
      "Sablefish",
      "Dover sole",
      "Longspine thornyhead",
      "Shortspine thornyhead"
    ),
    stringsAsFactors = FALSE
  )

  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(.groups = "drop")
  sf::st_crs(closure_areas_sf) <- wgs84

  run_versions <- c(run_version_a, run_version_b)
  expected_keys <- as.vector(outer(run_versions, scenarios, paste, sep = "|"))
  missing_keys <- setdiff(expected_keys, names(popnodes_outputs))
  if (length(missing_keys) > 0) {
    stop(
      "popnodes_outputs is missing required keys: ",
      paste(missing_keys, collapse = ", ")
    )
  }
  all_dat <- popnodes_outputs[expected_keys]

  # Keep only replicates present in all scenarios within each run version,
  # then restrict to paired_simus if provided.
  for (rv in run_versions) {
    keys <- paste(rv, scenarios, sep = "|")
    common_simus <- Reduce(
      intersect,
      lapply(keys, function(k) unique(all_dat[[k]]$simu))
    )
    if (!is.null(paired_simus)) {
      common_simus <- intersect(common_simus, paired_simus)
    }
    for (k in keys) {
      all_dat[[k]] <- all_dat[[k]][simu %in% common_simus]
    }
  }

  avg_n0_by_node <- function(dat, ts_val, n_col) {
    sub <- dat[
      tstep == ts_val,
      .(idx_node, long, lat, N0 = get(n_col), simu)
    ]
    if (nrow(sub) == 0) {
      return(NULL)
    }
    avg <- sub[,
      .(mean_N0 = mean(N0, na.rm = TRUE)),
      by = .(idx_node, long, lat)
    ]
    avg[!is.na(mean_N0) & mean_N0 > 0]
  }

  # Lease-area abundance by (species, scenario, tstep, run_version, area)
  lease_area_results <- list()
  for (sc in scenarios) {
    for (rv in run_versions) {
      key <- paste(rv, sc, sep = "|")
      dat <- all_dat[[key]]
      for (i in seq_len(nrow(explicit_stocks))) {
        stk <- explicit_stocks$stk_id[i]
        stk_label <- explicit_stocks$label[i]
        fao_code <- explicit_stocks$fao_code[i]
        n_col <- paste0(stk, "_", popnodes_metric)
        if (!n_col %in% colnames(dat)) {
          next
        }
        if (!fao_code %in% names(species_distribution)) {
          next
        }

        avg_v <- avg_n0_by_node(dat, target_tstep, n_col)
        if (is.null(avg_v)) {
          next
        }

        node_sf <- sf::st_as_sf(
          avg_v,
          coords = c("long", "lat"),
          crs = wgs84
        )
        nodes_in_lease <- sf::st_join(node_sf, closure_areas_sf, left = FALSE)

        if (nrow(nodes_in_lease) > 0) {
          lease_agg <- nodes_in_lease |>
            sf::st_drop_geometry() |>
            dplyr::group_by(lease_area) |>
            dplyr::summarise(
              total_N0 = sum(mean_N0),
              .groups = "drop"
            )
        } else {
          lease_agg <- data.frame(
            lease_area = character(0),
            total_N0 = numeric(0)
          )
        }

        lease_area_results[[length(lease_area_results) + 1]] <- data.frame(
          species = stk_label,
          scenario = sc,
          tstep = target_tstep,
          run_version = rv,
          lease_area = "Total",
          total_N0 = sum(avg_v$mean_N0),
          stringsAsFactors = FALSE
        )
        rest_N0 <- sum(avg_v$mean_N0)
        for (la in c("Humboldt", "Morro Bay")) {
          row <- lease_agg |> dplyr::filter(lease_area == la)
          la_N0 <- if (nrow(row) > 0) row$total_N0 else 0
          rest_N0 <- rest_N0 - la_N0
          lease_area_results[[length(lease_area_results) + 1]] <- data.frame(
            species = stk_label,
            scenario = sc,
            tstep = target_tstep,
            run_version = rv,
            lease_area = la,
            total_N0 = la_N0,
            stringsAsFactors = FALSE
          )
        }
        lease_area_results[[length(lease_area_results) + 1]] <- data.frame(
          species = stk_label,
          scenario = sc,
          tstep = target_tstep,
          run_version = rv,
          lease_area = "Rest of domain",
          total_N0 = rest_N0,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  # t=0 abundances from species_distribution + Stock_abundances_at_szgroup.
  # A single flat copy is stored under displace_raw_inputs_path (the scenario
  # and ncdscenario runs ship byte-identical files), so we read it once and
  # reuse the totals for every run_version below.
  abund_file <- file.path(
    displace_raw_inputs_path,
    "Stock_abundances_at_szgroup_scenario.csv"
  )
  abund_szgroup <- read.csv(abund_file, header = TRUE, check.names = FALSE)
  total_N_per_sp <- setNames(
    rowSums(dplyr::select(abund_szgroup, -stock), na.rm = TRUE),
    abund_szgroup$stock
  )

  t0_results <- list()
  for (rv in run_versions) {
    for (i in seq_len(nrow(explicit_stocks))) {
      fao_code <- explicit_stocks$fao_code[i]
      stk_label <- explicit_stocks$label[i]
      if (!fao_code %in% names(species_distribution)) {
        next
      }
      if (!fao_code %in% names(total_N_per_sp)) {
        next
      }

      sp_grid <- species_distribution[[fao_code]]
      sf::st_crs(sp_grid) <- wgs84
      total_N <- total_N_per_sp[[fao_code]] * 1000

      sp_grid$avai <- sp_grid$GRIDCODE / sum(sp_grid$GRIDCODE, na.rm = TRUE)
      sp_grid$N0_t0 <- total_N * sp_grid$avai

      t0_results[[length(t0_results) + 1]] <- data.frame(
        species = stk_label,
        run_version = rv,
        lease_area = "Total",
        N0_t0 = sum(sp_grid$N0_t0, na.rm = TRUE),
        stringsAsFactors = FALSE
      )

      grid_in_lease <- sf::st_join(sp_grid, closure_areas_sf, left = FALSE)
      if (nrow(grid_in_lease) > 0) {
        lease_agg <- grid_in_lease |>
          sf::st_drop_geometry() |>
          dplyr::group_by(lease_area) |>
          dplyr::summarise(N0_t0 = sum(N0_t0, na.rm = TRUE), .groups = "drop")
      } else {
        lease_agg <- data.frame(
          lease_area = character(0),
          N0_t0 = numeric(0)
        )
      }

      rest_N0_t0 <- sum(sp_grid$N0_t0, na.rm = TRUE)
      for (la in c("Humboldt", "Morro Bay")) {
        row <- lease_agg |> dplyr::filter(lease_area == la)
        la_N0_t0 <- if (nrow(row) > 0) row$N0_t0 else 0
        rest_N0_t0 <- rest_N0_t0 - la_N0_t0
        t0_results[[length(t0_results) + 1]] <- data.frame(
          species = stk_label,
          run_version = rv,
          lease_area = la,
          N0_t0 = la_N0_t0,
          stringsAsFactors = FALSE
        )
      }
      t0_results[[length(t0_results) + 1]] <- data.frame(
        species = stk_label,
        run_version = rv,
        lease_area = "Rest of domain",
        N0_t0 = rest_N0_t0,
        stringsAsFactors = FALSE
      )
    }
  }
  t0_table <- do.call(rbind, t0_results)

  # Aggregate across all species
  df <- do.call(rbind, lease_area_results) |>
    dplyr::left_join(
      t0_table,
      by = c("species", "run_version", "lease_area")
    ) |>
    dplyr::group_by(scenario, tstep, run_version, lease_area) |>
    dplyr::summarise(
      total_N0 = sum(total_N0, na.rm = TRUE),
      N0_t0 = sum(N0_t0, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(tstep == target_tstep) |>
    dplyr::mutate(
      movement = dplyr::if_else(
        run_version == run_version_a,
        "Version A",
        "Version B"
      ),
      area = lease_area
    )

  lab_a <- "Closure with exchange"
  lab_b <- "Closure with no-exchange"

  # Closure effect (% change between final absolute abundances) per version
  abs_wide <- df |>
    dplyr::select(scenario, movement, area, total_N0) |>
    tidyr::pivot_wider(
      names_from = c(scenario, movement),
      values_from = total_N0,
      names_sep = "__"
    )

  cl_a_name <- lab_a
  cl_b_name <- lab_b

  pct_diffs <- abs_wide |>
    dplyr::mutate(
      !!cl_a_name := (.data[["closure__Version A"]] -
        .data[["baseline__Version A"]]) /
        .data[["baseline__Version A"]] *
        100,
      !!cl_b_name := (.data[["closure__Version B"]] -
        .data[["baseline__Version B"]]) /
        .data[["baseline__Version B"]] *
        100
    ) |>
    dplyr::select(area, dplyr::all_of(c(cl_a_name, cl_b_name)))

  diffs_long <- pct_diffs |>
    tidyr::pivot_longer(
      -area,
      names_to = "comparison",
      values_to = "pp_change"
    ) |>
    dplyr::mutate(
      area = factor(
        area,
        levels = c("Total", "Rest of domain", "Humboldt", "Morro Bay")
      ),
      comparison = factor(comparison, levels = c(cl_a_name, cl_b_name))
    )

  comp_colors <- setNames(c("#3b3b3b", "#3b3b3b"), c(cl_a_name, cl_b_name))
  comp_subtitles <- setNames(
    c(
      paste0("Closure vs. Baseline  |  ", lab_a),
      paste0("Closure vs. Baseline  |  ", lab_b)
    ),
    c(cl_a_name, cl_b_name)
  )

  y_range <- range(diffs_long$pp_change, na.rm = TRUE)
  y_pad <- diff(y_range) * 0.2
  shared_ylim <- c(y_range[1] - y_pad, y_range[2] + y_pad)

  val_fmt <- "%+.1f%%"
  axis_fmt <- function(x) sprintf("%+.0f", x)

  make_panel <- function(comp_name) {
    d <- diffs_long |> dplyr::filter(comparison == comp_name)
    col <- comp_colors[comp_name]

    ggplot2::ggplot(
      d,
      ggplot2::aes(x = area, y = pp_change, fill = area)
    ) +
      ggplot2::geom_col(width = 0.55, show.legend = FALSE) +
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = 0.4,
        colour = "grey60"
      ) +
      ggplot2::geom_text(
        ggplot2::aes(
          label = sprintf(val_fmt, pp_change),
          vjust = dplyr::if_else(pp_change >= 0, -0.4, 1.3)
        ),
        size = 3.2,
        fontface = "bold",
        colour = col
      ) +
      ggplot2::scale_fill_manual(
        values = c(
          "Total" = scales::alpha(col, 0.45),
          "Rest of domain" = scales::alpha(col, 0.60),
          "Humboldt" = scales::alpha(col, 0.75),
          "Morro Bay" = scales::alpha(col, 0.95)
        )
      ) +
      ggplot2::scale_y_continuous(
        limits = shared_ylim,
        labels = axis_fmt
      ) +
      ggplot2::labs(
        title = comp_name,
        x = NULL,
        y = "Abundance change from baseline (%)"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(
          face = "bold",
          colour = col,
          size = 11
        ),
        plot.subtitle = ggplot2::element_text(colour = "grey50", size = 8.5),
        panel.grid.major.x = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(size = 9),
        plot.background = ggplot2::element_rect(fill = "white", colour = NA)
      )
  }

  panel_a <- make_panel(cl_a_name)
  panel_b <- make_panel(cl_b_name)

  quantity_label_cap <- if (popnodes_metric == "N0") "Abundance" else "Biomass"
  quantity_label <- if (popnodes_metric == "N0") "abundance" else "biomass"

  combined <- (panel_a | panel_b) +
    patchwork::plot_annotation(
      theme = ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "white", colour = NA)
      )
    )

  list(
    panel_a = panel_a,
    panel_b = panel_b,
    combined = combined,
    data = diffs_long
  )
}

generate_lease_contribution_table <- function(
  vmslike_baseline,
  loglike_baseline,
  names_harbours_file,
  closure_areas_file
) {
  names_harbours <- read.table(names_harbours_file, header = TRUE) |>
    dplyr::rename(idx_node = node, harbour = name)

  closure_areas <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_zm() |>
    dplyr::mutate(
      lease_area = dplyr::if_else(
        .data$PROTRACT_1 == "Crescent City",
        "Humboldt",
        "Morro Bay"
      )
    ) |>
    dplyr::group_by(lease_area) |>
    dplyr::summarise(.groups = "drop") |>
    dplyr::filter(lease_area == "Humboldt")

  loglike_harbour <- loglike_baseline |>
    dplyr::left_join(names_harbours, by = "idx_node") |>
    dplyr::mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
    dplyr::select(simulation, trip_id, harbour) |>
    dplyr::distinct(simulation, trip_id, .keep_all = TRUE)

  sims <- unique(vmslike_baseline$simulation)

  sim_outputs <- lapply(sims, function(sim) {
    vms_fish <- vmslike_baseline |>
      dplyr::filter(simulation == sim, SI_STATE == 1) |>
      dplyr::mutate(
        trip_id = paste(VE_REF, tstep_dep, sep = "."),
        tdiff_h = 1
      ) |>
      dplyr::left_join(loglike_harbour, by = c("simulation", "trip_id")) |>
      dplyr::filter(!is.na(harbour)) |>
      sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

    # Closure membership flagged at the POINT level (no grid snapping) so
    # only points strictly inside the lease polygon count as closure effort.
    in_closure_pt <- lengths(suppressMessages(
      sf::st_intersects(vms_fish, closure_areas)
    )) >
      0

    vms_fish |>
      sf::st_drop_geometry() |>
      dplyr::mutate(in_closure_pt = in_closure_pt) |>
      dplyr::group_by(harbour) |>
      dplyr::summarise(
        tdiff_h = sum(tdiff_h, na.rm = TRUE),
        tdiff_h_closure = sum(in_closure_pt, na.rm = TRUE),
        .groups = "drop"
      )
  })

  combined <- dplyr::bind_rows(sim_outputs) |>
    dplyr::group_by(harbour) |>
    dplyr::summarise(
      tdiff_h = mean(tdiff_h, na.rm = TRUE),
      tdiff_h_closure = mean(tdiff_h_closure, na.rm = TRUE),
      .groups = "drop"
    )

  facet_labels <- c(
    "Crescent_City" = "Crescent City",
    "Eureka" = "Eureka",
    "Fort_Bragg" = "Fort Bragg",
    "Bodega_Bay" = "Bodega Bay",
    "San_Francisco" = "San Francisco",
    "Moss_Landing" = "Moss Landing",
    "Monterey" = "Monterey",
    "Morro_Bay" = "Morro Bay",
    "Santa_Barbara" = "Santa Barbara",
    "Oxnard" = "Oxnard",
    "Newport_Beach" = "Newport Beach",
    "Oceanside" = "Oceanside"
  )

  combined |>
    dplyr::rename(
      total_effort_h = tdiff_h,
      closure_effort_h = tdiff_h_closure
    ) |>
    dplyr::mutate(
      group_label = dplyr::coalesce(
        unname(facet_labels[harbour]),
        gsub("_", " ", harbour)
      ),
      closure_share = 100 * (closure_effort_h / total_effort_h)
    ) |>
    dplyr::filter(closure_effort_h > 0) |>
    dplyr::mutate(
      harbour = factor(
        harbour,
        levels = c(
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
      )
    ) |>
    dplyr::arrange(harbour) |>
    dplyr::select(group_label, closure_effort_h, closure_share)
}


## TESTING disagregated maps

calculate_leaseblock_vmslike_fe_by_grouping <- function(
  vmslike_scenarios_outputs,
  loglike_by_metier_scenarios_outputs,
  spatial_grid_path,
  scenario = "baseline",
  grouping_by = "metier" # Options: metier, harbour, lease_vessel
) {
  # Load lease blocks
  leaseblock <- st_read(spatial_grid_path) |>
    st_zm() |>
    suppressWarnings() |>
    suppressMessages() |>
    mutate(Index = row_number()) |>
    st_transform(crs = "+proj=longlat +datum=WGS84")

  # vmslike_scenarios_outputs is already a single scenario dataframe;
  # loglike_by_metier_scenarios_outputs is a named list keyed by scenario name
  loglike_by_metier_scenarios_outputs <- loglike_by_metier_scenarios_outputs[[
    scenario
  ]]

  # Get simulation names
  sims <- unique(vmslike_scenarios_outputs$simulation)

  # Store each simulation's output
  sim_outputs <- list()

  for (sim in sims) {
    # Prepare VMS data
    vms <- vmslike_scenarios_outputs |>
      filter(simulation == sim) |>
      mutate(tdiff_h = 1)

    vms.fish <- vms |>
      filter(SI_STATE == 1) |>
      mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
      rename(longitude = x, latitude = y)

    # Prepare logbook data
    loglike <- loglike_by_metier_scenarios_outputs |>
      filter(simulation == sim) |>
      mutate(trip_id = paste(VE_REF, tstep_dep, sep = "."))

    multi_metier_ids <- loglike |>
      filter(nb_metier_trip > 1) |>
      pull(trip_id) |>
      unique()

    max_metier_rows <- loglike |>
      filter(trip_id %in% multi_metier_ids) |>
      group_by(trip_id) |>
      filter(
        nb_metier_trip > 1,
        metier_freq == max(metier_freq, na.rm = TRUE)
      ) |>
      slice(1) |>
      ungroup()

    loglike <- loglike |>
      filter(!trip_id %in% multi_metier_ids) |>
      bind_rows(max_metier_rows)

    vms.fish <- vms.fish |>
      left_join(
        loglike |> dplyr::select(trip_id, !!sym(grouping_by)),
        by = "trip_id"
      )

    vms_points <- vms.fish |>
      st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

    int <- st_intersection(vms_points, leaseblock) |>
      suppressWarnings() |>
      suppressMessages()

    gridded_fe <- int |>
      group_by(!!sym(grouping_by), Index) |>
      summarise(tdiff_h = sum(tdiff_h), n_ship = n_distinct(VE_REF)) |>
      ungroup() |>
      st_drop_geometry() |>
      na.omit() |>
      left_join(leaseblock, by = "Index") |>
      st_as_sf()

    sim_outputs[[sim]] <- gridded_fe
  }

  # Combine outputs and average numeric columns
  combined <- bind_rows(sim_outputs, .id = "simulation")

  # Ensure all combinations of simulation and Index exist, filling with 0 where missing
  combined_complete <- combined %>%
    st_drop_geometry() %>%
    dplyr::select(-c(BLK_NUM, PROT_NUM, Shape_Leng, Shape_Area)) |>
    complete(
      simulation,
      !!sym(grouping_by),
      Index,
      fill = list(tdiff_h = 0, n_ship = 0)
    ) |>
    left_join(
      leaseblock |> dplyr::select(Index, geometry) |> distinct(Index, geometry),
      by = "Index"
    ) |>
    st_as_sf()

  averaged_output <- combined_complete |>
    group_by(
      !!sym(grouping_by),
      Index,
      geometry
    ) |>
    summarise(
      tdiff_h = mean(tdiff_h, na.rm = TRUE),
      n_ship = mean(n_ship, na.rm = TRUE),
      .groups = "drop"
    ) |>
    ungroup() |>
    filter(n_ship > 0, tdiff_h > 0) |>
    mutate(scenario = !!scenario)

  # Output list by metier + all
  vmslike_cumtime_leaseblock_metier <- list()

  for (value in unique(pull(averaged_output, !!sym(grouping_by)))) {
    vmslike_cumtime_leaseblock_metier[[paste0(
      paste("vms_cumtime_leaseblock_", grouping_by),
      value,
      "_final"
    )]] <- averaged_output |>
      filter(!!sym(grouping_by) == !!value)
  }

  vmslike_cumtime_leaseblock_metier[[
    "vms_cumtime_leaseblock_metier_all_final"
  ]] <-
    averaged_output |>
    group_by(Index) |>
    summarise(
      across(where(is.numeric), \(x) sum(x, na.rm = TRUE)),
      .groups = "drop"
    ) |>
    mutate(!!sym(grouping_by) := "all", scenario = !!scenario)

  vmslike_cumtime_leaseblock_metier[[
    "vms_cumtime_leaseblock_metier_full_simu"
  ]] <- combined_complete

  return(vmslike_cumtime_leaseblock_metier)
}

generate_fe_comparison_report_maps <- function(
  leaseblock_vmslike_fe_by_metier_closure,
  leaseblock_vmslike_fe_by_metier_baseline,
  closure_areas_file,
  mask_3rule,
  rule_3 = TRUE,
  break_type = "quantile",
  grouping_by = "metier"
) {
  # fe_displace <- do.call(
  #   rbind,
  #   c(
  #     leaseblock_vmslike_fe_by_metier_closure,
  #     leaseblock_vmslike_fe_by_metier_baseline
  #   )
  # )
  fe_displace <- do.call(
    rbind,
    c(
      leaseblock_vmslike_fe_by_metier_closure,
      leaseblock_vmslike_fe_by_metier_baseline
    ) %>%
      .[names(.) != "vms_cumtime_leaseblock_metier_full_simu"] # remove df containing data by simulation (used to evaluate spatial significance)
  )
  # Function to compute difference scenario for one metier
  compute_difference_sf <- function(m, fe_displace) {
    scenario_sf <- fe_displace |>
      filter(!!sym(grouping_by) == m, scenario == "closure")
    baseline_sf <- fe_displace |>
      filter(!!sym(grouping_by) == m, scenario == "baseline")

    # Join both directions to capture all matches
    comparison_left <- st_join(
      scenario_sf,
      baseline_sf,
      suffix = c("_closure", "_baseline"),
      join = st_equals
    )
    comparison_right <- st_join(
      baseline_sf,
      scenario_sf,
      suffix = c("_baseline", "_closure"),
      join = st_equals
    )
    comparison <- bind_rows(comparison_left, comparison_right) |>
      distinct()

    # Replace NA and compute difference
    comparison <- comparison |>
      mutate(
        tdiff_h_closure = replace_na(tdiff_h_closure, 0),
        tdiff_h_baseline = replace_na(tdiff_h_baseline, 0), # to amke sure all cells are represented in both scenarios
        fe_cumT_diff = tdiff_h_closure - tdiff_h_baseline
      )

    # Use the commented code below if you want to calculate % change instead of absolute difference
    # comparison <- comparison |>
    #   mutate(
    #     tdiff_h_baseline = if_else(tdiff_h_baseline < 1, 1, tdiff_h_baseline),
    #     tdiff_h_closure = if_else(tdiff_h_closure < 1, 1, tdiff_h_closure)
    #   )

    # comparison <- comparison |>
    #   mutate(
    #     tdiff_h_closure = replace_na(tdiff_h_closure, 0),
    #     tdiff_h_baseline = replace_na(tdiff_h_baseline, 0), # to make sure all cells are represented in both scenarios
    #     fe_cumT_diff = tdiff_h_closure - tdiff_h_baseline,
    #     fe_cumT_pct_diff = if_else(
    #       tdiff_h_baseline == 0,
    #       fe_cumT_diff / 1 * 100,
    #       fe_cumT_diff / tdiff_h_baseline * 100
    #     ),
    #     fe_cumT_diff = fe_cumT_pct_diff,
    #     source = "diff"
    #   )

    # Create result sf for difference
    comparison |>
      transmute(
        !!sym(grouping_by) := m,
        Index = Index_closure %||% Index_baseline,
        geometry = geometry,
        tdiff_h = fe_cumT_diff,
        n_ship = NA_real_,
        scenario = "difference"
      )
  }

  # Apply the function to all metiers and bind results
  grouping_levels <- unique(pull(fe_displace, !!sym(grouping_by)))
  difference_sf_list <- list()

  for (m in grouping_levels) {
    difference_sf_list[[m]] <- compute_difference_sf(m, fe_displace)

    # The code below considers the adjustments necessary to display % change instead of absolute difference
    # difference <- compute_difference_sf(m, fe_displace)
    # q <- quantile(difference$tdiff_h, probs = c(0.01, 0.99), na.rm = TRUE)
    # q10 <- q[[1]]
    # q90 <- q[[2]]

    # difference <- difference |>
    #   mutate(
    #     tdiff_h = case_when(
    #       tdiff_h < q10 ~ q10,
    #       tdiff_h > q90 ~ q90,
    #       TRUE ~ tdiff_h
    #     )
    #   )

    # difference_sf_list[[m]] <- difference
    # q_list[[m]] <- q
  }

  difference_sf <- bind_rows(difference_sf_list)

  closure_areas_sf <- st_read(closure_areas_file, quiet = TRUE) |> st_union()

  custom_palette <- c(
    "#d9d9d9",
    "#b2e2e2",
    "#66c2a4",
    "#fecc5c",
    "#fd8d3c",
    "#f03b20",
    "#bd0026"
  )

  # Extract state boundaries
  states <- map_data("state", region = c("california"))

  # Create natural breaks for the 'fe' variable
  breaks <- classIntervals(
    fe_displace |> filter(!!sym(grouping_by) == "all") |> pull(tdiff_h),
    n = length(custom_palette) - 1,
    style = break_type
  )$brks

  # Round the breaks to 1 decimal place
  # rounded_breaks <- round(breaks, 1)

  # Start with rounding to 1 decimal and increase if needed
  # decimal_places <- 0
  # rounded_breaks <- round(breaks, decimal_places)
  # rounded_breaks <- ceiling(breaks)
  rounded_breaks <- round(breaks, 0)

  # Increase rounding precision if duplicates are detected
  while (length(unique(rounded_breaks)) < length(breaks)) {
    decimal_places <- decimal_places + 1
    rounded_breaks <- round(breaks, decimal_places)
  }

  # Generate labels using the rounded breaks, separating values with "-"
  labels <- paste(
    head(rounded_breaks, -1),
    tail(rounded_breaks, -1),
    sep = "-"
  )

  # Apply the cut function with custom labels
  fe_displace$fe_cat <- cut(
    fe_displace$tdiff_h,
    breaks = breaks,
    include.lowest = TRUE,
    labels = labels
  )

  # Get the bounding box of the states
  states_bbox <- st_bbox(st_as_sf(
    states,
    coords = c("long", "lat"),
    crs = 4326
  ))

  facet_labels <- c(
    # Scenarios
    "baseline" = "BAU",
    "closure" = "OWF",
    "difference" = "Difference",

    # Metiers
    "dts_longline" = "DTS longline",
    "dts_trap" = "DTS trap",
    "dts_trawl" = "DTS trawl",
    "non_dts_other" = "Non-DTS other",
    "non_dts_trawl" = "Non-DTS trawl",
    "all" = "All vessels",

    # Ports
    "Bodega_Bay" = "Bodega Bay",
    "Crescent_City" = "Crescent City",
    "Eureka" = "Eureka",
    "Fort_Bragg" = "Fort Bragg",
    "Monterey" = "Monterey",
    "Morro_Bay" = "Morro Bay",
    "Moss_Landing" = "Moss Landing",
    "Newport_Beach" = "Newport Beach",
    "Oceanside" = "Oceanside",
    "Oxnard" = "Oxnard",
    "San_Francisco" = "San Francisco",
    "Santa_Barbara" = "Santa Barbara",

    # Vessels fishing in leases
    "TRUE" = "Vessels fishing in leases",
    "FALSE" = "Vessels not fishing in leases",

    # Leases names
    "Humboldt" = "Humboldt",
    "Morro Bay" = "Morro Bay",
    "None" = "None"
  )

  if (rule_3) {
    mask_3rule_geom <- mask_3rule |> pull(geometry)

    fe_displace <- fe_displace |>
      filter(geometry %in% mask_3rule_geom)

    difference_sf <- difference_sf |>
      filter(geometry %in% mask_3rule_geom)
  }

  # Initialize list
  fe_displace_plots <- list()

  # Pseudo-log scale definition
  # pseudo_log <- trans_new(
  #   name = "pseudo_log",
  #   transform = function(x) sign(x) * log10(abs(x) + 1),
  #   inverse = function(x) sign(x) * (10^abs(x) - 1),
  #   domain = c(-Inf, Inf)
  # )

  # Container for plots
  fe_displace_plots <- list()

  # Define pseudo-log scale
  pseudo_log <- trans_new(
    name = "pseudo_log",
    transform = function(x) sign(x) * log10(abs(x) + 1),
    inverse = function(x) sign(x) * (10^abs(x) - 1),
    domain = c(-Inf, Inf)
  )

  fe_displace_plots <- list()

  for (m in unique(pull(fe_displace, !!sym(grouping_by)))) {
    # Fake diff facet
    fe_diff_fake <- difference_sf |>
      filter(!!sym(grouping_by) == m) |>
      mutate(
        scenario = "difference",
        fe_diff = tdiff_h, # new column for continuous difference
        !!sym(grouping_by) := as.character(!!sym(grouping_by))
      ) |>
      dplyr::select(Index, geometry, fe_diff, !!sym(grouping_by), scenario)

    q <- quantile(fe_diff_fake$fe_diff, probs = c(0.01, 0.99), na.rm = TRUE)

    # limit fe_diff to 0.01 and 0.99 quantiles
    fe_diff_fake_q <- fe_diff_fake |>
      mutate(
        fe_diff = ifelse(
          fe_diff < q[[1]],
          q[[1]],
          fe_diff
        ),
        fe_diff = ifelse(
          fe_diff > q[[2]],
          q[[2]],
          fe_diff
        )
      )

    # Subset original
    fe_main_subset <- fe_displace |>
      filter(!!sym(grouping_by) == m) |>
      dplyr::select(Index, geometry, fe_cat, !!sym(grouping_by), scenario)

    # Combine
    fe_augmented <- bind_rows(
      fe_main_subset,
      fe_diff_fake_q
    )

    # Plot
    plot_obj <- ggplot(fe_augmented) +
      geom_polygon(
        data = states,
        aes(x = long, y = lat, group = group),
        fill = NA,
        color = "black",
        linewidth = 0.1
      ) +

      # Baseline + Closure
      geom_sf(
        data = ~ subset(.x, scenario != "difference"),
        aes(fill = fe_cat),
        color = NA
      ) +
      scale_fill_manual(
        values = custom_palette,
        name = "Fishing effort (h)",
        na.translate = FALSE
      ) +

      ggnewscale::new_scale_fill() +

      # Difference layer
      geom_sf(
        data = ~ subset(.x, scenario == "difference"),
        aes(fill = fe_diff),
        color = NA
      ) +
      geom_sf(
        data = closure_areas_sf,
        aes(geometry = geometry),
        fill = "white",
        color = "blue",
        alpha = 0.1
      ) +
      scale_fill_gradient2(
        low = "black",
        mid = "white",
        high = "red",
        midpoint = 0,
        name = "Δ Effort (h)\nOWF - BAU",
        trans = "identity", #pseudo_log
        # breaks = c(-1000, -100, -10, 0, 10, 100, 1000),
        # labels = c("-1000", "-100", "-10", "0", "10", "100", "1000"),
        limits = c(q[[1]], q[[2]]), # force full range
        breaks = c(
          q[[1]],
          round(q[[1]] / 2 / 5) * 5,
          0,
          round(q[[2]] / 2 / 5) * 5,
          q[[2]]
        ), # only the ends
        labels = c(
          "Q1",
          paste(round(q[[1]] / 2 / 5) * 5),
          0,
          paste(round(q[[2]] / 2 / 5) * 5),
          "Q99"
        ),
        na.value = "transparent",
        guide = guide_colourbar(
          label.theme = element_text(
            angle = 45,
            size = 8,
            margin = margin(t = 9)
          ),
          title.theme = element_text(size = 9, margin = margin(b = 20, r = 5))
        )
      ) +

      facet_wrap(~scenario, labeller = as_labeller(facet_labels)) +
      coord_sf(
        xlim = c(states_bbox["xmin"] - 1, states_bbox["xmax"] - 3),
        ylim = c(states_bbox["ymin"] - 0.1, states_bbox["ymax"])
      ) +
      scale_x_continuous(breaks = c(-120, -123)) +
      labs(
        title = facet_labels[[m]]
        # caption = "Comparison of fishing effort by scenario (2023) at 0.043° cell resolution."
      ) +
      theme_minimal() +
      theme(
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        plot.title = element_text(size = 12, face = "bold"),
        strip.text = element_text(hjust = 0, vjust = 3),
        panel.spacing = unit(-3, "lines"),
        legend.title = element_text(size = 9),
        legend.text = element_text(size = 8),
        legend.key.size = unit(0.5, "cm"),
        legend.spacing.y = unit(0.1, "cm"),
        legend.position = "top",
        legend.background = element_rect(
          fill = alpha('white', 0.6),
          color = NA
        ),
        legend.box = "horizontal",
        plot.caption.position = "panel"
      )

    fe_diff_fake$plot_title <- "Full distribution of Δ effort (h)"
    diff_distribution <- fe_diff_fake |>
      ggplot(aes(x = "", y = fe_diff)) +
      geom_violin(
        fill = "gray80",
        color = "black",
        linewidth = 0.1
      ) +
      # Ticks that intersect the violin
      geom_segment(
        data = data.frame(y = q),
        aes(x = 0.8, xend = 1.2, y = y, yend = y),
        color = "red",
        linewidth = 0.3
      ) +
      annotate(
        "text",
        x = 1.25,
        y = q[1],
        label = "Q1",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      annotate(
        "text",
        x = 1.25,
        y = q[2],
        label = "Q99",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      facet_grid(. ~ plot_title) +
      coord_flip() +
      labs(
        y = "",
        x = NULL
      ) +
      theme_bw(base_size = 8) +
      theme(
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.title = element_blank(),
        panel.grid = element_blank(),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.05
        ),
        strip.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.2
        ),
        strip.text = element_text(
          hjust = 0,
          vjust = 1,
          face = "bold",
          size = 7.5
        )
      )

    final_plot <- ggdraw(plot_obj) +
      draw_plot(
        diff_distribution,
        x = 0.73,
        y = 0.55,
        width = 0.25,
        height = 0.15
      )

    fe_displace_plots[[m]] <- final_plot
  }

  return(fe_displace_plots)
}


# Lease-area adjustments figure ----
#
# Panel A: full California study-area extent with the DISPLACE graph mesh,
# 2021-Final lease areas labelled, and the ports of interest, mirroring
# figS-study_area.png. Two square inset maps (Humboldt, Morro Bay) compare
# the 2016-Trident, 2018, and 2021-Final lease-area versions at identical
# scale. A shared vertical legend sits just left of the inset stack.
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


# ----------------------------------------------------------------------------
# Per-simulation leaseblock fishing-effort aggregation, filtered to one
# metier. Mirrors calculate_leaseblock_vmslike_fe_by_grouping but keeps the
# per-simulation cell-level data (no averaging across simulations) so that
# downstream code can run paired tests on per-sim aggregates. Pre-filtering
# the metier upstream makes the per-sim aggregation noticeably cheaper.
# ----------------------------------------------------------------------------
calculate_leaseblock_vmslike_fe_by_grouping_persim <- function(
  vmslike_scenarios_outputs,
  loglike_by_metier_scenarios_outputs,
  spatial_grid_path,
  scenario = "baseline",
  grouping_by = "metier",
  metier_filter = "dts_trap"
) {
  leaseblock <- sf::st_read(spatial_grid_path) |>
    sf::st_zm() |>
    suppressWarnings() |>
    suppressMessages() |>
    dplyr::mutate(Index = dplyr::row_number()) |>
    sf::st_transform(crs = "+proj=longlat +datum=WGS84")

  loglike_by_metier_scenarios_outputs <- loglike_by_metier_scenarios_outputs[[
    scenario
  ]]

  sims <- unique(vmslike_scenarios_outputs$simulation)
  sim_outputs <- list()

  for (sim in sims) {
    vms <- vmslike_scenarios_outputs |>
      dplyr::filter(simulation == sim) |>
      dplyr::mutate(tdiff_h = 1)

    vms.fish <- vms |>
      dplyr::filter(SI_STATE == 1) |>
      dplyr::mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
      dplyr::rename(longitude = x, latitude = y)

    loglike <- loglike_by_metier_scenarios_outputs |>
      dplyr::filter(simulation == sim) |>
      dplyr::mutate(trip_id = paste(VE_REF, tstep_dep, sep = "."))

    multi_metier_ids <- loglike |>
      dplyr::filter(nb_metier_trip > 1) |>
      dplyr::pull(trip_id) |>
      unique()

    max_metier_rows <- loglike |>
      dplyr::filter(trip_id %in% multi_metier_ids) |>
      dplyr::group_by(trip_id) |>
      dplyr::filter(
        nb_metier_trip > 1,
        metier_freq == max(metier_freq, na.rm = TRUE)
      ) |>
      dplyr::slice(1) |>
      dplyr::ungroup()

    loglike <- loglike |>
      dplyr::filter(!trip_id %in% multi_metier_ids) |>
      dplyr::bind_rows(max_metier_rows)

    # Pre-filter to the metier of interest so the spatial intersect runs on
    # far fewer VMS points.
    trip_ids_keep <- loglike |>
      dplyr::filter(!!sym(grouping_by) == metier_filter) |>
      dplyr::pull(trip_id) |>
      unique()

    vms.fish <- vms.fish |>
      dplyr::filter(trip_id %in% trip_ids_keep) |>
      dplyr::mutate(!!sym(grouping_by) := metier_filter)

    if (nrow(vms.fish) == 0) {
      sim_outputs[[sim]] <- tibble::tibble(
        !!sym(grouping_by) := character(),
        Index = integer(),
        tdiff_h = numeric(),
        n_ship = numeric()
      )
      next
    }

    vms_points <- vms.fish |>
      sf::st_as_sf(
        coords = c("longitude", "latitude"),
        crs = 4326,
        remove = FALSE
      )

    int <- sf::st_intersection(vms_points, leaseblock) |>
      suppressWarnings() |>
      suppressMessages()

    gridded_fe <- int |>
      dplyr::group_by(!!sym(grouping_by), Index) |>
      dplyr::summarise(
        tdiff_h = sum(tdiff_h),
        n_ship = dplyr::n_distinct(VE_REF),
        .groups = "drop"
      ) |>
      sf::st_drop_geometry() |>
      stats::na.omit()

    sim_outputs[[sim]] <- gridded_fe
  }

  combined <- dplyr::bind_rows(sim_outputs, .id = "simulation")

  # Ensure every (simulation, Index) pair exists, filling zeros for cells the
  # metier did not visit in that simulation, so paired aggregation across
  # cells is well-defined.
  combined_complete <- combined |>
    tidyr::complete(
      simulation,
      !!sym(grouping_by) := metier_filter,
      Index = unique(leaseblock$Index),
      fill = list(tdiff_h = 0, n_ship = 0)
    ) |>
    dplyr::left_join(
      leaseblock |>
        dplyr::select(Index, geometry) |>
        dplyr::distinct(Index, geometry),
      by = "Index"
    ) |>
    sf::st_as_sf() |>
    dplyr::mutate(scenario = !!scenario)

  combined_complete
}


# ----------------------------------------------------------------------------
# Compare fishing effort inside whale Feeding BIA areas (Area_Type ==
# "Feeding", ImportScor == 3) between baseline and closure for a single
# metier, using the per-simulation data produced by
# calculate_leaseblock_vmslike_fe_by_grouping_persim. Per simulation, sum
# tdiff_h across all cells whose geometry intersects the BIA polygons, then
# run a paired test on the resulting baseline/closure vectors (test setup
# mirrors generate_change_report_table_disaggregated_boxplot). Returns side-
# by-side maps (BAU / OWF / Difference) with the BIA polygons overlaid plus
# a tibble holding the test result.
# ----------------------------------------------------------------------------
generate_fe_significance_bia_maps <- function(
  leaseblock_vmslike_fe_persim_closure,
  leaseblock_vmslike_fe_persim_baseline,
  bia_shapefile,
  mask_3rule,
  general_directories,
  rule_3 = TRUE,
  grouping_by = "metier",
  bia_area_type = "Feeding",
  bia_import_score = 3
) {
  # ---- Whale BIA: filters configurable; NULL means "no filter on that field"
  bia <- sf::st_read(bia_shapefile, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_make_valid()
  if (!is.null(bia_area_type)) {
    bia <- bia |> dplyr::filter(Area_Type %in% bia_area_type)
  }
  if (!is.null(bia_import_score)) {
    bia <- bia |> dplyr::filter(ImportScor %in% bia_import_score)
  }
  bia <- bia |> sf::st_transform(4326)
  # Clip to the DISPLACE modelled-area bbox (derived from the graph mesh
  # GRAPH/coord2.dat under general_directories$main.path.param.gis). This is
  # the actual modelled extent, so BIAs lying outside are guaranteed to have
  # no dts_trap activity (would otherwise yield zero-variance test inputs).
  coord_path <- file.path(
    general_directories$main.path.param.gis,
    "GRAPH",
    "coord2.dat"
  )
  coord <- unlist(utils::read.table(coord_path))
  pl <- length(coord) %/% 3
  xs <- as.numeric(coord[1:pl])
  ys <- as.numeric(coord[(pl + 1):(2 * pl)])
  study_bbox <- sf::st_bbox(
    c(xmin = min(xs), ymin = min(ys), xmax = max(xs), ymax = max(ys)),
    crs = 4326
  )
  bia <- sf::st_intersection(
    bia,
    sf::st_as_sfc(study_bbox)
  ) |>
    suppressWarnings() |>
    suppressMessages()
  bia_label <- paste0(
    "Area_Type = ",
    if (is.null(bia_area_type)) "all" else paste(bia_area_type, collapse = "/"),
    "; ImportScor = ",
    if (is.null(bia_import_score)) {
      "all"
    } else {
      paste(bia_import_score, collapse = "/")
    }
  )

  # Canonical Index -> geometry lookup for rejoining geometry after aggregation.
  cells_lookup <- leaseblock_vmslike_fe_persim_baseline |>
    dplyr::group_by(Index) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(Index) |>
    sf::st_as_sf()

  # ---- Difference per cell (only layer needed for the right panel) --------
  # Drop geometry, aggregate on Index only, rejoin geometry once at the end —
  # group_by on a list-col is otherwise very slow.
  mean_per_cell <- function(df) {
    df |>
      sf::st_drop_geometry() |>
      dplyr::group_by(Index, !!sym(grouping_by)) |>
      dplyr::summarise(
        tdiff_h = mean(tdiff_h, na.rm = TRUE),
        .groups = "drop"
      )
  }
  fe_b_tbl <- mean_per_cell(leaseblock_vmslike_fe_persim_baseline)
  fe_c_tbl <- mean_per_cell(leaseblock_vmslike_fe_persim_closure)

  diff_tbl <- dplyr::full_join(
    fe_c_tbl |>
      dplyr::select(Index, !!sym(grouping_by), tdiff_h_closure = tdiff_h),
    fe_b_tbl |>
      dplyr::select(Index, !!sym(grouping_by), tdiff_h_baseline = tdiff_h),
    by = c("Index", grouping_by)
  ) |>
    dplyr::mutate(
      tdiff_h_closure = tidyr::replace_na(tdiff_h_closure, 0),
      tdiff_h_baseline = tidyr::replace_na(tdiff_h_baseline, 0),
      tdiff_h = tdiff_h_closure - tdiff_h_baseline
    ) |>
    dplyr::select(Index, !!sym(grouping_by), tdiff_h)

  difference_sf <- dplyr::left_join(diff_tbl, cells_lookup, by = "Index") |>
    sf::st_as_sf()

  if (rule_3) {
    if (!("Index" %in% names(mask_3rule))) {
      stop("mask_3rule must contain column 'Index' when rule_3 = TRUE.")
    }
    keep_idx <- unique(mask_3rule$Index)
    difference_sf <- difference_sf |> dplyr::filter(Index %in% keep_idx)
  }

  q <- stats::quantile(
    difference_sf$tdiff_h,
    probs = c(0.01, 0.99),
    na.rm = TRUE
  )
  difference_sf <- difference_sf |>
    dplyr::mutate(
      fe_diff = pmin(pmax(tdiff_h, q[[1]]), q[[2]])
    )

  # ---- Whale palette (Okabe-Ito) -------------------------------------------
  whales <- sort(unique(as.character(bia$CommonName)))
  okabe <- paletteer::paletteer_d("colorblindr::OkabeIto")
  whale_palette <- stats::setNames(
    rep(as.character(okabe), length.out = length(whales)),
    whales
  )
  bia <- bia |>
    dplyr::mutate(CommonName = factor(CommonName, levels = whales))

  # ---- Base layers (mirrors generate_scenario_diff_maps full-area panel) --
  ca_sf <- rnaturalearth::ne_states(
    country = "United States of America",
    returnclass = "sf"
  ) |>
    dplyr::filter(name == "California") |>
    sf::st_transform(4326)

  states <- ggplot2::map_data("state", region = "california")
  states_bbox <- list(
    xmin = min(states$long, na.rm = TRUE),
    xmax = max(states$long, na.rm = TRUE),
    ymin = min(states$lat, na.rm = TRUE),
    ymax = max(states$lat, na.rm = TRUE)
  )
  coord_layer <- ggplot2::coord_sf(
    xlim = c(states_bbox$xmin, states_bbox$xmax),
    ylim = c(states_bbox$ymin, states_bbox$ymax),
    crs = 4326
  )

  # ---- Shared Δ-effort colour bar (matches scenario-diff style) -----------
  mid_raw <- min(abs(q[[1]]), q[[2]]) / 2
  mid_step <- 10^floor(log10(mid_raw))
  mid <- round(mid_raw / mid_step) * mid_step

  shared_scale <- ggplot2::scale_fill_gradient2(
    low = "black",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Δ Average annual DTS trap\nfishing effort (h) OWF - BAU",
    trans = "identity",
    breaks = c(q[[1]], -mid, 0, mid, q[[2]]),
    labels = c("Q1", as.character(-mid), "0", as.character(mid), "Q99"),
    limits = c(q[[1]], q[[2]]),
    na.value = "transparent",
    guide = ggplot2::guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      label.position = "bottom",
      barwidth = grid::unit(12, "lines"),
      barheight = grid::unit(0.8, "lines"),
      title.theme = ggplot2::element_text(
        size = 9,
        margin = ggplot2::margin(b = 4)
      ),
      frame.colour = "black",
      frame.linewidth = 0.1,
      ticks.colour = "black",
      ticks.linewidth = 0.1
    )
  )

  base_theme <- ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.box.margin = ggplot2::margin(b = -5),
      legend.position = "top",
      legend.background = ggplot2::element_rect(
        fill = scales::alpha("white", 0.6),
        color = NA
      ),
      legend.box = "horizontal",
      plot.caption.position = "panel"
    )

  # ---- Panel 1: whale BIA polygons, filled by CommonName -------------------
  panel_whales <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = ca_sf,
      fill = "grey90",
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = bia,
      ggplot2::aes(fill = CommonName),
      color = NA,
      alpha = 0.65
    ) +
    ggplot2::scale_fill_manual(
      values = whale_palette,
      name = "Biologically Important Areas (BIAs) by whale species",
      drop = FALSE,
      guide = ggplot2::guide_legend(
        title.position = "top",
        title.hjust = 0.5,
        nrow = 1
      )
    ) +
    coord_layer +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    base_theme

  # ---- Panel 2: Δ effort with whale BIA outlined in matching colors -------
  fe_diff_fake <- difference_sf |>
    dplyr::transmute(Index, geometry, fe_diff = .data$fe_diff)

  panel_diff <- ggplot2::ggplot() +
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
    shared_scale +
    ggnewscale::new_scale_color() +
    ggplot2::geom_sf(
      data = bia,
      ggplot2::aes(color = CommonName),
      fill = NA,
      linewidth = 0.1
    ) +
    ggplot2::scale_color_manual(
      values = whale_palette,
      name = "Biologically Important Areas (BIAs) by whale species",
      drop = FALSE,
      guide = "none"
    ) +
    coord_layer +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    base_theme

  plot_obj <- patchwork::wrap_plots(
    panel_whales,
    panel_diff,
    ncol = 2
  ) +
    # Force the two panels' plotting regions to match in size regardless of
    # legend height differences (panel A's whale-species legend is taller
    # than panel B's colourbar, which otherwise shrinks panel B's map).
    patchwork::plot_layout(axes = "collect", axis_titles = "collect") &
    ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))

  return(
    plot_obj
  )
}


# ----------------------------------------------------------------------------
# Per-whale boxplot of per-simulation effort change for dts_trap inside the
# whale Feeding BIA (Area_Type == "Feeding", ImportScor == 3) areas, plus an
# "All" reference column that uses the union of every Feeding+3 polygon
# (matches generate_fe_significance_bia_maps). One panel, x-axis = CommonName
# (starting with "All"), y-axis = % change closure vs baseline per
# simulation. Styling mirrors generate_change_report_table_disaggregated_
# boxplot: boxplot fill = direction of mean change, mean-of-means dot
# overlaid, asterisk above significant whales.
# ----------------------------------------------------------------------------
generate_fe_significance_bia_boxplot <- function(
  leaseblock_vmslike_fe_persim_closure,
  leaseblock_vmslike_fe_persim_baseline,
  bia_shapefile,
  closure_areas_file,
  general_directories,
  exclude_closure_areas = TRUE,
  bia_area_type = "Feeding",
  bia_import_score = 3,
  paired = FALSE,
  test_method = "ttest",
  conf_level = 0.95,
  alpha_sig = 0.05,
  p_adjust_method = "BY",
  B = 1e+05,
  seed = 1,
  palette = list(
    positive = list(color = "#bb4949", alpha = 0.45),
    negative = list(color = "#2166AC", alpha = 0.20)
  )
) {
  test_method <- match.arg(test_method, c("auto", "ttest", "permutation"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )

  # ---- Test helpers (mirroring the boxplot function) -----------------------
  paired_signflip_test_mean <- function(d, B = 1e+05) {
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
    p <- (sum(abs(perm) >= abs(obs)) + 1) / (B + 1)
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
  shapiro_on_diffs <- function(d) {
    d <- d[is.finite(d)]
    n <- length(d)
    if (n < 3 || n > 5000) {
      return(tibble::tibble(shapiro_p = NA_real_, normal = NA))
    }
    p <- stats::shapiro.test(d)$p.value
    tibble::tibble(shapiro_p = p, normal = p > 0.05)
  }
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
    iqr <- qs[2] - qs[1]
    if (!is.finite(iqr) || iqr == 0) {
      return(tibble::tibble(whisk_low = min(x), whisk_high = max(x)))
    }
    low_fence <- qs[1] - 1.5 * iqr
    high_fence <- qs[2] + 1.5 * iqr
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

  # ---- BIA: per-whale polygons, plus union as "All" ------------------------
  # Filters are configurable; NULL means "no filter on that field".
  bia <- sf::st_read(bia_shapefile, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_make_valid()
  if (!is.null(bia_area_type)) {
    bia <- bia |> dplyr::filter(Area_Type %in% bia_area_type)
  }
  if (!is.null(bia_import_score)) {
    bia <- bia |> dplyr::filter(ImportScor %in% bia_import_score)
  }
  bia <- bia |> sf::st_transform(4326)
  # Clip to the DISPLACE modelled-area bbox (graph mesh GRAPH/coord2.dat
  # under general_directories$main.path.param.gis). BIAs outside this extent
  # cannot have any dts_trap activity, so dropping them avoids zero-variance
  # test inputs.
  coord_path <- file.path(
    general_directories$main.path.param.gis,
    "GRAPH",
    "coord2.dat"
  )
  coord <- unlist(utils::read.table(coord_path))
  pl <- length(coord) %/% 3
  xs <- as.numeric(coord[1:pl])
  ys <- as.numeric(coord[(pl + 1):(2 * pl)])
  study_bbox <- sf::st_bbox(
    c(xmin = min(xs), ymin = min(ys), xmax = max(xs), ymax = max(ys)),
    crs = 4326
  )
  bia <- sf::st_intersection(
    bia,
    sf::st_as_sfc(study_bbox)
  ) |>
    suppressWarnings() |>
    suppressMessages()
  bia_label <- paste0(
    "Area_Type = ",
    if (is.null(bia_area_type)) "all" else paste(bia_area_type, collapse = "/"),
    "; ImportScor = ",
    if (is.null(bia_import_score)) {
      "all"
    } else {
      paste(bia_import_score, collapse = "/")
    }
  )

  whales <- sort(unique(as.character(bia$CommonName)))
  bia_by_whale <- lapply(whales, function(w) {
    sf::st_union(bia |> dplyr::filter(CommonName == w))
  })
  names(bia_by_whale) <- whales
  bia_all_union <- sf::st_union(bia)

  # Whale → Area_Type table (reflects rows kept after the filter + bbox clip).
  whale_area_types <- bia |>
    sf::st_drop_geometry() |>
    dplyr::distinct(CommonName, Area_Type) |>
    dplyr::group_by(CommonName) |>
    dplyr::summarise(
      area_types = paste(sort(unique(Area_Type)), collapse = ", "),
      .groups = "drop"
    ) |>
    dplyr::arrange(CommonName)

  # ---- Canonical cell template (Index -> geometry) -------------------------
  cells <- leaseblock_vmslike_fe_persim_baseline |>
    dplyr::group_by(Index) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(Index) |>
    sf::st_as_sf()

  group_cells <- function(geom_union) {
    hits <- lengths(sf::st_intersects(cells, geom_union)) > 0
    cells$Index[hits]
  }
  cells_by_group <- c(
    list(All = group_cells(bia_all_union)),
    lapply(bia_by_whale, group_cells)
  )

  # Optionally drop cells intersecting the closure (OWF) areas so the test
  # reflects only the displaced-effort signal in the rest of each BIA.
  if (exclude_closure_areas) {
    closure_union <- sf::st_read(closure_areas_file, quiet = TRUE) |>
      sf::st_zm() |>
      sf::st_make_valid() |>
      sf::st_transform(4326) |>
      sf::st_union()
    closure_idx <- group_cells(closure_union)
    cells_by_group <- lapply(cells_by_group, function(idx) {
      setdiff(idx, closure_idx)
    })
  }

  # ---- Per-simulation aggregates per group ---------------------------------
  agg_persim <- function(df, idx) {
    df |>
      sf::st_drop_geometry() |>
      dplyr::filter(Index %in% idx) |>
      dplyr::group_by(simulation) |>
      dplyr::summarise(
        tdiff_h = sum(tdiff_h, na.rm = TRUE),
        .groups = "drop"
      )
  }

  build_wide <- function(idx, group_label) {
    if (length(idx) == 0) {
      return(tibble::tibble(
        group = group_label,
        simulation = character(),
        baseline = numeric(),
        closure = numeric(),
        d = numeric()
      ))
    }
    b <- agg_persim(leaseblock_vmslike_fe_persim_baseline, idx) |>
      dplyr::rename(baseline = tdiff_h)
    c_ <- agg_persim(leaseblock_vmslike_fe_persim_closure, idx) |>
      dplyr::rename(closure = tdiff_h)
    dplyr::full_join(b, c_, by = "simulation") |>
      dplyr::mutate(
        baseline = tidyr::replace_na(baseline, 0),
        closure = tidyr::replace_na(closure, 0),
        d = closure - baseline,
        group = group_label
      )
  }

  per_sim <- dplyr::bind_rows(
    lapply(names(cells_by_group), function(g) {
      build_wide(cells_by_group[[g]], g)
    })
  )

  # ---- Tests per group ------------------------------------------------------
  set.seed(seed)
  test_results <- per_sim |>
    dplyr::group_by(group) |>
    dplyr::group_modify(
      ~ {
        d <- .x$d
        nor <- shapiro_on_diffs(d)
        use_ttest <- switch(
          test_method,
          "ttest" = TRUE,
          "permutation" = FALSE,
          "auto" = isTRUE(nor$normal)
        )
        tst <- if (use_ttest) {
          paired_ttest(d, conf_level = conf_level)
        } else {
          paired_signflip_test_mean(d, B = B)
        }
        dplyr::bind_cols(tst, nor)
      }
    ) |>
    dplyr::ungroup()

  if (p_adjust_method != "none") {
    test_results <- test_results |>
      dplyr::mutate(
        p.value.raw = .data$p.value,
        p.value = stats::p.adjust(.data$p.value, method = p_adjust_method)
      )
  }

  test_results <- test_results |>
    dplyr::mutate(
      n_cells = vapply(
        group,
        function(g) length(cells_by_group[[g]]),
        integer(1)
      ),
      significant = !is.na(.data$p.value) & .data$p.value < alpha_sig
    )

  # ---- Per-simulation % change for plotting --------------------------------
  pct_change_by_sim <- per_sim |>
    dplyr::mutate(
      pct_change = dplyr::case_when(
        is.finite(.data$baseline) & .data$baseline != 0 ~
          100 * (.data$closure - .data$baseline) / abs(.data$baseline),
        is.finite(.data$baseline) & .data$baseline == 0 & .data$closure != 0 ~
          NA_real_,
        TRUE ~ 0
      )
    ) |>
    dplyr::left_join(
      test_results |> dplyr::select(group, p.value, significant),
      by = "group"
    )

  # Direction from mean-of-means (matches the existing boxplot function)
  pct_of_means_df <- per_sim |>
    dplyr::group_by(group) |>
    dplyr::summarise(
      mean_baseline = mean(.data$baseline, na.rm = TRUE),
      mean_closure = mean(.data$closure, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      pct_of_means = dplyr::case_when(
        is.finite(mean_baseline) & mean_baseline != 0 ~
          100 * (mean_closure - mean_baseline) / abs(mean_baseline),
        TRUE ~ NA_real_
      ),
      direction = dplyr::if_else(
        is.finite(.data$pct_of_means) & .data$pct_of_means >= 0,
        "positive",
        "negative"
      )
    )

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::left_join(
      pct_of_means_df |> dplyr::select(group, direction),
      by = "group"
    )

  # ---- Whisker clipping ----------------------------------------------------
  whisk_df <- pct_change_by_sim |>
    dplyr::group_by(group) |>
    dplyr::group_modify(~ whisk_limits(.x$pct_change)) |>
    dplyr::ungroup()

  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::left_join(whisk_df, by = "group") |>
    dplyr::mutate(
      pct_change_plot = dplyr::if_else(
        is.finite(.data$pct_change) &
          is.finite(.data$whisk_low) &
          is.finite(.data$whisk_high),
        pmin(pmax(.data$pct_change, .data$whisk_low), .data$whisk_high),
        .data$pct_change
      )
    )

  sig_box_annotations <- whisk_df |>
    dplyr::left_join(
      test_results |> dplyr::select(group, significant),
      by = "group"
    ) |>
    dplyr::filter(.data$significant == TRUE)

  # ---- Factor order: All first, then whales alphabetically -----------------
  group_levels <- c("All", whales)
  pct_change_by_sim <- pct_change_by_sim |>
    dplyr::mutate(group = factor(group, levels = group_levels))
  pct_of_means_df <- pct_of_means_df |>
    dplyr::mutate(group = factor(group, levels = group_levels))
  sig_box_annotations <- sig_box_annotations |>
    dplyr::mutate(group = factor(group, levels = group_levels))

  # ---- Plot ----------------------------------------------------------------
  diff_plot <- ggplot2::ggplot(
    pct_change_by_sim,
    ggplot2::aes(x = group, y = .data$pct_change_plot)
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
      name = "✱ Significant differences",
      na.value = "grey70",
      guide = ggplot2::guide_legend(nrow = 1)
    ) +
    ggnewscale::new_scale_fill() +
    ggplot2::geom_point(
      data = pct_of_means_df,
      ggplot2::aes(x = group, y = .data$pct_of_means, fill = .data$direction),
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
    ggplot2::geom_text(
      data = sig_box_annotations,
      ggplot2::aes(x = group, label = "*"),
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
    ggplot2::scale_x_discrete(
      # Break label after the first word so "Blue Whale" -> "Blue\nWhale".
      labels = function(x) sub(" ", "\n", x)
    ) +
    ggplot2::labs(
      x = "Biologically Important Areas (BIAs) by specie",
      y = "DTS trap effort change\n(closure vs baseline, %)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 0,
        hjust = 0.5,
        size = 11
      ),
      axis.title.x = ggplot2::element_text(
        size = 12,
        face = "bold",
        margin = ggplot2::margin(t = 10)
      ),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold"),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      legend.position = "top",
      legend.text = ggplot2::element_text(size = 9),
      legend.title = ggplot2::element_text(size = 9)
    )

  list(
    plot = diff_plot,
    test_results = test_results,
    whale_area_types = whale_area_types
  )
}


# ----------------------------------------------------------------------------
# Combined change-report table for the Humboldt lease-area vessel group.
#
# Pulls the Humboldt row of `which_lease_change_report_table$all_table`
# (movement closure) and `ncd_which_lease_change_report_table_boxplot$all_table`
# (no-closure-diffusion closure) and lines them up side-by-side so each
# metric is shown with both closure values and their % differences vs BAU.
# ----------------------------------------------------------------------------
generate_humboldt_combined_change_table <- function(
  which_lease_change_report_table,
  ncd_which_lease_change_report_table_boxplot,
  lease_area = "Humboldt"
) {
  # Strip the trailing " (anything)" so the two source tables (one uses
  # "(%)", the other uses unit suffixes like "(h)", "(km)", "(USD)") can be
  # joined on a canonical metric key.
  strip_suffix <- function(x) {
    sub("\\s*\\([^)]*\\)\\s*$", "", as.character(x))
  }

  pick_humboldt <- function(tbl) {
    tbl$all_table |>
      dplyr::filter(.data$which_lease == lease_area) |>
      dplyr::select(
        metric_label = .data$metric,
        .data$baseline_ci,
        .data$closure_ci,
        .data$percent_diff_pm
      ) |>
      dplyr::mutate(metric_key = strip_suffix(.data$metric_label))
  }

  closure <- pick_humboldt(which_lease_change_report_table)
  ncd <- pick_humboldt(ncd_which_lease_change_report_table_boxplot)

  # Display labels (with units) — order is the requested layout.
  display_order <- c(
    "Fishing effort (h)",
    "Steaming effort (h)",
    "Total time at sea (h)",
    "Distance traveled (km)",
    "Total catch (mt)",
    "Catch of DTS species (mt)",
    "Catch of non-DTS species (mt)",
    "Total revenue (USD)",
    "Revenue from DTS species (USD)",
    "Revenue from non-DTS species (USD)",
    "Net profit (M USD)"
  )
  display_lookup <- stats::setNames(display_order, strip_suffix(display_order))

  combined <- dplyr::full_join(
    closure |>
      dplyr::select(
        .data$metric_key,
        Baseline = .data$baseline_ci,
        Closure = .data$closure_ci,
        `Closure difference (%)` = .data$percent_diff_pm
      ),
    ncd |>
      dplyr::select(
        .data$metric_key,
        `No closure diffusion` = .data$closure_ci,
        `No closure diffusion difference (%)` = .data$percent_diff_pm
      ),
    by = "metric_key"
  ) |>
    dplyr::mutate(
      Metric = display_lookup[.data$metric_key]
    ) |>
    dplyr::filter(!is.na(.data$Metric)) |>
    dplyr::mutate(
      Metric = factor(.data$Metric, levels = display_order)
    ) |>
    dplyr::arrange(.data$Metric) |>
    dplyr::select(
      .data$Metric,
      .data$Baseline,
      .data$Closure,
      `Closure difference (%)`,
      `No closure diffusion`,
      `No closure diffusion difference (%)`
    )

  combined
}
