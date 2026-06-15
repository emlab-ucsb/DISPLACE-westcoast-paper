# functions_data_export.R
#
# Functions used exclusively by pipeline 01 (_targets_01_data_export.R).
# These read raw DISPLACE / VMS / stock-assessment inputs and materialize the
# aggregated .rds intermediates under data/pipeline_objects/ and
# data/displace_outputs/ that pipeline 02 (_targets_02_paper.R) consumes.
#
# Split out of functions_paper.R so each pipeline sources only what it needs.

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

