# Observed side of the validation: the obs_* objects compared with the
# simulated validation run, built from the data-processing files in Nextcloud
# (shared/data/processed/data_processing/). These data are confidential (VMS,
# PacFIN): the objects stay in the targets store, never in git.
#
# Copied from the analysis repo (DISPLACE-westcoast-analysis, commit 2b94466),
# where calibration/validate.R builds the same objects:
#   generate_vessel_id_mapping, read_filtered_vmstix,
#   rename_fe_layers_to_vessel_ids     r/functions_fisheries.R
#   generate_obs_*                     calibration/functions_outputs.R
#   muffle_warnings                    r/config.R
#   build_leaseblocks_oi               target leaseblocks_oi,
#                                      targets_R/_targets_fisheries.R
#   clip_pings_to_blocks,
#   build_vms_cumtime_leaseblock_vessel  calibration/validate.R, "Observed data"

# Runs expr, muffling the warnings whose message matches pattern
muffle_warnings <- function(expr, pattern) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl(pattern, conditionMessage(w))) invokeRestart("muffleWarning")
  })
}

# Recode vessel ids
# USA ids (USA0001...) number the vessels of the filtered tickets, which since
# 2026-10-05 hold only the modelled vessels (filter_vmstix_data_oi_updated()),
# so every vessel with an id enters the model (checked in
# write_model_selection_counts()). The ids are positional: they change when the
# vessel set changes, so compare runs through vesselid, not VesselId.
generate_vessel_id_mapping <- function(filtered_tix_data_from_merge) {
  vessel_id_mapping <- filtered_tix_data_from_merge %>%
    arrange(vesselid, docnum) %>% # There could be several docnum for the same vesselid. VesselId is constant thought the time series reason why we'll use this as a reference.
    distinct(vesselid, .keep_all = TRUE) %>% # This allows to select the first docnum for a given vesselid. (For our vessel selection only two vessels have more than one docnum).
    dplyr::select(vesselid, docnum) |>
    mutate(
      VesselId = paste0("USA", str_pad(row_number(), width = 4, pad = "0"))
    )

  return(vessel_id_mapping)
}

# Filtered tickets and matched VMS pings of the modelled vessels, from the two
# data-processing files, as the list the functions below take
# (filtered_tix_data_from_merge, filtered_matched_vmstix, final_vessels_oi,
# final_landingreceiptnum_oi, selection_counts). Read where needed instead of
# kept as a target: the store held a 412 MB copy of these confidential data.
# UPDATED 2026-10-05.
read_filtered_vmstix <- function(tickets_file, pings_file) {
  tix <- readRDS(tickets_file)
  list(
    filtered_tix_data_from_merge = tix$filtered_tix_data_from_merge,
    filtered_matched_vmstix = readRDS(pings_file),
    final_vessels_oi = tix$final_vessels_oi,
    final_landingreceiptnum_oi = tix$final_landingreceiptnum_oi,
    selection_counts = tix$selection_counts
  )
}

# Effort layers per vessel-metier-port (data processing,
# fishing_time_by_ocs_block_2011_2023.rds) named by USA vessel id
# (vessels_id_mapping) instead of vesselid; layers of vessels without a USA id
# are dropped. Moved here from a target on 2026-10-05 (the store kept two
# 82 MB copies of the layers).
rename_fe_layers_to_vessel_ids <- function(
  vms_cumtime_leaseblock_vessel,
  vessels_mapping
) {
  # Extract vessel ID: the token after "_vessel" up to the next underscore.
  # vesselids may be numeric (e.g. 1027755) or alphanumeric (e.g. CF0302KV),
  # so match any non-underscore characters (the previous (\\d+) silently
  # dropped alphanumeric-id vessels).
  list_names <- names(vms_cumtime_leaseblock_vessel)
  vessel_id <- sub(".*_vessel([^_]+)_.*", "\\1", list_names)

  # Extract metier suffix (everything between the vesselid and "_final")
  metier_suffix <- sub(".*_vessel[^_]+_(.*)_final.*", "\\1", list_names)

  # Named vector to map vesselids to actual VesselIds
  vessel_map <- setNames(vessels_mapping$VesselId, vessels_mapping$vesselid)

  updated_names <- mapply(
    function(name, id, suffix) {
      if (id %in% names(vessel_map)) {
        new_id <- vessel_map[as.character(id)]
        sub(
          paste0("_vessel", id, "_", suffix, "_final"),
          paste0("_vessel", new_id, "_", suffix, "_final"),
          name
        )
      } else {
        name
      }
    },
    list_names,
    vessel_id,
    metier_suffix,
    USE.NAMES = FALSE
  )

  names(vms_cumtime_leaseblock_vessel) <- updated_names

  vms_cumtime_leaseblock_vessel <- vms_cumtime_leaseblock_vessel[grep(
    "USA",
    names(vms_cumtime_leaseblock_vessel)
  )]

  vms_cumtime_leaseblock_vessel
}

# OCS blocks touching the DISPLACE graph area, clipped to it (target
# leaseblocks_oi of the analysis repo's fisheries pipeline)
build_leaseblocks_oi <- function(dis_grap_shp, blocks_shore_eez_file) {
  dis_graph_area_sf <- dis_grap_shp$dis_graph_area_sf
  leaseblock <- sf::st_read(blocks_shore_eez_file, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_transform(sf::st_crs(dis_graph_area_sf))

  # Blocks touching the graph area, clipped to it: blocks entirely inside it
  # are intersected with its bounding box instead, which gives GEOS the same
  # output geometry, faster
  leaseblock <- leaseblock[
    sort(sf::st_intersects(dis_graph_area_sf, leaseblock)[[1]]),
  ]
  inside <- seq_len(nrow(leaseblock)) %in%
    sf::st_contains_properly(dis_graph_area_sf, leaseblock)[[1]]
  clipped <- muffle_warnings(
    rbind(
      sf::st_intersection(
        leaseblock[inside, ],
        sf::st_as_sfc(sf::st_bbox(dis_graph_area_sf))
      ),
      sf::st_intersection(leaseblock[!inside, ], dis_graph_area_sf)
    ),
    "attribute variables are assumed to be spatially constant"
  )
  clipped[order(match(row.names(clipped), row.names(leaseblock))), ]
}

# Observed tickets and pings, with the pings clipped to the graph area (the
# blocks of leaseblocks_oi), as the simulation sees it
read_observed_vmstix <- function(tickets_file, pings_file, leaseblocks_oi) {
  filtered_vmstix_data <- read_filtered_vmstix(tickets_file, pings_file)
  vms_pings <- filtered_vmstix_data$filtered_matched_vmstix
  filtered_vmstix_data$filtered_matched_vmstix <- vms_pings |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
    sf::st_transform(sf::st_crs(leaseblocks_oi)) |>
    sf::st_intersection(leaseblocks_oi) |>
    suppressWarnings() |>
    suppressMessages() |>
    sf::st_drop_geometry()
  filtered_vmstix_data$filtered_matched_vmstix <-
    filtered_vmstix_data$filtered_matched_vmstix[, names(vms_pings), drop = FALSE]
  filtered_vmstix_data
}

# Observed fishing time per OCS block: the effort layers of the modelled
# vessels (per vessel, metier and port) summed by block. The rule of 3 is
# applied by the figure functions (mask_3rule).
build_vms_cumtime_leaseblock_vessel <- function(
  fishing_time_by_ocs_block_file,
  vessels_id_mapping
) {
  fe_layers <- rename_fe_layers_to_vessel_ids(
    readRDS(fishing_time_by_ocs_block_file),
    vessels_id_mapping
  )
  fe_blocks <- dplyr::bind_rows(lapply(fe_layers, function(x) {
    sf::st_drop_geometry(x)[, c("Index", "fe_len", "fe_cumT")]
  })) |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe_len = sum(fe_len, na.rm = TRUE),
      fe_cumT = sum(fe_cumT, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(fe_len != 0, fe_cumT != 0)
  # First row of each block
  block_geometry <- dplyr::bind_rows(lapply(fe_layers, function(x) x[, "Index"]))
  block_geometry <- block_geometry[!duplicated(block_geometry$Index), ]
  list(
    spatial = dplyr::inner_join(block_geometry, fe_blocks, by = "Index"),
    aggregate = dplyr::select(fe_blocks, Index, fe_cumT)
  )
}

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
