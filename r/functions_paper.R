# Validation functions ----

## Validation setup ----

update_displace_run_version <- function(directories, new_version) {
  # Detect old version from the 'application' field
  old_version <- directories$application
  if (is.null(old_version) || !nzchar(old_version)) {
    stop("Cannot detect old version: 'application' field is missing or empty.")
  }

  updated <- directories

  # Replace old version with new version wherever it appears
  for (name in names(directories)) {
    value <- directories[[name]]
    if (is.character(value) && grepl(old_version, value, fixed = TRUE)) {
      updated[[name]] <- gsub(old_version, new_version, value, fixed = TRUE)
    } else if (is.character(value) && value == old_version) {
      updated[[name]] <- new_version
    }
  }

  return(updated)
}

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

export_tables_to_docx <- function(
  tables,
  output_path = "/Users/Shared/Dropbox/mpa-outcomes/paper/tables/tables.docx",
  title = NULL,
  captions = NULL,
  table_titles = NULL,
  page_break_between = TRUE
) {
  # Convert single table to list
  if (is.data.frame(tables)) {
    tables <- list(tables)
  }

  # Validate inputs
  if (!is.list(tables)) {
    stop(
      "'tables' must be a data.frame, tibble, or list of data.frames/tibbles"
    )
  }

  n_tables <- length(tables)

  if (!is.null(captions) && length(captions) != n_tables) {
    stop("Length of 'captions' must match number of tables (", n_tables, ")")
  }

  if (!is.null(table_titles) && length(table_titles) != n_tables) {
    stop(
      "Length of 'table_titles' must match number of tables (",
      n_tables,
      ")"
    )
  }

  # Ensure output directory exists
  output_dir <- dirname(output_path)
  if (!dir.exists(output_dir) && output_dir != ".") {
    dir.create(output_dir, recursive = TRUE)
  }

  # Process tables: convert factors to character
  tables <- lapply(tables, function(tbl) {
    tbl |>
      dplyr::mutate(dplyr::across(where(is.factor), as.character))
  })

  # Create Word document
  doc <- officer::read_docx()

  # Add document title if provided
  if (!is.null(title)) {
    doc <- doc |>
      officer::body_add_par(title, style = "heading 1")
  }

  # Add each table
  for (i in seq_along(tables)) {
    tbl <- tables[[i]]

    # Add page break before table (except first one)
    if (i > 1 && page_break_between) {
      doc <- officer::body_add_break(doc)
    }

    # Add table title if provided
    if (!is.null(table_titles)) {
      doc <- doc |>
        officer::body_add_par(table_titles[i], style = "heading 2")
    }

    # Add caption if provided
    if (!is.null(captions)) {
      doc <- doc |>
        officer::body_add_par(captions[i], style = "Normal")
    }

    # Identify numeric columns for right alignment
    numeric_cols <- names(tbl)[sapply(tbl, is.numeric)]

    # Create flextable
    ft <- flextable::flextable(tbl) |>
      flextable::theme_booktabs() |>
      flextable::set_table_properties(width = 1, layout = "autofit") |>
      flextable::fontsize(size = 11, part = "all") |>
      flextable::font(fontname = "Times New Roman", part = "all") |>
      flextable::align(align = "center", part = "all") |>
      flextable::bold(part = "header") |>
      flextable::padding(padding = 4, part = "all")

    # Right-align numeric columns if any exist
    if (length(numeric_cols) > 0) {
      ft <- ft |>
        flextable::align(j = numeric_cols, align = "right", part = "body")
    }

    # Add flextable to document
    doc <- doc |>
      flextable::body_add_flextable(ft)
  }

  # Save document
  print(doc, target = output_path)

  message("Exported ", n_tables, " table(s) to: ", output_path)
  invisible(output_path)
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
    bins = 15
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
      ggplot2::scale_fill_distiller(palette = "Blues", trans = "reverse") +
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
        legend.position = "none",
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
  combined_effort <- sim_effort_vessel |>
    dplyr::left_join(
      obs_effort_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    )

  vessel_fe_plot_rule3 <- make_loglog_bin_fit_plot(
    df = combined_effort,
    x_col = "fishingtime_obs",
    y_col = "fishingtime_sim",
    xlab = "Observed fishing effort (h)",
    ylab = "Simulated fishing effort (h)",
    bins = 15
  )

  # =========================
  # 2) Landings fit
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
  combined_landings <- sim_landings_vessel |>
    dplyr::left_join(
      obs_landings_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      tons_sim = catch_kg_sim / 1000,
      tons_obs = catch_kg_obs / 1000
    )

  vessel_landings_plot_rule3 <- make_loglog_bin_fit_plot(
    df = combined_landings,
    x_col = "tons_obs",
    y_col = "tons_sim",
    xlab = "Observed landings (mt)",
    ylab = "Simulated landings (mt)",
    bins = 20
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
  combined_data <- sim_landings |>
    dplyr::left_join(
      obs_landings_by_species,
      by = "species",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      tons_sim = kg_sim / 1000,
      tons_obs = kg_obs / 1000
    )

  # --- Summarise simulation ensemble by species ---
  summary_data <- combined_data |>
    dplyr::group_by(species, tons_obs, sp_type_obs) |>
    dplyr::summarise(
      median_sim = stats::median(tons_sim, na.rm = TRUE),
      p5 = stats::quantile(tons_sim, 0.05, na.rm = TRUE),
      p95 = stats::quantile(tons_sim, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(
      is.finite(tons_obs),
      is.finite(median_sim),
      is.finite(p5),
      is.finite(p95),
      tons_obs > 0,
      median_sim > 0,
      p5 > 0,
      p95 > 0
    )

  # --- Axis limits ---
  axis_limits <- range(
    c(
      summary_data$tons_obs,
      summary_data$median_sim,
      summary_data$p5,
      summary_data$p95
    ),
    na.rm = TRUE
  )
  axis_limits[1] <- max(axis_limits[1], 0.01)
  log_breaks <- get_log_breaks(axis_limits)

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
      ggplot2::aes(ymin = p5, ymax = p95),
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
      breaks = log_breaks,
      labels = log_breaks
    ) +
    ggplot2::scale_y_log10(
      limits = c(
        round_down_nice(axis_limits[1]),
        round_up_nice(axis_limits[2])
      ),
      breaks = log_breaks,
      labels = log_breaks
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
      x = "Observed landings (mt)",
      y = "Simulated landings (mt)"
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
    labels = c("a)", "b)", "c)"),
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
  fe_variable = "fe_cumT",
  rule_3 = TRUE,
  break_type = "quantile",
  prob_method = "norm"
) {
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

  obs_sum_spatial <- obs_spatial |>
    sf::st_drop_geometry() |>
    dplyr::select(Index, fe_cumT = dplyr::all_of(fe_variable)) |>
    dplyr::filter(fe_cumT != 0)

  obs_sum_aggregate <- obs_aggregate |>
    dplyr::select(Index, fe_cumT) |>
    dplyr::filter(fe_cumT != 0)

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

  sim_sum <- vmslike_validation_sf |>
    sf::st_drop_geometry() |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe_cumT = mean(fe, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(fe_cumT > 0)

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
  custom_palette <- c(
    "#d9d9d9",
    "#b2e2e2",
    "#66c2a4",
    "#fecc5c",
    "#fd8d3c",
    "#f03b20",
    "#bd0026"
  )

  breaks <- classInt::classIntervals(
    var = fe_to_plot$fe_cumT,
    n = length(custom_palette) - 1,
    style = break_type
  )$brks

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

  fe_to_plot$fe_cat <- cut(
    fe_to_plot$fe_cumT,
    breaks = breaks,
    include.lowest = TRUE,
    labels = labels
  )

  # ---- 5) States outlines (namespace fix) + bbox (simple, no sf conversion needed) ----
  states <- ggplot2::map_data("state", region = "california")
  xmin <- min(states$long, na.rm = TRUE)
  xmax <- max(states$long, na.rm = TRUE)
  ymin <- min(states$lat, na.rm = TRUE)
  ymax <- max(states$lat, na.rm = TRUE)

  facet_labels <- c(
    "sim" = "Simulation",
    "obs" = "Observed",
    "diff" = "Difference"
  )

  fe_main_subset <- fe_to_plot |>
    dplyr::select(geometry, fe_cat, source) |>
    dplyr::mutate(source = factor(source, levels = c("obs", "sim")))

  fe_map_sim_vs_obs <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = states,
      ggplot2::aes(x = long, y = lat, group = group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = fe_main_subset,
      ggplot2::aes(fill = fe_cat),
      color = NA
    ) +
    ggplot2::scale_fill_manual(
      values = custom_palette,
      name = "Fishing Effort (h)",
      na.translate = FALSE
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, byrow = TRUE)) +
    ggnewscale::new_scale_fill() +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      fill = "white",
      color = "blue",
      alpha = 0.1
    ) +
    ggplot2::facet_wrap(
      ~source,
      labeller = ggplot2::as_labeller(facet_labels)
    ) +
    ggplot2::coord_sf(
      xlim = c(xmin - 1, xmax - 3),
      ylim = c(ymin - 0.1, ymax)
    ) +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      strip.text = ggplot2::element_text(hjust = 0, vjust = 3),
      panel.spacing = grid::unit(-3, "lines"),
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
      size = 2.6,
      stroke = 0.5,
      fill = "white",
      color = "black",
      inherit.aes = FALSE
    ) +
    ggplot2::geom_text(
      data = marker_df,
      ggplot2::aes(x = x, y = y, label = lab),
      vjust = -0.9,
      size = 3,
      inherit.aes = FALSE
    ) +
    ggplot2::labs(
      title = "",
      x = "Full distribution of Δ fishing effort (h)",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8))
    )

  bx_stats <- grDevices::boxplot.stats(difference_to_plot$fe_cumT)$stats
  whisker_lims <- range(bx_stats, na.rm = TRUE)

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
      hjust = 0,
      vjust = -3,
      inherit.aes = FALSE
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_flip(ylim = whisker_lims, clip = "off") +
    ggplot2::labs(
      x = "Δ fishing effort detail (h)",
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
      left = 0.5,
      bottom = 0.40,
      right = 0.98,
      top = 0.90,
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
      x = "Observed fishing effort (h)",
      y = "Simulated fishing effort (h)"
    ) +
    ggplot2::annotate(
      "text",
      x = axis_limits[1],
      y = axis_limits[2],
      label = paste0("R\u00b2 = ", round(r_squared, 3)),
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
      legend.position = "none",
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
      labels = c("b)", "c)"),
      label_size = 12,
      ncol = 1,
      rel_heights = c(0.33, 0.67),
      align = "hv"
    ),
    labels = c("a)", ""),
    label_size = 12,
    ncol = 2,
    rel_widths = c(0.60, 0.40),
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
  fe_variable = "fe_cumT",
  rule_3 = TRUE,
  break_type = "quantile",
  prob_method = "norm"
) {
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
  ca_sum <- ca_raw |>
    sf::st_transform(4326) |>
    sf::st_drop_geometry() |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe_len = sum(.data$fe_len, na.rm = TRUE),
      fe_cumT = sum(.data$fe_cumT, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$fe_len != 0, .data$fe_cumT != 0)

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

  sim_sum <- sim_df |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      fe = mean(.data[[sim_value_col]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$fe > 0)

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

  # ---- States outline + bbox (namespaced; bbox from raw coords) ----
  states <- ggplot2::map_data("state", region = "california")
  states_bbox <- list(
    xmin = min(states$long, na.rm = TRUE),
    xmax = max(states$long, na.rm = TRUE),
    ymin = min(states$lat, na.rm = TRUE),
    ymax = max(states$lat, na.rm = TRUE)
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
    ggplot2::geom_polygon(
      data = states,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = fe_diff_fake_q,
      ggplot2::aes(fill = .data$fe_diff),
      color = NA
    ) +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      fill = "white",
      color = "blue",
      alpha = 0.1
    ) +
    ggplot2::scale_fill_gradient2(
      low = "black",
      mid = "white",
      high = "red",
      midpoint = 0,
      name = "Δ Effort (h)\nSimulated - Observed",
      trans = "identity",
      breaks = c(q[[1]], -200, 0, 200, q[[2]]),
      labels = c("Q1", "-200", "0", "200", "Q99"),
      na.value = "transparent",
      guide = ggplot2::guide_colourbar(
        label.theme = ggplot2::element_text(
          angle = 45,
          size = 8,
          margin = ggplot2::margin(t = 9)
        ),
        title.theme = ggplot2::element_text(
          size = 9,
          margin = ggplot2::margin(b = 20, r = 5)
        )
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
    dplyr::mutate(plot_title = "Full distribution of Δ effort (h)")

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
      hjust = 0,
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
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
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
        size = 7.5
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
    mutate(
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

#### Relative effort fit ----

generate_relative_effort_validation_plot <- function(
  loglike_validation_output,
  filtered_vmstix_data,
  vessels_id_mapping,
  vessels_specifications,
  general_directories_validation,
  metiers_names
) {
  # ---- Parse metier and harbour from validation loglike ----
  names_harbours_path <- glue::glue(
    "{general_directories_validation$main.path.ibm}/",
    "harboursspe_{general_directories_validation$application}/",
    "names_harbours.dat"
  )
  names_harbours <- read.table(names_harbours_path, header = TRUE) |>
    dplyr::rename(idx_node = node, harbour = name)

  metiers_names_path <- glue::glue(
    "{general_directories_validation$main.path.ibm}/",
    "metiersspe_{general_directories_validation$application}/",
    "metier_names.dat"
  )
  metiers_names <- read.table(metiers_names_path, header = TRUE)

  loglike <- loglike_validation_output |>
    dplyr::left_join(names_harbours, by = "idx_node")

  # Parse freq_metiers to extract metier index and frequency
  parsed_loglike <- loglike |>
    dplyr::mutate(
      freq_info = stringr::str_extract(freq_metiers, "(?<=_).*"),
      freq_info = ifelse(is.na(freq_info), "", freq_info)
    ) |>
    dplyr::rowwise() |>
    dplyr::mutate(
      parsed = list(stringr::str_split(freq_info, "_")[[1]])
    ) |>
    tidyr::unnest(parsed) |>
    dplyr::mutate(
      metier_idx = as.numeric(
        stringr::str_extract(parsed, "^[0-9]+")
      ),
      metier_freq = as.numeric(
        stringr::str_extract(parsed, "(?<=:)[0-9.]+")
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      metier_idx = ifelse(
        is.na(metier_idx),
        as.numeric(
          stringr::str_extract(freq_metiers, "(?<=M\\()\\d+(?=\\))")
        ),
        metier_idx
      ),
      metier_freq = ifelse(is.na(metier_freq), 1, metier_freq)
    )

  # Adjust frequencies for multi-metier trips
  adjust_freq <- loglike_validation_output |>
    dplyr::mutate(
      nb_metier_trip = stringr::str_count(freq_metiers, "_")
    ) |>
    dplyr::filter(nb_metier_trip > 1) |>
    dplyr::mutate(freq_adjust = 0.01 / nb_metier_trip) |>
    dplyr::select(VE_REF, numTrips, freq_metiers, simulation, freq_adjust)

  parsed_loglike <- parsed_loglike |>
    dplyr::left_join(
      adjust_freq,
      by = c("VE_REF", "numTrips", "freq_metiers", "simulation")
    ) |>
    dplyr::mutate(
      freq_adjust = tidyr::replace_na(freq_adjust, 0),
      metier_freq = metier_freq + freq_adjust,
      timeatsea = ifelse(
        timeatsea != 0,
        timeatsea * metier_freq,
        timeatsea
      )
    ) |>
    dplyr::left_join(
      metiers_names |>
        dplyr::mutate(metier = sub("_[0-9]+$", "", name)),
      by = c("metier_idx" = "idx")
    ) |>
    dplyr::select(-name, -freq_info, -parsed, -freq_adjust)

  # ---- Simulated relative effort ----
  sim_relative_effort <- parsed_loglike |>
    dplyr::group_by(VE_REF, metier, harbour) |>
    dplyr::summarise(
      trip_duration = sum(timeatsea, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(VE_REF) |>
    dplyr::mutate(RelativeEffort = trip_duration / sum(trip_duration)) |>
    dplyr::ungroup() |>
    dplyr::select(-trip_duration)

  # ---- Observed relative effort ----
  obs_data <- filtered_vmstix_data$filtered_matched_vmstix |>
    dplyr::filter(vesselid %in% vessels_id_mapping$vesselid) |>
    dplyr::inner_join(
      vessels_specifications |>
        dplyr::distinct(vesselid, VesselId, Gear, gear_group, Port, port_code),
      by = c("vesselid", "metier" = "gear_group", "main_portid" = "port_code")
    ) |>
    dplyr::distinct(
      VMS_RECNO,
      landingreceiptnum,
      tmdiff_hr,
      VE_REF = VesselId,
      metier,
      harbour = Port
    )

  # obs_relative_effort <- obs_data |>
  #   dplyr::group_by(VE_REF, metier, harbour) |>
  #   dplyr::summarise(
  #     trip_duration = sum(tmdiff_hr, na.rm = TRUE),
  #     .groups = "drop"
  #   ) |>
  #   dplyr::group_by(VE_REF) |>
  #   dplyr::mutate(RelativeEffort = trip_duration / sum(trip_duration)) |>
  #   dplyr::ungroup() |>
  #   dplyr::select(-trip_duration)

  obs_relative_effort <- vessels_specifications |>
    mutate(metier = str_remove(dcf_gear, "_\\d+$")) |>
    group_by(VE_REF = VesselId, metier, harbour = Port) |>
    summarise(RelativeEffort = sum(RelativeEffort))

  # ---- Plot a): By Harbour (aggregated across metiers) ----
  obs_by_harbour <- obs_relative_effort |>
    dplyr::group_by(VE_REF, harbour) |>
    dplyr::summarise(RelativeEffort = sum(RelativeEffort), .groups = "drop") |>
    dplyr::group_by(VE_REF) |>
    dplyr::mutate(
      RelativeEffort_obs = RelativeEffort / sum(RelativeEffort)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-RelativeEffort)

  sim_by_harbour <- sim_relative_effort |>
    dplyr::group_by(VE_REF, harbour) |>
    dplyr::summarise(RelativeEffort = sum(RelativeEffort), .groups = "drop") |>
    dplyr::group_by(VE_REF) |>
    dplyr::mutate(
      RelativeEffort_sim = RelativeEffort / sum(RelativeEffort)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-RelativeEffort)

  comparison_harbour <- obs_by_harbour |>
    dplyr::full_join(sim_by_harbour, by = c("VE_REF", "harbour")) |>
    tidyr::replace_na(
      list(RelativeEffort_obs = 0, RelativeEffort_sim = 0)
    ) |>
    dplyr::mutate(
      difference = RelativeEffort_sim - RelativeEffort_obs
    )

  lm_harbour <- stats::lm(
    RelativeEffort_sim ~ RelativeEffort_obs,
    data = comparison_harbour
  )
  r_squared_harbour <- summary(lm_harbour)$r.squared

  p_harbour <- ggplot2::ggplot(
    comparison_harbour,
    ggplot2::aes(x = RelativeEffort_obs, y = RelativeEffort_sim)
  ) +
    ggplot2::geom_point(alpha = 0.5, color = "steelblue") +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "red",
      linewidth = 1
    ) +
    ggplot2::labs(
      title = "By harbour",
      subtitle = paste0(
        "R\u00b2 = ",
        round(r_squared_harbour, 4)
      ),
      x = "Observed Relative Effort",
      y = "Simulated Relative Effort"
    ) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "black"),
      axis.ticks = ggplot2::element_line(color = "black"),
      axis.ticks.length = grid::unit(0.25, "cm"),
      aspect.ratio = 1
    )

  p_harbour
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

# Old version
# select_vessels_fishing_in_closures <- function(
#   vmslike_scenarios_outputs,
#   closure_areas_file
# ) {
#   fe_displace <- do.call(
#     rbind,
#     vmslike_scenarios_outputs
#   )

#   vms_points <- vmslike_scenarios_outputs |>
#     bind_rows() |>
#     filter(SI_STATE == 1) |>
#     distinct(VE_REF, x, y) |>
#     st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

#   closure_areas_sf <- st_read(closure_areas_file, quiet = TRUE) |>
#     mutate(
#       lease_area = if_else(
#         PROTRACT_1 == "Crescent City",
#         "Humboldt",
#         "Morro Bay"
#       )
#     ) |>
#     group_by(lease_area) |>
#     summarise(.groups = "drop")

#   int <- st_intersection(vms_points, closure_areas_sf) |>
#     suppressWarnings() |>
#     suppressMessages()

#   vessels_fishing_in_closures <- int |>
#     distinct(VE_REF) |>
#     pull(VE_REF)

#   vessels_fishing_in_humboldt <- int |>
#     filter(lease_area == "Humboldt") |>
#     distinct(VE_REF) |>
#     pull(VE_REF)

#   vessels_fishing_in_morrobay <- int |>
#     filter(lease_area == "Morro Bay") |>
#     distinct(VE_REF) |>
#     pull(VE_REF)

#   return(list(
#     vessels_fishing_in_closures = vessels_fishing_in_closures,
#     vessels_fishing_in_humboldt = vessels_fishing_in_humboldt,
#     vessels_fishing_in_morrobay = vessels_fishing_in_morrobay
#   ))
# }

# Updated version (testing)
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

# Old version
# calculate_leaseblock_vmslike_fe_by_grouping <- function(
#   vmslike_scenarios_outputs,
#   loglike_by_metier_scenarios_outputs,
#   blocks_shore_eez_file,
#   scenario = "baseline",
#   grouping_by = "metier" # Options: metier, harbour, lease_vessel
# ) {
#   if (!"closure" %in% names(vmslike_scenarios_outputs)) {
#     scenario <- names(vmslike_scenarios_outputs)[2]
#   }
#   # Load lease blocks
#   leaseblock <- st_read(blocks_shore_eez_file) |>
#     st_zm() |>
#     suppressWarnings() |>
#     suppressMessages() |>
#     mutate(Index = row_number()) |>
#     st_transform(crs = "+proj=longlat +datum=WGS84")

#   vmslike_scenarios_outputs <- vmslike_scenarios_outputs[[scenario]]
#   loglike_by_metier_scenarios_outputs <- loglike_by_metier_scenarios_outputs[[
#     scenario
#   ]]

#   # Get simulation names
#   sims <- unique(vmslike_scenarios_outputs$simulation)

#   # Store each simulation's output
#   sim_outputs <- list()

#   for (sim in sims) {
#     # Prepare VMS data
#     vms <- vmslike_scenarios_outputs |>
#       filter(simulation == sim) |>
#       mutate(tdiff_h = 1)

#     vms.fish <- vms |>
#       filter(SI_STATE == 1) |>
#       mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
#       rename(longitude = x, latitude = y)

#     # Prepare logbook data
#     loglike <- loglike_by_metier_scenarios_outputs |>
#       filter(simulation == sim) |>
#       mutate(trip_id = paste(VE_REF, tstep_dep, sep = "."))

#     multi_metier_ids <- loglike |>
#       filter(nb_metier_trip > 1) |>
#       pull(trip_id) |>
#       unique()

#     max_metier_rows <- loglike |>
#       filter(trip_id %in% multi_metier_ids) |>
#       group_by(trip_id) |>
#       filter(
#         nb_metier_trip > 1,
#         metier_freq == max(metier_freq, na.rm = TRUE)
#       ) |>
#       slice(1) |>
#       ungroup()

#     loglike <- loglike |>
#       filter(!trip_id %in% multi_metier_ids) |>
#       bind_rows(max_metier_rows)

#     vms.fish <- vms.fish |>
#       left_join(
#         loglike |> dplyr::select(trip_id, !!sym(grouping_by)),
#         by = "trip_id"
#       )

#     vms_points <- vms.fish |>
#       st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

#     int <- st_intersection(vms_points, leaseblock) |>
#       suppressWarnings() |>
#       suppressMessages()

#     gridded_fe <- int |>
#       group_by(!!sym(grouping_by), Index) |>
#       summarise(tdiff_h = sum(tdiff_h), n_ship = n_distinct(VE_REF)) |>
#       ungroup() |>
#       st_drop_geometry() |>
#       na.omit() |>
#       left_join(leaseblock, by = "Index") |>
#       st_as_sf()

#     sim_outputs[[sim]] <- gridded_fe
#   }

#   # Combine outputs and average numeric columns
#   combined <- bind_rows(sim_outputs, .id = "simulation")

#   # Ensure all combinations of simulation and Index exist, filling with 0 where missing
#   combined_complete <- combined %>%
#     st_drop_geometry() %>%
#     dplyr::select(-c(BLK_NUM, PROT_NUM, Shape_Leng, Shape_Area)) |>
#     complete(
#       simulation,
#       !!sym(grouping_by),
#       Index,
#       fill = list(tdiff_h = 0, n_ship = 0)
#     ) |>
#     left_join(
#       leaseblock |> dplyr::select(Index, geometry) |> distinct(Index, geometry),
#       by = "Index"
#     ) |>
#     st_as_sf()

#   averaged_output <- combined_complete |>
#     group_by(
#       !!sym(grouping_by),
#       Index,
#       geometry
#     ) |>
#     summarise(
#       tdiff_h = mean(tdiff_h, na.rm = TRUE),
#       n_ship = mean(n_ship, na.rm = TRUE),
#       .groups = "drop"
#     ) |>
#     ungroup() |>
#     filter(n_ship > 0, tdiff_h > 0) |>
#     mutate(scenario = !!scenario)

#   # Output list by metier + all
#   vmslike_cumtime_leaseblock_metier <- list()

#   for (value in unique(pull(averaged_output, !!sym(grouping_by)))) {
#     vmslike_cumtime_leaseblock_metier[[paste0(
#       paste("vms_cumtime_leaseblock_", grouping_by),
#       value,
#       "_final"
#     )]] <- averaged_output |>
#       filter(!!sym(grouping_by) == !!value)
#   }

#   vmslike_cumtime_leaseblock_metier[[
#     "vms_cumtime_leaseblock_metier_all_final"
#   ]] <-
#     averaged_output |>
#     group_by(Index) |>
#     summarise(
#       across(where(is.numeric), \(x) sum(x, na.rm = TRUE)),
#       .groups = "drop"
#     ) |>
#     mutate(!!sym(grouping_by) := "all", scenario = !!scenario)

#   vmslike_cumtime_leaseblock_metier[[
#     "vms_cumtime_leaseblock_metier_full_simu"
#   ]] <- combined_complete

#   return(vmslike_cumtime_leaseblock_metier)
# }

# Updated version (testing)
calculate_leaseblock_vmslike_fe_by_grouping <- function(
  vmslike_scenarios_outputs,
  loglike_by_metier_scenarios_outputs,
  blocks_shore_eez_file,
  scenario = "baseline",
  grouping_by = "metier"
) {
  if (!"closure" %in% names(vmslike_scenarios_outputs)) {
    scenario <- names(vmslike_scenarios_outputs)[2]
  }

  # 1. Load lease blocks and ensure CRS matches points (4326)
  leaseblock <- st_read(blocks_shore_eez_file, quiet = TRUE) |>
    st_zm() |>
    mutate(Index = row_number()) |>
    st_transform(4326) # Assuming VMS points are standard GPS coordinates

  vms_data <- vmslike_scenarios_outputs[[scenario]]
  loglike_data <- loglike_by_metier_scenarios_outputs[[scenario]]

  # 2. Extract Dominant Metier (Replaces the clunky multi_metier logic)
  # slice_max automatically handles keeping the row with the highest metier_freq
  loglike_dominant <- loglike_data |>
    mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
    group_by(simulation, trip_id) |>
    slice_max(order_by = metier_freq, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(simulation, trip_id, !!sym(grouping_by))

  # 3. Prep VMS and join logbook data globally (No For Loop!)
  vms_points <- vms_data |>
    filter(SI_STATE == 1) |>
    mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
    inner_join(loglike_dominant, by = c("simulation", "trip_id")) |>
    st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

  # 4. Global Spatial Join (One fast operation for all simulations)
  vms_joined <- st_join(
    vms_points,
    leaseblock |> select(Index), # Only keep Index to save memory
    join = st_intersects,
    left = FALSE
  ) |>
    st_drop_geometry() # Drop immediately after join

  # 5. Summarise Effort (Using n() instead of dummy tdiff_h)
  gridded_fe <- vms_joined |>
    group_by(simulation, !!sym(grouping_by), Index) |>
    summarise(
      tdiff_h = n(),
      n_ship = n_distinct(VE_REF),
      .groups = "drop"
    )

  # 6. Fill missing combinations and calculate averages
  combined_complete <- gridded_fe |>
    complete(
      simulation,
      !!sym(grouping_by),
      Index = leaseblock$Index,
      fill = list(tdiff_h = 0, n_ship = 0)
    )

  averaged_output <- combined_complete |>
    group_by(!!sym(grouping_by), Index) |>
    summarise(
      tdiff_h = mean(tdiff_h, na.rm = TRUE),
      n_ship = mean(n_ship, na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter(n_ship > 0, tdiff_h > 0) |>
    mutate(scenario = !!scenario) |>
    # Re-attach geometry
    left_join(leaseblock |> select(Index, geometry), by = "Index") |>
    st_as_sf()

  # 7. Output list creation
  vmslike_cumtime_leaseblock_metier <- list()
  group_values <- unique(averaged_output[[grouping_by]])

  for (val in group_values) {
    list_name <- paste0(
      "vms_cumtime_leaseblock_",
      grouping_by,
      "_",
      val,
      "_final"
    )
    vmslike_cumtime_leaseblock_metier[[list_name]] <- averaged_output |>
      filter(!!sym(grouping_by) == val)
  }

  vmslike_cumtime_leaseblock_metier[[
    "vms_cumtime_leaseblock_metier_all_final"
  ]] <- averaged_output |>
    st_drop_geometry() |>
    group_by(Index) |>
    summarise(
      tdiff_h = sum(tdiff_h, na.rm = TRUE),
      n_ship = sum(n_ship, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(!!sym(grouping_by) := "all", scenario = !!scenario) |>
    left_join(leaseblock |> select(Index, geometry), by = "Index") |>
    st_as_sf()

  vmslike_cumtime_leaseblock_metier[[
    "vms_cumtime_leaseblock_metier_full_simu"
  ]] <- combined_complete |>
    left_join(leaseblock |> select(Index, geometry), by = "Index") |>
    st_as_sf()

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
    "closure" = "OSW",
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
  fe_displace_plots_for_zooming <- list()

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
        name = "Δ Effort (h)\nOSW - BAU",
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

    fe_displace_plots_for_zooming[[m]] <- plot_obj
  }

  # ZOOM in lease areas plots

  # Bounding boxes
  bbox_list <- list(
    'Morro Bay' = list(
      xmin = -122.5,
      xmax = -120.7,
      ymin = 34.555,
      ymax = 36.855
    ),
    Humboldt = list(xmin = -125.4, xmax = -123.6, ymin = 39.7, ymax = 42)
  )

  # Initialize list to store zoomed plots
  zoomed_plot_list <- list()

  # Loop through each plot and bbox
  for (plot_name in names(fe_displace_plots_for_zooming)) {
    original_plot <- fe_displace_plots_for_zooming[[plot_name]]
    zoomed_plot_list[[plot_name]] <- list()

    for (bbox_name in names(bbox_list)) {
      bbox <- bbox_list[[bbox_name]]

      zoomed_plot <- original_plot +
        coord_sf(
          xlim = c(bbox$xmin, bbox$xmax),
          ylim = c(bbox$ymin, bbox$ymax)
        ) +
        ggtitle(paste0(
          str_to_title(bbox_name),
          ": ",
          original_plot$labels$title
        ))

      zoomed_plot_list[[plot_name]][[bbox_name]] <- zoomed_plot
    }
  }

  return(list(
    fe_displace_plots = fe_displace_plots,
    fe_displace_zoomed_plot = zoomed_plot_list
  ))
}


generate_effort_group_maps <- function(
  data_closure,
  data_baseline,
  closure_areas_file,
  mask_3rule,
  grouping_by = "harbour",
  rule_3 = TRUE,
  break_type = "quantile"
) {
  fe_displace <- do.call(
    rbind,
    c(
      data_closure,
      data_baseline
    ) %>%
      .[names(.) != "vms_cumtime_leaseblock_metier_full_simu"]
  )

  # ---- Identify groups with effort in closure area ----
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
    dplyr::summarise(.groups = "drop")

  fe_baseline_all <- fe_displace |>
    dplyr::filter(.data[[grouping_by]] != "all", scenario == "baseline") |>
    dplyr::select(dplyr::all_of(grouping_by), Index, geometry, tdiff_h)

  if (grouping_by == "harbour") {
    int_mat_all <- sf::st_intersects(
      fe_baseline_all,
      closure_areas,
      sparse = FALSE
    )
    relevant_groups <- fe_baseline_all |>
      dplyr::mutate(in_closure = int_mat_all[, 1]) |>
      sf::st_drop_geometry() |>
      dplyr::filter(in_closure) |>
      dplyr::group_by(.data[[grouping_by]]) |>
      dplyr::summarise(
        h_effort = sum(tdiff_h, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::filter(h_effort > 0) |>
      dplyr::pull(.data[[grouping_by]])
  } else {
    relevant_groups <- setdiff(unique(fe_displace[[grouping_by]]), "all")
  }

  # Filter to relevant groups only (for maps)
  fe_displace <- fe_displace |>
    dplyr::filter(.data[[grouping_by]] %in% c(relevant_groups, "all"))

  # Compute difference (closure - baseline) per group
  compute_difference_sf <- function(group_name, fe_displace) {
    scenario_sf <- fe_displace |>
      dplyr::filter(.data[[grouping_by]] == group_name, scenario == "closure")
    baseline_sf <- fe_displace |>
      dplyr::filter(.data[[grouping_by]] == group_name, scenario == "baseline")

    comparison_left <- sf::st_join(
      scenario_sf,
      baseline_sf,
      suffix = c("_closure", "_baseline"),
      join = sf::st_equals
    )
    comparison_right <- sf::st_join(
      baseline_sf,
      scenario_sf,
      suffix = c("_baseline", "_closure"),
      join = sf::st_equals
    )
    comparison <- dplyr::bind_rows(comparison_left, comparison_right) |>
      dplyr::distinct() |>
      dplyr::mutate(
        tdiff_h_closure = tidyr::replace_na(tdiff_h_closure, 0),
        tdiff_h_baseline = tidyr::replace_na(tdiff_h_baseline, 0),
        fe_cumT_diff = tdiff_h_closure - tdiff_h_baseline
      )

    comparison |>
      dplyr::transmute(
        !!rlang::sym(grouping_by) := group_name,
        Index = dplyr::coalesce(Index_closure, Index_baseline),
        geometry = geometry,
        tdiff_h = fe_cumT_diff,
        n_ship = NA_real_,
        scenario = "difference"
      )
  }

  difference_sf_list <- lapply(
    setdiff(unique(fe_displace[[grouping_by]]), "all"),
    compute_difference_sf,
    fe_displace = fe_displace
  )
  difference_sf <- dplyr::bind_rows(difference_sf_list)

  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_union()

  custom_palette <- c(
    "#d9d9d9",
    "#b2e2e2",
    "#66c2a4",
    "#fecc5c",
    "#fd8d3c",
    "#f03b20",
    "#bd0026"
  )

  states <- ggplot2::map_data("state", region = "california")

  breaks <- classInt::classIntervals(
    fe_displace |>
      dplyr::filter(.data[[grouping_by]] == "all") |>
      dplyr::pull(tdiff_h),
    n = length(custom_palette) - 1,
    style = break_type
  )$brks

  rounded_breaks <- round(breaks, 0)
  decimal_places <- 0
  while (length(unique(rounded_breaks)) < length(breaks)) {
    decimal_places <- decimal_places + 1
    rounded_breaks <- round(breaks, decimal_places)
  }

  labels <- paste(head(rounded_breaks, -1), tail(rounded_breaks, -1), sep = "-")

  fe_displace$fe_cat <- cut(
    fe_displace$tdiff_h,
    breaks = breaks,
    include.lowest = TRUE,
    labels = labels
  )

  states_bbox <- sf::st_bbox(sf::st_as_sf(
    states,
    coords = c("long", "lat"),
    crs = 4326
  ))

  # Build facet labels dynamically from group names
  scenario_labels <- c(
    "baseline" = "BAU",
    "closure" = "OSW",
    "difference" = "Difference"
  )
  all_group_names <- setdiff(unique(fe_displace[[grouping_by]]), "all")
  group_labels <- setNames(gsub("_", " ", all_group_names), all_group_names)
  facet_labels <- c(scenario_labels, group_labels)

  if (isTRUE(rule_3)) {
    mask_3rule_geom <- mask_3rule |> dplyr::pull(geometry)
    fe_displace <- fe_displace |> dplyr::filter(geometry %in% mask_3rule_geom)
    difference_sf <- difference_sf |>
      dplyr::filter(geometry %in% mask_3rule_geom)
  }

  group_plots <- list()

  for (group_name in setdiff(unique(fe_displace[[grouping_by]]), "all")) {
    fe_diff_fake <- difference_sf |>
      dplyr::filter(.data[[grouping_by]] == group_name) |>
      dplyr::mutate(
        scenario = "difference",
        fe_diff = tdiff_h,
        !!rlang::sym(grouping_by) := as.character(.data[[grouping_by]])
      ) |>
      dplyr::select(
        Index,
        geometry,
        fe_diff,
        dplyr::all_of(grouping_by),
        scenario
      )

    q <- stats::quantile(
      fe_diff_fake$fe_diff,
      probs = c(0.01, 0.99),
      na.rm = TRUE
    )

    fe_diff_fake_q <- fe_diff_fake |>
      dplyr::mutate(
        fe_diff = dplyr::if_else(fe_diff < q[[1]], q[[1]], fe_diff),
        fe_diff = dplyr::if_else(fe_diff > q[[2]], q[[2]], fe_diff)
      )

    fe_main_subset <- fe_displace |>
      dplyr::filter(.data[[grouping_by]] == group_name) |>
      dplyr::select(
        Index,
        geometry,
        fe_cat,
        dplyr::all_of(grouping_by),
        scenario
      )

    fe_augmented <- dplyr::bind_rows(fe_main_subset, fe_diff_fake_q)

    plot_obj <- ggplot2::ggplot(fe_augmented) +
      ggplot2::geom_polygon(
        data = states,
        ggplot2::aes(x = long, y = lat, group = group),
        fill = NA,
        color = "black",
        linewidth = 0.1
      ) +
      ggplot2::geom_sf(
        data = ~ subset(.x, scenario != "difference"),
        ggplot2::aes(fill = fe_cat),
        color = NA
      ) +
      ggplot2::scale_fill_manual(
        values = custom_palette,
        name = "Fishing effort (h)",
        na.translate = FALSE
      ) +
      ggnewscale::new_scale_fill() +
      ggplot2::geom_sf(
        data = ~ subset(.x, scenario == "difference"),
        ggplot2::aes(fill = fe_diff),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = closure_areas_sf,
        ggplot2::aes(geometry = geometry),
        fill = "white",
        color = "blue",
        alpha = 0.1
      ) +
      ggplot2::scale_fill_gradient2(
        low = "black",
        mid = "white",
        high = "red",
        midpoint = 0,
        name = "\u0394 Effort (h)\nOSW - BAU",
        limits = c(q[[1]], q[[2]]),
        breaks = c(
          q[[1]],
          round(q[[1]] / 2 / 5) * 5,
          0,
          round(q[[2]] / 2 / 5) * 5,
          q[[2]]
        ),
        labels = c(
          "Q1",
          paste(round(q[[1]] / 2 / 5) * 5),
          0,
          paste(round(q[[2]] / 2 / 5) * 5),
          "Q99"
        ),
        na.value = "transparent",
        guide = ggplot2::guide_colourbar(
          label.theme = ggplot2::element_text(
            angle = 45,
            size = 8,
            margin = ggplot2::margin(t = 9)
          ),
          title.theme = ggplot2::element_text(
            size = 9,
            margin = ggplot2::margin(b = 20, r = 5)
          )
        )
      ) +
      ggplot2::facet_wrap(
        ~scenario,
        labeller = ggplot2::as_labeller(facet_labels)
      ) +
      ggplot2::coord_sf(
        xlim = c(states_bbox["xmin"] - 1, states_bbox["xmax"] - 3),
        ylim = c(states_bbox["ymin"] - 0.1, states_bbox["ymax"])
      ) +
      ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
      ggplot2::labs(title = facet_labels[[group_name]]) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(size = 12, face = "bold"),
        strip.text = ggplot2::element_text(hjust = 0, vjust = 3),
        panel.spacing = grid::unit(-3, "lines"),
        legend.title = ggplot2::element_text(size = 9),
        legend.text = ggplot2::element_text(size = 8),
        legend.key.size = grid::unit(0.5, "cm"),
        legend.spacing.y = grid::unit(0.1, "cm"),
        legend.position = "top",
        legend.background = ggplot2::element_rect(
          fill = scales::alpha("white", 0.6),
          color = NA
        ),
        legend.box = "horizontal",
        plot.caption.position = "panel"
      )

    fe_diff_fake$plot_title <- "Full distribution of \u0394 effort (h)"
    diff_distribution <- fe_diff_fake |>
      ggplot2::ggplot(ggplot2::aes(x = "", y = fe_diff)) +
      ggplot2::geom_violin(
        fill = "gray80",
        color = "black",
        linewidth = 0.1
      ) +
      ggplot2::geom_segment(
        data = data.frame(y = q),
        ggplot2::aes(x = 0.8, xend = 1.2, y = y, yend = y),
        color = "red",
        linewidth = 0.3
      ) +
      ggplot2::annotate(
        "text",
        x = 1.25,
        y = q[1],
        label = "Q1",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      ggplot2::annotate(
        "text",
        x = 1.25,
        y = q[2],
        label = "Q99",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      ggplot2::facet_grid(. ~ plot_title) +
      ggplot2::coord_flip() +
      ggplot2::labs(y = "", x = NULL) +
      ggplot2::theme_bw(base_size = 8) +
      ggplot2::theme(
        axis.text.y = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        axis.title = ggplot2::element_blank(),
        panel.grid = ggplot2::element_blank(),
        plot.background = ggplot2::element_rect(fill = "white", color = NA),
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
          size = 7.5
        )
      )

    group_plots[[group_name]] <- cowplot::ggdraw(plot_obj) +
      cowplot::draw_plot(
        diff_distribution,
        x = 0.73,
        y = 0.55,
        width = 0.25,
        height = 0.15
      )
  }

  return(list(group_plots = group_plots))
}


# ==============================================================================
# Spatial crowding regression + reference share map + lease contribution table
# ==============================================================================
generate_crowding_regression <- function(
  data_closure,
  data_baseline,
  closure_areas_file,
  mask_3rule,
  grouping_by = "harbour",
  reference_group = "Eureka",
  rule_3 = TRUE,
  paired = TRUE,
  n_boot = 1000
) {
  # ---- Extract replicate-level data before it gets dropped ----
  fe_simu_closure <- data_closure[[
    "vms_cumtime_leaseblock_metier_full_simu"
  ]] |>
    dplyr::mutate(scenario = "closure")
  fe_simu_baseline <- data_baseline[[
    "vms_cumtime_leaseblock_metier_full_simu"
  ]] |>
    dplyr::mutate(scenario = "baseline")

  fe_displace <- do.call(
    rbind,
    c(
      data_closure,
      data_baseline
    ) %>%
      .[names(.) != "vms_cumtime_leaseblock_metier_full_simu"]
  )

  # ---- Identify groups with effort in closure area ----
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
    dplyr::summarise(.groups = "drop")

  fe_baseline_all <- fe_displace |>
    dplyr::filter(.data[[grouping_by]] != "all", scenario == "baseline") |>
    dplyr::select(dplyr::all_of(grouping_by), Index, geometry, tdiff_h)

  if (grouping_by == "harbour") {
    int_mat_all <- sf::st_intersects(
      fe_baseline_all,
      closure_areas,
      sparse = FALSE
    )
    fe_baseline_all <- fe_baseline_all |>
      dplyr::mutate(in_closure = int_mat_all[, 1])

    relevant_groups <- fe_baseline_all |>
      sf::st_drop_geometry() |>
      dplyr::filter(in_closure) |>
      dplyr::group_by(.data[[grouping_by]]) |>
      dplyr::summarise(
        h_effort = sum(tdiff_h, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::filter(h_effort > 0) |>
      dplyr::pull(.data[[grouping_by]])
  } else {
    relevant_groups <- setdiff(unique(fe_displace[[grouping_by]]), "all")
    fe_baseline_all <- fe_baseline_all |>
      dplyr::mutate(in_closure = TRUE)
  }

  # ---- Compute total baseline effort per group ----
  fe_baseline_for_total <- fe_baseline_all
  if (isTRUE(rule_3)) {
    mask_3rule_geom <- mask_3rule |> dplyr::pull(geometry)
    fe_baseline_for_total <- fe_baseline_for_total |>
      dplyr::filter(geometry %in% mask_3rule_geom)
  }

  total_effort_by_group <- fe_baseline_for_total |>
    sf::st_drop_geometry() |>
    dplyr::group_by(.data[[grouping_by]]) |>
    dplyr::summarise(
      total_effort_h = sum(tdiff_h, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(total_effort_h > 0)

  all_groups <- total_effort_by_group[[grouping_by]]

  # Filter to relevant groups only
  fe_displace <- fe_displace |>
    dplyr::filter(.data[[grouping_by]] %in% c(relevant_groups, "all"))

  # Compute difference (closure - baseline) per group
  compute_difference_sf <- function(group_name, fe_displace) {
    scenario_sf <- fe_displace |>
      dplyr::filter(.data[[grouping_by]] == group_name, scenario == "closure")
    baseline_sf <- fe_displace |>
      dplyr::filter(.data[[grouping_by]] == group_name, scenario == "baseline")

    comparison_left <- sf::st_join(
      scenario_sf,
      baseline_sf,
      suffix = c("_closure", "_baseline"),
      join = sf::st_equals
    )
    comparison_right <- sf::st_join(
      baseline_sf,
      scenario_sf,
      suffix = c("_baseline", "_closure"),
      join = sf::st_equals
    )
    comparison <- dplyr::bind_rows(comparison_left, comparison_right) |>
      dplyr::distinct() |>
      dplyr::mutate(
        tdiff_h_closure = tidyr::replace_na(tdiff_h_closure, 0),
        tdiff_h_baseline = tidyr::replace_na(tdiff_h_baseline, 0),
        fe_cumT_diff = tdiff_h_closure - tdiff_h_baseline
      )

    comparison |>
      dplyr::transmute(
        !!rlang::sym(grouping_by) := group_name,
        Index = dplyr::coalesce(Index_closure, Index_baseline),
        geometry = geometry,
        tdiff_h = fe_cumT_diff,
        n_ship = NA_real_,
        scenario = "difference"
      )
  }

  difference_sf_list <- lapply(
    setdiff(unique(fe_displace[[grouping_by]]), "all"),
    compute_difference_sf,
    fe_displace = fe_displace
  )
  difference_sf <- dplyr::bind_rows(difference_sf_list)

  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_union()

  # Build facet labels dynamically from group names
  scenario_labels <- c(
    "baseline" = "BAU",
    "closure" = "OSW",
    "difference" = "Difference"
  )
  all_group_names <- setdiff(unique(fe_displace[[grouping_by]]), "all")
  group_labels <- setNames(gsub("_", " ", all_group_names), all_group_names)
  facet_labels <- c(scenario_labels, group_labels)

  if (isTRUE(rule_3)) {
    fe_displace <- fe_displace |> dplyr::filter(geometry %in% mask_3rule_geom)
    difference_sf <- difference_sf |>
      dplyr::filter(geometry %in% mask_3rule_geom)
  }

  # ---- Shared data structures ----
  geom_lookup <- difference_sf |>
    dplyr::group_by(Index) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(Index, geometry)

  diff_wide <- difference_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(Index, dplyr::all_of(grouping_by), tdiff_h) |>
    tidyr::pivot_wider(
      names_from = dplyr::all_of(grouping_by),
      values_from = tdiff_h,
      values_fill = 0
    )

  diff_wide_sf <- dplyr::left_join(diff_wide, geom_lookup, by = "Index") |>
    sf::st_as_sf(sf_column_name = "geometry")

  # ---- Distance from cell centroids to closure boundary ----
  diff_wide_sf$dist_closure_km <- as.numeric(
    sf::st_distance(
      sf::st_centroid(sf::st_transform(diff_wide_sf, 3310)),
      sf::st_transform(closure_areas_sf, 3310)
    )
  ) /
    1000

  ref_label <- gsub("_", " ", reference_group)

  # ---- Lease contribution table (harbour grouping only) ----
  if (grouping_by == "harbour") {
    fe_baseline_masked <- fe_baseline_all
    if (isTRUE(rule_3)) {
      fe_baseline_masked <- fe_baseline_masked |>
        dplyr::filter(geometry %in% mask_3rule_geom)
    }

    lease_contribution_tbl <- fe_baseline_masked |>
      sf::st_drop_geometry() |>
      dplyr::group_by(harbour) |>
      dplyr::summarise(
        total_effort_h = sum(tdiff_h, na.rm = TRUE),
        closure_effort_h = sum(tdiff_h[in_closure], na.rm = TRUE),
        .groups = "drop"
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
      dplyr::select(
        group_label,
        closure_effort_h,
        closure_share
      )
  } else {
    lease_contribution_tbl <- NULL
  }

  # ======================================================================
  # ---- Regression: spatial crowding from reference group displacement ----
  # ======================================================================

  # Combine replicate-level data — keep ALL groups
  fe_simu <- dplyr::bind_rows(fe_simu_closure, fe_simu_baseline)

  # Apply rule-of-3 mask if needed
  if (isTRUE(rule_3)) {
    fe_simu <- fe_simu |> dplyr::filter(geometry %in% mask_3rule_geom)
  }

  # Geometry and distance lookup from simulation data (covers all cells)
  geom_lookup_all <- fe_simu |>
    dplyr::group_by(Index) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(Index, geometry)

  dist_lookup_all <- geom_lookup_all |>
    dplyr::mutate(
      dist_closure_km = as.numeric(
        sf::st_distance(
          sf::st_centroid(sf::st_transform(geom_lookup_all, 3310)),
          sf::st_transform(closure_areas_sf, 3310)
        )
      ) /
        1000
    ) |>
    sf::st_drop_geometry() |>
    dplyr::select(Index, dist_closure_km)

  # Normalization: total baseline effort per group
  norm_lookup <- total_effort_by_group

  reg_groups <- setdiff(all_groups, reference_group)

  # Helper: normalize a wide delta table by total group effort
  normalize_delta_wide <- function(delta_wide_df) {
    for (g in norm_lookup[[grouping_by]]) {
      tot_g <- norm_lookup |>
        dplyr::filter(.data[[grouping_by]] == g) |>
        dplyr::pull(total_effort_h)
      if (length(tot_g) == 1 && tot_g > 0 && g %in% names(delta_wide_df)) {
        delta_wide_df[[g]] <- delta_wide_df[[g]] / tot_g
      }
    }
    delta_wide_df
  }

  # Helper: run regression for all non-reference groups
  # return_fits = TRUE also returns the lm object and data for diagnostics
  run_group_regressions <- function(
    delta_wide_df,
    reg_groups,
    return_fits = FALSE
  ) {
    results <- lapply(reg_groups, function(p) {
      if (
        !p %in% names(delta_wide_df) ||
          !reference_group %in% names(delta_wide_df)
      ) {
        return(NULL)
      }
      d <- delta_wide_df |>
        dplyr::select(
          delta_other = dplyr::all_of(p),
          delta_ref = dplyr::all_of(reference_group),
          dist_closure_km
        ) |>
        dplyr::filter(delta_other != 0 | delta_ref != 0)
      if (nrow(d) < 5) {
        return(NULL)
      }
      fit <- stats::lm(delta_other ~ delta_ref + dist_closure_km, data = d)
      s <- summary(fit)
      coef_tbl <- tibble::tibble(
        group = p,
        estimate = s$coefficients["delta_ref", "Estimate"],
        se = s$coefficients["delta_ref", "Std. Error"],
        p_value = s$coefficients["delta_ref", "Pr(>|t|)"],
        r2 = s$r.squared
      )
      if (return_fits) {
        return(list(coefs = coef_tbl, fit = fit, data = d))
      } else {
        return(coef_tbl)
      }
    })
    names(results) <- reg_groups
    results
  }

  # ---- Always build the mean-delta dataset (used for diagnostics + unpaired)
  fe_simu_mean <- fe_simu |>
    sf::st_drop_geometry() |>
    dplyr::group_by(.data[[grouping_by]], Index, scenario) |>
    dplyr::summarise(
      tdiff_h = mean(tdiff_h, na.rm = TRUE),
      .groups = "drop"
    )

  fe_mean_wide <- fe_simu_mean |>
    tidyr::pivot_wider(
      id_cols = c(Index, dplyr::all_of(grouping_by)),
      names_from = scenario,
      values_from = tdiff_h,
      values_fill = 0
    ) |>
    dplyr::mutate(delta = closure - baseline) |>
    dplyr::select(Index, dplyr::all_of(grouping_by), delta)

  delta_wide_mean <- fe_mean_wide |>
    tidyr::pivot_wider(
      id_cols = Index,
      names_from = dplyr::all_of(grouping_by),
      values_from = delta,
      values_fill = 0
    )

  delta_wide_mean <- normalize_delta_wide(delta_wide_mean)
  delta_wide_mean <- delta_wide_mean |>
    dplyr::left_join(dist_lookup_all, by = "Index")

  if (isTRUE(paired)) {
    # ==================================================================
    # PAIRED
    # ==================================================================
    message("Running paired replicate-level regressions...")

    simulations <- unique(fe_simu$simulation)

    replicate_coefs <- lapply(simulations, function(sim_k) {
      fe_k <- fe_simu |>
        sf::st_drop_geometry() |>
        dplyr::filter(simulation == sim_k) |>
        dplyr::select(dplyr::all_of(grouping_by), Index, scenario, tdiff_h)

      fe_k_wide <- fe_k |>
        tidyr::pivot_wider(
          id_cols = c(Index, dplyr::all_of(grouping_by)),
          names_from = scenario,
          values_from = tdiff_h,
          values_fill = 0
        ) |>
        dplyr::mutate(delta = closure - baseline) |>
        dplyr::select(Index, dplyr::all_of(grouping_by), delta)

      delta_wide_k <- fe_k_wide |>
        tidyr::pivot_wider(
          id_cols = Index,
          names_from = dplyr::all_of(grouping_by),
          values_from = delta,
          values_fill = 0
        )

      delta_wide_k <- normalize_delta_wide(delta_wide_k)
      delta_wide_k <- delta_wide_k |>
        dplyr::left_join(dist_lookup_all, by = "Index")

      results_k <- run_group_regressions(delta_wide_k, reg_groups)
      coefs_k <- dplyr::bind_rows(results_k)
      if (nrow(coefs_k) > 0) {
        coefs_k$simulation <- sim_k
      }
      coefs_k
    })

    replicate_coefs_df <- dplyr::bind_rows(replicate_coefs)

    regression_summary <- replicate_coefs_df |>
      dplyr::group_by(group) |>
      dplyr::summarise(
        mean_estimate = mean(estimate, na.rm = TRUE),
        sd_estimate = stats::sd(estimate, na.rm = TRUE),
        median_estimate = stats::median(estimate, na.rm = TRUE),
        q025 = stats::quantile(estimate, 0.025, na.rm = TRUE),
        q975 = stats::quantile(estimate, 0.975, na.rm = TRUE),
        mean_r2 = mean(r2, na.rm = TRUE),
        n_significant = sum(p_value < 0.05, na.rm = TRUE),
        n_replicates = dplyr::n(),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        group_label = dplyr::coalesce(
          unname(facet_labels[group]),
          gsub("_", " ", group)
        ),
        in_closure = group %in% relevant_groups,
        method = "paired"
      )

    ci_label <- paste0(
      "Mean \u00b1 95% interval across ",
      length(simulations),
      " paired simulation replicates"
    )
  } else {
    # ==================================================================
    # UNPAIRED
    # ==================================================================
    message(
      "Running unpaired approach: mean across replicates + bootstrap CIs..."
    )

    # Point estimates from single regression on means
    point_estimates <- run_group_regressions(delta_wide_mean, reg_groups)
    point_estimates <- dplyr::bind_rows(point_estimates)

    # Bootstrap CIs: resample cells with replacement
    message(paste0("  Bootstrapping ", n_boot, " iterations..."))
    set.seed(42)
    n_cells <- nrow(delta_wide_mean)

    boot_coefs <- lapply(seq_len(n_boot), function(b) {
      boot_idx <- sample(n_cells, n_cells, replace = TRUE)
      boot_data <- delta_wide_mean[boot_idx, ]
      results_b <- run_group_regressions(boot_data, reg_groups)
      coefs_b <- dplyr::bind_rows(results_b)
      if (nrow(coefs_b) > 0) {
        coefs_b$boot_id <- b
      }
      coefs_b
    })

    boot_coefs_df <- dplyr::bind_rows(boot_coefs)

    # Combine point estimates with bootstrap CIs
    boot_summary <- boot_coefs_df |>
      dplyr::group_by(group) |>
      dplyr::summarise(
        sd_estimate = stats::sd(estimate, na.rm = TRUE),
        q025 = stats::quantile(estimate, 0.025, na.rm = TRUE),
        q975 = stats::quantile(estimate, 0.975, na.rm = TRUE),
        .groups = "drop"
      )

    regression_summary <- point_estimates |>
      dplyr::rename(mean_estimate = estimate) |>
      dplyr::left_join(boot_summary, by = "group") |>
      dplyr::mutate(
        median_estimate = mean_estimate,
        mean_r2 = r2,
        n_significant = NA_integer_,
        n_replicates = n_boot,
        group_label = dplyr::coalesce(
          unname(facet_labels[group]),
          gsub("_", " ", group)
        ),
        in_closure = group %in% relevant_groups,
        method = "unpaired"
      )

    # For compatibility, create replicate_coefs_df from bootstrap
    replicate_coefs_df <- boot_coefs_df |>
      dplyr::rename(simulation = boot_id) |>
      dplyr::mutate(simulation = paste0("boot", simulation))

    ci_label <- paste0(
      "Point estimate \u00b1 95% bootstrap CI (",
      n_boot,
      " iterations, unpaired replicates)"
    )
  }

  # ======================================================================
  # ---- DIAGNOSTICS (always run on mean-delta dataset) ----
  # ======================================================================
  message("Generating regression diagnostics...")

  # Run regressions with fit objects for diagnostics
  diag_results <- run_group_regressions(
    delta_wide_mean,
    reg_groups,
    return_fits = TRUE
  )

  diagnostics <- list()

  # --- Diagnostic 1: Zero-inflation & variable ranges ---
  zero_inflation <- lapply(reg_groups, function(p) {
    res <- diag_results[[p]]
    if (is.null(res)) {
      return(NULL)
    }
    d <- res$data
    tibble::tibble(
      group = p,
      group_label = dplyr::coalesce(
        unname(facet_labels[p]),
        gsub("_", " ", p)
      ),
      n_cells = nrow(d),
      pct_ref_zero = round(100 * sum(d$delta_ref == 0) / nrow(d), 1),
      pct_other_zero = round(100 * sum(d$delta_other == 0) / nrow(d), 1),
      ref_min = min(d$delta_ref, na.rm = TRUE),
      ref_max = max(d$delta_ref, na.rm = TRUE),
      ref_sd = stats::sd(d$delta_ref, na.rm = TRUE),
      other_min = min(d$delta_other, na.rm = TRUE),
      other_max = max(d$delta_other, na.rm = TRUE),
      other_sd = stats::sd(d$delta_other, na.rm = TRUE)
    )
  }) |>
    dplyr::bind_rows()
  diagnostics$zero_inflation <- zero_inflation

  # --- Diagnostic 2: Predictor variance & quantiles ---
  variance_tbl <- lapply(reg_groups, function(p) {
    res <- diag_results[[p]]
    if (is.null(res)) {
      return(NULL)
    }
    d <- res$data
    tibble::tibble(
      group = p,
      group_label = dplyr::coalesce(
        unname(facet_labels[p]),
        gsub("_", " ", p)
      ),
      ref_var = stats::var(d$delta_ref, na.rm = TRUE),
      ref_pct_nonzero = round(
        100 * sum(d$delta_ref != 0) / nrow(d),
        1
      ),
      ref_q01 = stats::quantile(d$delta_ref, 0.01, na.rm = TRUE),
      ref_q25 = stats::quantile(d$delta_ref, 0.25, na.rm = TRUE),
      ref_q50 = stats::quantile(d$delta_ref, 0.50, na.rm = TRUE),
      ref_q75 = stats::quantile(d$delta_ref, 0.75, na.rm = TRUE),
      ref_q99 = stats::quantile(d$delta_ref, 0.99, na.rm = TRUE),
      other_var = stats::var(d$delta_other, na.rm = TRUE),
      other_pct_nonzero = round(
        100 * sum(d$delta_other != 0) / nrow(d),
        1
      )
    )
  }) |>
    dplyr::bind_rows()
  diagnostics$variance_tbl <- variance_tbl

  # --- Diagnostic 3: Cook's distance & sensitivity ---
  sensitivity_tbl <- lapply(reg_groups, function(p) {
    res <- diag_results[[p]]
    if (is.null(res)) {
      return(NULL)
    }
    fit <- res$fit
    d <- res$data
    cd <- stats::cooks.distance(fit)
    n <- nrow(d)
    threshold <- 4 / n
    top5_idx <- order(cd, decreasing = TRUE)[1:min(5, length(cd))]

    # Refit without top 5 influential cells
    d_trimmed <- d[-top5_idx, ]
    fit_trimmed <- if (nrow(d_trimmed) >= 5) {
      stats::lm(delta_other ~ delta_ref + dist_closure_km, data = d_trimmed)
    } else {
      NULL
    }

    tibble::tibble(
      group = p,
      group_label = dplyr::coalesce(
        unname(facet_labels[p]),
        gsub("_", " ", p)
      ),
      n_influential = sum(cd > threshold),
      pct_influential = round(100 * sum(cd > threshold) / n, 1),
      cooks_threshold = round(threshold, 6),
      top1_cooks = round(cd[top5_idx[1]], 5),
      top5_cooks = round(cd[top5_idx[min(5, length(top5_idx))]], 5),
      coef_full = stats::coef(fit)["delta_ref"],
      coef_trimmed = if (!is.null(fit_trimmed)) {
        stats::coef(fit_trimmed)["delta_ref"]
      } else {
        NA_real_
      },
      coef_pct_change = if (!is.null(fit_trimmed)) {
        round(
          100 *
            (stats::coef(fit_trimmed)["delta_ref"] -
              stats::coef(fit)["delta_ref"]) /
            abs(stats::coef(fit)["delta_ref"]),
          1
        )
      } else {
        NA_real_
      },
      sign_flipped = if (!is.null(fit_trimmed)) {
        sign(stats::coef(fit)["delta_ref"]) !=
          sign(stats::coef(fit_trimmed)["delta_ref"])
      } else {
        NA
      },
      r2_full = summary(fit)$r.squared,
      r2_trimmed = if (!is.null(fit_trimmed)) {
        summary(fit_trimmed)$r.squared
      } else {
        NA_real_
      },
      p_full = summary(fit)$coefficients["delta_ref", "Pr(>|t|)"],
      p_trimmed = if (!is.null(fit_trimmed)) {
        summary(fit_trimmed)$coefficients["delta_ref", "Pr(>|t|)"]
      } else {
        NA_real_
      }
    )
  }) |>
    dplyr::bind_rows()
  diagnostics$sensitivity_tbl <- sensitivity_tbl

  # --- Diagnostic 4: Scatterplots (delta_ref vs delta_other) ---
  scatter_plots <- lapply(reg_groups, function(p) {
    res <- diag_results[[p]]
    if (is.null(res)) {
      return(NULL)
    }
    d <- res$data
    fit <- res$fit
    p_label <- dplyr::coalesce(
      unname(facet_labels[p]),
      gsub("_", " ", p)
    )
    s <- summary(fit)

    ggplot2::ggplot(d, ggplot2::aes(x = delta_ref, y = delta_other)) +
      ggplot2::geom_point(alpha = 0.3, size = 1) +
      ggplot2::geom_smooth(
        method = "lm",
        se = TRUE,
        color = "red",
        linewidth = 0.7
      ) +
      ggplot2::geom_hline(
        yintercept = 0,
        linetype = "dashed",
        color = "grey50"
      ) +
      ggplot2::geom_vline(
        xintercept = 0,
        linetype = "dashed",
        color = "grey50"
      ) +
      ggplot2::labs(
        x = paste0("Normalized \u0394 ", ref_label, " effort"),
        y = paste0("Normalized \u0394 ", p_label, " effort"),
        title = paste0(ref_label, " vs ", p_label),
        subtitle = paste0(
          "R\u00b2 = ",
          round(s$r.squared, 4),
          "  |  \u03b2 = ",
          round(s$coefficients["delta_ref", "Estimate"], 6),
          "  |  p = ",
          format.pval(s$coefficients["delta_ref", "Pr(>|t|)"], digits = 3),
          "  |  n = ",
          nrow(d)
        )
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 8))
  })
  names(scatter_plots) <- reg_groups
  diagnostics$scatter_plots <- scatter_plots

  # --- Diagnostic 5: Residuals vs fitted ---
  resid_fitted_plots <- lapply(reg_groups, function(p) {
    res <- diag_results[[p]]
    if (is.null(res)) {
      return(NULL)
    }
    fit <- res$fit
    p_label <- dplyr::coalesce(
      unname(facet_labels[p]),
      gsub("_", " ", p)
    )

    diag_df <- tibble::tibble(
      fitted = stats::fitted(fit),
      residuals = stats::residuals(fit)
    )

    ggplot2::ggplot(diag_df, ggplot2::aes(x = fitted, y = residuals)) +
      ggplot2::geom_point(alpha = 0.3, size = 1) +
      ggplot2::geom_hline(
        yintercept = 0,
        linetype = "dashed",
        color = "red"
      ) +
      ggplot2::geom_smooth(
        method = "loess",
        se = TRUE,
        color = "blue",
        linewidth = 0.7
      ) +
      ggplot2::labs(
        x = "Fitted values",
        y = "Residuals",
        title = paste0("Residuals vs Fitted: ", p_label)
      ) +
      ggplot2::theme_minimal()
  })
  names(resid_fitted_plots) <- reg_groups
  diagnostics$resid_fitted_plots <- resid_fitted_plots

  # --- Diagnostic 6: Combined panels (scatter + resid side by side) ---
  diagnostic_panels <- lapply(reg_groups, function(p) {
    scatter <- scatter_plots[[p]]
    resid <- resid_fitted_plots[[p]]
    if (is.null(scatter) || is.null(resid)) {
      return(NULL)
    }
    cowplot::plot_grid(scatter, resid, ncol = 2, align = "h")
  })
  names(diagnostic_panels) <- reg_groups
  diagnostics$diagnostic_panels <- diagnostic_panels

  # --- Diagnostic 7: Print-friendly text summary ---
  diag_text <- paste0(
    "\n",
    "============================================================\n",
    " REGRESSION DIAGNOSTICS\n",
    " Reference group: ",
    ref_label,
    "\n",
    " Grouping: ",
    grouping_by,
    "\n",
    " Method: ",
    if (isTRUE(paired)) "paired" else "unpaired",
    "\n",
    " (diagnostics always computed on mean-delta dataset)\n",
    "============================================================\n\n"
  )

  for (p in reg_groups) {
    zi <- zero_inflation |> dplyr::filter(group == p)
    vr <- variance_tbl |> dplyr::filter(group == p)
    se <- sensitivity_tbl |> dplyr::filter(group == p)

    if (nrow(zi) == 0) {
      next
    }
    p_label <- zi$group_label[1]

    diag_text <- paste0(
      diag_text,
      "--- ",
      p_label,
      " ---\n",
      "  [DATA]\n",
      "    N cells (after |OR filter): ",
      zi$n_cells,
      "\n",
      "    % ref (\u0394 ",
      ref_label,
      ") == 0: ",
      zi$pct_ref_zero,
      "%\n",
      "    % other (\u0394 ",
      p_label,
      ") == 0: ",
      zi$pct_other_zero,
      "%\n"
    )

    if (nrow(vr) > 0) {
      diag_text <- paste0(
        diag_text,
        "  [PREDICTOR VARIANCE]\n",
        "    Ref nonzero cells: ",
        vr$ref_pct_nonzero,
        "%\n",
        "    Ref quantiles: Q1%=",
        signif(vr$ref_q01, 3),
        "  Q25%=",
        signif(vr$ref_q25, 3),
        "  Q50%=",
        signif(vr$ref_q50, 3),
        "  Q75%=",
        signif(vr$ref_q75, 3),
        "  Q99%=",
        signif(vr$ref_q99, 3),
        "\n",
        "    Ref range: [",
        signif(zi$ref_min, 3),
        ", ",
        signif(zi$ref_max, 3),
        "]",
        "  SD=",
        signif(zi$ref_sd, 3),
        "\n",
        "    Other nonzero cells: ",
        vr$other_pct_nonzero,
        "%\n",
        "    Other range: [",
        signif(zi$other_min, 3),
        ", ",
        signif(zi$other_max, 3),
        "]",
        "  SD=",
        signif(zi$other_sd, 3),
        "\n"
      )
    }

    if (nrow(se) > 0) {
      diag_text <- paste0(
        diag_text,
        "  [INFLUENTIAL CELLS]\n",
        "    Cook's D threshold (4/n): ",
        se$cooks_threshold,
        "\n",
        "    N above threshold: ",
        se$n_influential,
        " (",
        se$pct_influential,
        "%)\n",
        "    Top Cook's D: ",
        se$top1_cooks,
        "  |  5th: ",
        se$top5_cooks,
        "\n",
        "  [SENSITIVITY: drop top 5 influential]\n",
        "    Coef full:    ",
        signif(se$coef_full, 4),
        "  (R\u00b2=",
        round(se$r2_full, 4),
        ", p=",
        format.pval(se$p_full, digits = 3),
        ")\n",
        "    Coef trimmed: ",
        signif(se$coef_trimmed, 4),
        "  (R\u00b2=",
        round(se$r2_trimmed, 4),
        ", p=",
        format.pval(se$p_trimmed, digits = 3),
        ")\n",
        "    Change: ",
        se$coef_pct_change,
        "%",
        if (!is.na(se$sign_flipped) && se$sign_flipped) {
          "  ** SIGN FLIPPED **"
        } else {
          ""
        },
        "\n"
      )
    }

    diag_text <- paste0(diag_text, "\n")
  }

  diagnostics$diag_text <- diag_text
  message(diag_text)

  # ---- Free large intermediates before building plots ----
  rm(
    fe_simu,
    fe_simu_closure,
    fe_simu_baseline,
    fe_displace,
    fe_baseline_all,
    fe_baseline_for_total,
    difference_sf,
    diff_wide,
    diff_wide_sf,
    geom_lookup,
    geom_lookup_all,
    dist_lookup_all,
    norm_lookup,
    closure_areas,
    closure_areas_sf
  )

  # ---- Coefficient plot ----
  regression_coef_plot <- ggplot2::ggplot(
    regression_summary,
    ggplot2::aes(
      x = stats::reorder(group_label, mean_estimate),
      y = mean_estimate,
      ymin = q025,
      ymax = q975,
      color = in_closure
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_pointrange(size = 0.5) +
    ggplot2::scale_color_manual(
      values = c("TRUE" = "black", "FALSE" = "steelblue"),
      labels = c("TRUE" = "In closure area", "FALSE" = "Outside closure area"),
      name = NULL
    ) +
    ggplot2::labs(
      x = NULL,
      y = paste0("Coefficient on normalized \u0394 ", ref_label, " effort"),
      title = paste0("Spatial crowding from ", ref_label, " displacement"),
      subtitle = paste0(
        ci_label,
        "\n(normalized by total group effort, controlling for distance)"
      )
    ) +
    ggplot2::coord_flip() +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom"
    )

  return(list(
    regression_summary = regression_summary,
    regression_coef_plot = regression_coef_plot,
    replicate_coefs_df = replicate_coefs_df,
    lease_contribution_tbl = lease_contribution_tbl,
    diagnostics = diagnostics
  ))
}


generate_effort_by_which_lease_maps <- function(
  leaseblock_vmslike_fe_by_which_lease_closure,
  leaseblock_vmslike_fe_by_which_lease_baseline,
  closure_areas_file,
  mask_3rule,
  rule_3 = TRUE,
  break_type = "quantile"
) {
  fe_displace <- do.call(
    rbind,
    c(
      leaseblock_vmslike_fe_by_which_lease_closure,
      leaseblock_vmslike_fe_by_which_lease_baseline
    ) %>%
      .[names(.) != "vms_cumtime_leaseblock_metier_full_simu"]
  )

  groups <- c("Humboldt", "Morro Bay", "None")

  # Compute difference (closure - baseline) per which_lease group
  compute_difference_sf <- function(group_name, fe_displace) {
    scenario_sf <- fe_displace |>
      dplyr::filter(which_lease == group_name, scenario == "closure")
    baseline_sf <- fe_displace |>
      dplyr::filter(which_lease == group_name, scenario == "baseline")

    comparison_left <- sf::st_join(
      scenario_sf,
      baseline_sf,
      suffix = c("_closure", "_baseline"),
      join = sf::st_equals
    )
    comparison_right <- sf::st_join(
      baseline_sf,
      scenario_sf,
      suffix = c("_baseline", "_closure"),
      join = sf::st_equals
    )
    comparison <- dplyr::bind_rows(comparison_left, comparison_right) |>
      dplyr::distinct() |>
      dplyr::mutate(
        tdiff_h_closure = tidyr::replace_na(tdiff_h_closure, 0),
        tdiff_h_baseline = tidyr::replace_na(tdiff_h_baseline, 0),
        fe_cumT_diff = tdiff_h_closure - tdiff_h_baseline
      )

    comparison |>
      dplyr::transmute(
        which_lease = group_name,
        Index = dplyr::coalesce(Index_closure, Index_baseline),
        geometry = geometry,
        tdiff_h = fe_cumT_diff,
        n_ship = NA_real_,
        scenario = "difference"
      )
  }

  difference_sf_list <- lapply(
    groups,
    compute_difference_sf,
    fe_displace = fe_displace
  )
  difference_sf <- dplyr::bind_rows(difference_sf_list)

  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_union()

  custom_palette <- c(
    "#d9d9d9",
    "#b2e2e2",
    "#66c2a4",
    "#fecc5c",
    "#fd8d3c",
    "#f03b20",
    "#bd0026"
  )

  states <- ggplot2::map_data("state", region = "california")

  breaks <- classInt::classIntervals(
    fe_displace |> dplyr::filter(which_lease == "all") |> dplyr::pull(tdiff_h),
    n = length(custom_palette) - 1,
    style = break_type
  )$brks

  rounded_breaks <- round(breaks, 0)
  decimal_places <- 0
  while (length(unique(rounded_breaks)) < length(breaks)) {
    decimal_places <- decimal_places + 1
    rounded_breaks <- round(breaks, decimal_places)
  }

  labels <- paste(head(rounded_breaks, -1), tail(rounded_breaks, -1), sep = "-")

  fe_displace$fe_cat <- cut(
    fe_displace$tdiff_h,
    breaks = breaks,
    include.lowest = TRUE,
    labels = labels
  )

  states_bbox <- sf::st_bbox(sf::st_as_sf(
    states,
    coords = c("long", "lat"),
    crs = 4326
  ))

  facet_labels <- c(
    "baseline" = "BAU",
    "closure" = "OSW",
    "difference" = "Difference",
    "Humboldt" = "Humboldt",
    "Morro Bay" = "Morro Bay",
    "None" = "None"
  )

  if (isTRUE(rule_3)) {
    mask_3rule_geom <- mask_3rule |> dplyr::pull(geometry)
    fe_displace <- fe_displace |> dplyr::filter(geometry %in% mask_3rule_geom)
    difference_sf <- difference_sf |>
      dplyr::filter(geometry %in% mask_3rule_geom)
  }

  # ---- Per-group maps (BAU / OSW / Difference) ----
  group_plots <- list()

  for (group_name in groups) {
    fe_diff_fake <- difference_sf |>
      dplyr::filter(which_lease == group_name) |>
      dplyr::mutate(
        scenario = "difference",
        fe_diff = tdiff_h,
        which_lease = as.character(which_lease)
      ) |>
      dplyr::select(Index, geometry, fe_diff, which_lease, scenario)

    q <- stats::quantile(
      fe_diff_fake$fe_diff,
      probs = c(0.01, 0.99),
      na.rm = TRUE
    )

    fe_diff_fake_q <- fe_diff_fake |>
      dplyr::mutate(
        fe_diff = dplyr::if_else(fe_diff < q[[1]], q[[1]], fe_diff),
        fe_diff = dplyr::if_else(fe_diff > q[[2]], q[[2]], fe_diff)
      )

    fe_main_subset <- fe_displace |>
      dplyr::filter(which_lease == group_name) |>
      dplyr::select(Index, geometry, fe_cat, which_lease, scenario)

    fe_augmented <- dplyr::bind_rows(fe_main_subset, fe_diff_fake_q)

    plot_obj <- ggplot2::ggplot(fe_augmented) +
      ggplot2::geom_polygon(
        data = states,
        ggplot2::aes(x = long, y = lat, group = group),
        fill = NA,
        color = "black",
        linewidth = 0.1
      ) +
      ggplot2::geom_sf(
        data = ~ subset(.x, scenario != "difference"),
        ggplot2::aes(fill = fe_cat),
        color = NA
      ) +
      ggplot2::scale_fill_manual(
        values = custom_palette,
        name = "Fishing effort (h)",
        na.translate = FALSE
      ) +
      ggnewscale::new_scale_fill() +
      ggplot2::geom_sf(
        data = ~ subset(.x, scenario == "difference"),
        ggplot2::aes(fill = fe_diff),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = closure_areas_sf,
        ggplot2::aes(geometry = geometry),
        fill = "white",
        color = "blue",
        alpha = 0.1
      ) +
      ggplot2::scale_fill_gradient2(
        low = "black",
        mid = "white",
        high = "red",
        midpoint = 0,
        name = "\u0394 Effort (h)\nOSW - BAU",
        limits = c(q[[1]], q[[2]]),
        breaks = c(
          q[[1]],
          round(q[[1]] / 2 / 5) * 5,
          0,
          round(q[[2]] / 2 / 5) * 5,
          q[[2]]
        ),
        labels = c(
          "Q1",
          paste(round(q[[1]] / 2 / 5) * 5),
          0,
          paste(round(q[[2]] / 2 / 5) * 5),
          "Q99"
        ),
        na.value = "transparent",
        guide = ggplot2::guide_colourbar(
          label.theme = ggplot2::element_text(
            angle = 45,
            size = 8,
            margin = ggplot2::margin(t = 9)
          ),
          title.theme = ggplot2::element_text(
            size = 9,
            margin = ggplot2::margin(b = 20, r = 5)
          )
        )
      ) +
      ggplot2::facet_wrap(
        ~scenario,
        labeller = ggplot2::as_labeller(facet_labels)
      ) +
      ggplot2::coord_sf(
        xlim = c(states_bbox["xmin"] - 1, states_bbox["xmax"] - 3),
        ylim = c(states_bbox["ymin"] - 0.1, states_bbox["ymax"])
      ) +
      ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
      ggplot2::labs(title = facet_labels[[group_name]]) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(size = 12, face = "bold"),
        strip.text = ggplot2::element_text(hjust = 0, vjust = 3),
        panel.spacing = grid::unit(-3, "lines"),
        legend.title = ggplot2::element_text(size = 9),
        legend.text = ggplot2::element_text(size = 8),
        legend.key.size = grid::unit(0.5, "cm"),
        legend.spacing.y = grid::unit(0.1, "cm"),
        legend.position = "top",
        legend.background = ggplot2::element_rect(
          fill = scales::alpha("white", 0.6),
          color = NA
        ),
        legend.box = "horizontal",
        plot.caption.position = "panel"
      )

    fe_diff_fake$plot_title <- "Full distribution of \u0394 effort (h)"
    diff_distribution <- fe_diff_fake |>
      ggplot2::ggplot(ggplot2::aes(x = "", y = fe_diff)) +
      ggplot2::geom_violin(
        fill = "gray80",
        color = "black",
        linewidth = 0.1
      ) +
      ggplot2::geom_segment(
        data = data.frame(y = q),
        ggplot2::aes(x = 0.8, xend = 1.2, y = y, yend = y),
        color = "red",
        linewidth = 0.3
      ) +
      ggplot2::annotate(
        "text",
        x = 1.25,
        y = q[1],
        label = "Q1",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      ggplot2::annotate(
        "text",
        x = 1.25,
        y = q[2],
        label = "Q99",
        hjust = 0,
        vjust = 4,
        size = 2.5,
        color = "red"
      ) +
      ggplot2::facet_grid(. ~ plot_title) +
      ggplot2::coord_flip() +
      ggplot2::labs(y = "", x = NULL) +
      ggplot2::theme_bw(base_size = 8) +
      ggplot2::theme(
        axis.text.y = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        axis.title = ggplot2::element_blank(),
        panel.grid = ggplot2::element_blank(),
        plot.background = ggplot2::element_rect(fill = "white", color = NA),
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
          size = 7.5
        )
      )

    group_plots[[group_name]] <- cowplot::ggdraw(plot_obj) +
      cowplot::draw_plot(
        diff_distribution,
        x = 0.73,
        y = 0.55,
        width = 0.25,
        height = 0.15
      )
  }

  # ---- Shared data structures ----
  geom_lookup <- difference_sf |>
    dplyr::group_by(Index) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(Index, geometry)

  diff_wide <- difference_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(Index, which_lease, tdiff_h) |>
    tidyr::pivot_wider(
      names_from = which_lease,
      values_from = tdiff_h,
      values_fill = 0
    )

  diff_wide_sf <- dplyr::left_join(diff_wide, geom_lookup, by = "Index") |>
    sf::st_as_sf(sf_column_name = "geometry")

  # ---- Distance from cell centroids to closure boundary ----
  diff_wide_sf$dist_closure_km <- as.numeric(
    sf::st_distance(
      sf::st_centroid(sf::st_transform(diff_wide_sf, 3310)),
      sf::st_transform(closure_areas_sf, 3310)
    )
  ) /
    1000

  # ---- "None" relative contribution map ----
  fe_nongeo <- fe_displace |> sf::st_drop_geometry()
  total_by_cell <- fe_nongeo |>
    dplyr::filter(which_lease == "all") |>
    dplyr::select(Index, scenario, total_h = tdiff_h)

  none_share_sf <- fe_nongeo |>
    dplyr::filter(which_lease == "None") |>
    dplyr::select(Index, scenario, tdiff_h) |>
    dplyr::left_join(total_by_cell, by = c("Index", "scenario")) |>
    dplyr::mutate(share = dplyr::if_else(total_h > 0, tdiff_h / total_h, 0)) |>
    tidyr::pivot_wider(
      id_cols = Index,
      names_from = scenario,
      values_from = share,
      values_fill = 0
    ) |>
    dplyr::mutate(delta_share = closure - baseline) |>
    dplyr::left_join(geom_lookup, by = "Index") |>
    sf::st_as_sf(sf_column_name = "geometry")

  q_share <- stats::quantile(
    none_share_sf$delta_share,
    c(0.01, 0.99),
    na.rm = TRUE
  )
  none_share_sf <- none_share_sf |>
    dplyr::mutate(
      delta_share = dplyr::if_else(
        delta_share < q_share[1],
        q_share[1],
        delta_share
      ),
      delta_share = dplyr::if_else(
        delta_share > q_share[2],
        q_share[2],
        delta_share
      )
    )

  none_share_map <- ggplot2::ggplot(none_share_sf) +
    ggplot2::geom_polygon(
      data = states,
      ggplot2::aes(x = long, y = lat, group = group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(ggplot2::aes(fill = delta_share), color = NA) +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      ggplot2::aes(geometry = geometry),
      fill = "white",
      color = "blue",
      alpha = 0.1
    ) +
    ggplot2::scale_fill_gradient2(
      low = "#4575b4",
      mid = "white",
      high = "#d73027",
      midpoint = 0,
      name = "\u0394 None share\n(OSW \u2212 BAU)",
      na.value = "transparent"
    ) +
    ggplot2::coord_sf(
      xlim = c(states_bbox["xmin"] - 1, states_bbox["xmax"] - 3),
      ylim = c(states_bbox["ymin"] - 0.1, states_bbox["ymax"])
    ) +
    ggplot2::scale_x_continuous(breaks = c(-120, -123)) +
    ggplot2::labs(
      title = "\"None\" relative contribution to fishing effort (OSW \u2212 BAU)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.key.size = grid::unit(0.5, "cm"),
      legend.position = "right"
    )

  # ---- Regression: effect of "None" displacement on lease groups ----
  reg_base <- sf::st_drop_geometry(diff_wide_sf)
  reg_groups <- setdiff(groups, "None")

  regression_results <- lapply(reg_groups, function(g) {
    d <- reg_base |>
      dplyr::select(
        delta_other = dplyr::all_of(g),
        delta_none = None,
        dist_closure_km
      ) |>
      dplyr::filter(delta_other != 0 | delta_none != 0)
    if (nrow(d) < 5) {
      return(NULL)
    }
    fit <- stats::lm(delta_other ~ delta_none + dist_closure_km, data = d)
    s <- summary(fit)
    as.data.frame(s$coefficients) |>
      tibble::rownames_to_column("term") |>
      dplyr::rename(
        estimate = Estimate,
        se = `Std. Error`,
        t_value = `t value`,
        p_value = `Pr(>|t|)`
      ) |>
      dplyr::mutate(group = g, r2 = s$r.squared)
  })
  names(regression_results) <- reg_groups

  coef_global <- dplyr::bind_rows(regression_results) |>
    dplyr::filter(term == "delta_none") |>
    dplyr::mutate(
      group_label = group,
      ci_lo = estimate - 1.96 * se,
      ci_hi = estimate + 1.96 * se
    )

  regression_coef_plot <- ggplot2::ggplot(
    coef_global,
    ggplot2::aes(x = group_label, y = estimate, ymin = ci_lo, ymax = ci_hi)
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_pointrange(size = 0.5) +
    ggplot2::labs(
      x = NULL,
      y = "Coefficient on \u0394 None effort",
      title = "Effect of \"None\" displacement on lease groups\n(controlling for distance to closure)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  return(list(
    group_plots = group_plots,
    none_share_map = none_share_map,
    regression_results = regression_results,
    regression_coef_plot = regression_coef_plot
  ))
}


generate_scenario_diff_maps <- function(
  vmslike_scenario_closure_sf,
  vmslike_scenario_baseline_sf,
  closure_areas_file,
  mask_3rule,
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
      dplyr::mutate(scenario = scenario_label)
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
  mid_neg <- round(q[[1]] / 2 / 5) * 5
  mid_pos <- round(q[[2]] / 2 / 5) * 5

  shared_scale <- ggplot2::scale_fill_gradient2(
    low = "black",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Δ Effort (h) OSW - BAU",
    trans = "identity",
    breaks = c(q[[1]], mid_neg, 0, mid_pos, q[[2]]),
    labels = c("Q1", as.character(mid_neg), "0", as.character(mid_pos), "Q99"),
    limits = c(q[[1]], q[[2]]),
    na.value = "transparent",
    guide = ggplot2::guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      label.position = "bottom",
      barwidth = grid::unit(12, "lines"),
      barheight = grid::unit(0.8, "lines")
    )
  )

  # -----------------------
  # 6) FULL AREA plot like your original (with distribution inset)
  # -----------------------
  fe_diff_fake <- diff_sf_q |>
    dplyr::transmute(Index, geometry, fe_diff = .data$fe_diff)

  fe_map_full <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = states,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = fe_diff_fake,
      ggplot2::aes(fill = .data$fe_diff),
      color = NA
    ) +
    ggplot2::geom_sf(
      data = closure_areas_sf,
      fill = "white",
      color = "blue",
      alpha = 0.1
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
      hjust = 0,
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
    ggplot2::facet_grid(. ~ "Full distribution of Δ effort (h)") +
    ggplot2::coord_flip() +
    ggplot2::labs(y = "", x = NULL) +
    ggplot2::theme_bw(base_size = 8) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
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
        size = 7.5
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
  base_zoom_map <- function(title_txt, lease_geom, bb) {
    ggplot2::ggplot() +
      ggplot2::geom_polygon(
        data = states,
        ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
        fill = NA,
        color = "black",
        linewidth = 0.15
      ) +
      ggplot2::geom_sf(
        data = fe_diff_fake,
        ggplot2::aes(fill = .data$fe_diff),
        color = NA
      ) +
      ggplot2::geom_sf(
        data = lease_geom,
        fill = NA,
        color = "blue",
        linewidth = 0.5
      ) +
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
        plot.title = ggplot2::element_text(size = 12),
        plot.margin = ggplot2::margin(1, 0, 0, 0),
        legend.position = "bottom",
        legend.justification = "center",
        legend.box.just = "center"
      )
  }

  p_h <- base_zoom_map("Humboldt", lease_humboldt, bb_h)
  p_m <- base_zoom_map("Morro Bay", lease_morro, bb_m)

  p_leg <- p_h +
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
    ggplot2::theme(plot.margin = ggplot2::margin(t = 25, r = 0, b = 6, l = 0))

  combined <- cowplot::plot_grid(
    maps_row,
    shared_legend_spaced,
    ncol = 1,
    rel_heights = c(1, 0.18)
  )

  humboldt_only <- cowplot::plot_grid(
    p_h_noleg,
    shared_legend_spaced,
    ncol = 1,
    rel_heights = c(1, 0.18)
  )

  return(list(
    detail_spatial_diff_figure = combined,
    humboldt_spatial_diff_figure = humboldt_only,
    full_spatial_diff_figure = full_area_plot
  ))
}

## Combine spatial diff with gradient plots ----

generate_detail_spatial_diff_with_gradient <- function(
  scenario_diff_maps,
  gradient_fe_plots
) {
  left_col <- scenario_diff_maps$detail_spatial_diff_figure

  response_legend <- cowplot::get_legend(
    gradient_fe_plots$response_humboldt +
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

  p_humboldt <- gradient_fe_plots$response_humboldt +
    ggplot2::theme(axis.title.y = ggplot2::element_blank())
  p_morrobay <- gradient_fe_plots$response_morrobay +
    ggplot2::theme(axis.title.y = ggplot2::element_blank())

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
    labels = c("a)", "b)"),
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

  base_humboldt <- gradient_fe_plots$response_humboldt +
    ggplot2::theme(axis.title.y = ggplot2::element_blank())

  scenario_colours <- c(
    "no-closure-diffusion" = "black",
    "movement" = "red"
  )

  if (!is.null(ref_df)) {
    ncd_df <- gradient_fe_plots$response_humboldt$data |>
      dplyr::arrange(distance) |>
      dplyr::mutate(
        .ncd_y = exp(.diff) / exp(.baseline),
        .scenario = "no-closure-diffusion"
      )
    ref_df <- ref_df |>
      dplyr::mutate(.scenario = "movement")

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
        breaks = c("no-closure-diffusion", "movement"),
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
    ggplot2::theme(plot.margin = ggplot2::margin(t = 15, r = 5, b = 5, l = 5))

  right_col <- cowplot::plot_grid(
    right_plots,
    response_legend,
    ncol = 1,
    rel_heights = c(1, 0.12)
  )

  cowplot::plot_grid(
    left_col_padded,
    right_col,
    labels = c("a)", "b)"),
    label_size = 12,
    label_x = 0,
    label_y = 1,
    hjust = -0.1,
    vjust = 1.2,
    ncol = 2,
    rel_widths = c(0.55, 0.45)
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


generate_scenario_summary_table_old <- function(
  loglike_scenarios_outputs
) {
  loglike <- loglike_scenarios_outputs

  loglike_list <- lapply(names(loglike), function(scenario) {
    # Get the main path for this scenario
    loglike_scenario <- loglike[[scenario]]

    # Get explicit catch variable names
    cols <- names(loglike_scenario)
    disc_suffixes <- str_remove(str_subset(cols, "^disc\\."), "^disc\\.")
    pop_explicit_variables <- paste0("pop.", disc_suffixes)

    sim_trips <- loglike_scenario |>
      mutate(
        total_catch = rowSums(across(starts_with("pop")), na.rm = TRUE),
        total_explicit_catch = rowSums(
          across(pop_explicit_variables),
          na.rm = TRUE
        ),
        revenue_per_fuel_unit = rev_from_av_prices / fuelcost
      ) |>
      group_by(VE_REF, simulation) |>
      summarise(
        total_timeatsea = sum(timeatsea, na.rm = TRUE),
        steamtime = sum(cumsteaming),
        fishingtime = total_timeatsea - steamtime,
        total_catch = sum(total_catch, na.rm = TRUE) / 1000,
        total_explicit_catch = sum(total_explicit_catch, na.rm = TRUE) / 1000,
        numTrips = last(numTrips |> na.omit()),
        traveled_dist = sum(traveled_dist, na.rm = TRUE),
        mean_trip_duration = mean(timeatsea, na.rm = TRUE),
        total_fuel_consumption = sum(fuelcons, na.rm = TRUE),
        total_fuel_cost = sum(fuelcost, na.rm = TRUE),
        total_revenue = sum(rev_from_av_prices, na.rm = TRUE),
        total_explicit_revenue = sum(rev_explicit_from_av_prices, na.rm = TRUE),
        vpuf = mean(vpuf, na.rm = TRUE),
        net_profit = last(NetProfit),
        gva = last(GVA)
      ) |>
      ungroup() |>
      group_by(simulation) |>
      summarise(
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
        gva = sum(gva, na.rm = TRUE)
      ) |>
      ungroup() |>
      mutate(
        scenario = ifelse(scenario == "diffusePopN", "closure", scenario),
      )
  })

  df <- bind_rows(loglike_list)

  df_long <- df |>
    pivot_longer(
      cols = c(-simulation, -scenario),
      names_to = "metric",
      values_to = "value"
    )

  # Note that, unpaired two-samples t-test can be used only under certain conditions:
  # - when the two groups of samples (A and B), being compared, are normally distributed. This can be checked using Shapiro-Wilk test.
  # - and when the variances of the two groups are equal. This can be checked using F-test.

  # Check for normality
  # It seems that there is normality
  shapiro_results <- df_long |>
    group_by(metric, scenario) |>
    group_modify(
      ~ tidy(shapiro.test(.x$value))
    ) |>
    ungroup() |>
    mutate(normal = p.value > 0.05) |>
    filter(normal == FALSE)

  # Check for equal variances
  # It seems that variances are equal
  ftest_results <- df_long |>
    group_by(metric) |>
    group_modify(
      ~ tidy(stats::var.test(value ~ scenario, data = .x))
    ) |>
    ungroup() |>
    mutate(equal_variance = p.value > 0.05) |>
    dplyr::select(metric, p.value, equal_variance, method) |>
    filter(equal_variance == FALSE)

  ttest_results <- df_long |>
    group_by(metric) |>
    group_modify(
      ~ tidy(
        stats::t.test(
          value ~ scenario,
          data = .x,
          var.equal = TRUE,
          conf.level = 0.95
        )
      )
    ) |>
    ungroup()

  summary_results <- df_long |>
    group_by(metric, scenario) |>
    summarise(mean = mean(value), .groups = "drop") |>
    pivot_wider(names_from = scenario, values_from = mean) |>
    left_join(
      ttest_results |>
        dplyr::select(metric, p.value, estimate, conf.low, conf.high),
      by = "metric"
    ) |>
    mutate(
      # % difference of closure vs. baseline
      percent_diff = 100 * (closure - baseline) / baseline,

      # 95% CI half-width (symmetric around estimate)
      percent_diff_halfwidth = 100 * (conf.high - conf.low) / 2 / baseline,

      # Format: "+x.y ± z.w"
      percent_diff_pm = sprintf(
        "%+0.2f±%0.1f",
        percent_diff,
        percent_diff_halfwidth
      ),

      # Add % sign
      percent_diff_pm = paste0(percent_diff_pm, "%"),

      # Add significance flag
      significant = if_else(p.value < 0.1, "Yes", "No"),
      p.value = round(p.value, 2)
    ) |>
    mutate(
      significance_marker = case_when(
        p.value <= 0.001 ~ "***",
        p.value <= 0.01 ~ "**",
        p.value <= 0.05 ~ "*",
        p.value <= 0.1 ~ "†",
        TRUE ~ ""
      ),
      percent_diff_pm = paste0(percent_diff_pm, significance_marker)
    ) |>
    dplyr::select(
      metric,
      baseline,
      closure,
      percent_diff_pm,
      p.value,
      significant
    )

  # Compute mean and standard deviation per metric-scenario
  summary_stats <- df_long |>
    group_by(metric, scenario) |>
    summarise(
      mean = mean(value, na.rm = TRUE),
      sd = sd(value, na.rm = TRUE),
      n = sum(!is.na(value)),
      df = n - 1,
      t_crit = qt(0.975, df), # 95% confidence interval
      ci_halfwidth = t_crit * sd / sqrt(n),
      .groups = "drop"
    ) |>
    mutate(
      digits = case_when(
        metric %in%
          c(
            "vpuf",
            "revenue_per_fuel_unit",
            "revenue_per_fuel_unit_alternative",
            "mean_trip_duration"
          ) ~
          2L,
        TRUE ~ 0L
      ),
      mean_str = mapply(
        formatC,
        mean,
        format = "f",
        big.mark = ",",
        digits = 0
      ),
      ci_str = mapply(
        formatC,
        ci_halfwidth,
        format = "f",
        big.mark = ",",
        digits = digits
      ),
      mean_ci = paste0(mean_str, " ± ", ci_str)
    ) |>
    dplyr::select(metric, scenario, mean_ci) |>
    pivot_wider(
      names_from = scenario,
      values_from = mean_ci,
      names_prefix = "mean_"
    )

  summary_results <- summary_results |>
    left_join(summary_stats, by = "metric") |>
    dplyr::select(
      metric,
      mean_baseline,
      mean_closure,
      percent_diff_pm,
      p.value,
      significant
    )

  metric_labels <- c(
    "gva" = "GVA (USD)",
    "net_profit" = "Net Profit (USD)",
    "mean_trip_duration" = "Mean Trip Duration (h)",
    "numTrips" = "Number of Trips",
    "steaming_effort" = "Steaming Effort (h)",
    "total_timeatsea" = "Total Time at Sea (h)",
    "total_catch" = "Total Catch (mt)",
    "total_explicit_catch" = "Total Catch from DTS (mt)",
    "non_dts_catch" = "Total Catch from non-DTS (mt)",
    "total_fishing_effort" = "Fishing Effort (h)",
    "total_fuel_consumption" = "Fuel Consumption (l)",
    "total_revenue" = "Total Revenue (USD)",
    "total_explicit_revenue" = "Total Revenue from DTS (USD)",
    "non_dts_revenue" = "Total Revenue from non-DTS (USD)",
    "traveled_dist" = "Distance Traveled (km)",
    "vpuf" = "VPUF ($/l)"
  )

  custom_order <- c(
    "Fishing Effort (h)",
    "Steaming Effort (h)",
    "Total Time at Sea (h)",
    "Distance Traveled (km)",
    "Number of Trips",
    "Mean Trip Duration (h)",
    "Fuel Consumption (l)",
    "Total Catch (mt)",
    "Total Catch from DTS (mt)",
    "Total Catch from non-DTS (mt)",
    "Total Revenue (USD)",
    "Total Revenue from DTS (USD)",
    "Total Revenue from non-DTS (USD)",
    "VPUF ($/l)",
    "GVA (USD)",
    "Net Profit (USD)"
  )

  # Apply labels
  summary_results <- summary_results |>
    mutate(
      metric = metric_labels[metric],
      metric = factor(metric, levels = custom_order)
    ) |>
    arrange(metric)

  return(summary_results)
}

generate_scenario_summary_table <- function(
  loglike_scenarios_outputs,
  paired = TRUE,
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
        method = "unpaired two-sample t-test"
      ))
    }

    ttest_result <- stats::t.test(
      x_closure,
      x_baseline,
      var.equal = TRUE,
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
      method = "unpaired two-sample t-test"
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

  df_long <- df |>
    tidyr::pivot_longer(
      cols = c(-simulation, -scenario),
      names_to = "metric",
      values_to = "value"
    )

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
    "gva" = "GVA (USD)",
    "net_profit" = "Net Profit (USD)",
    "mean_trip_duration" = "Mean Trip Duration (h)",
    "numTrips" = "Number of Trips",
    "steaming_effort" = "Steaming Effort (h)",
    "total_timeatsea" = "Total Time at Sea (h)",
    "total_catch" = "Total Catch (mt)",
    "total_explicit_catch" = "Total Catch from DTS (mt)",
    "non_dts_catch" = "Total Catch from non-DTS (mt)",
    "total_fishing_effort" = "Fishing Effort (h)",
    "total_fuel_consumption" = "Fuel Consumption (l)",
    "total_revenue" = "Total Revenue (USD)",
    "total_explicit_revenue" = "Total Revenue from DTS (USD)",
    "non_dts_revenue" = "Total Revenue from non-DTS (USD)",
    "traveled_dist" = "Distance Traveled (km)",
    "vpuf" = "VPUF ($/l)"
  )

  custom_order <- c(
    "Fishing Effort (h)",
    "Steaming Effort (h)",
    "Total Time at Sea (h)",
    "Distance Traveled (km)",
    "Number of Trips",
    "Mean Trip Duration (h)",
    "Fuel Consumption (l)",
    "Total Catch (mt)",
    "Total Catch from DTS (mt)",
    "Total Catch from non-DTS (mt)",
    "Total Revenue (USD)",
    "Total Revenue from DTS (USD)",
    "Total Revenue from non-DTS (USD)",
    "VPUF ($/l)",
    "GVA (USD)",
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
  paired = TRUE,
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
        method = "unpaired two-sample t-test"
      ))
    }
    ttest_result <- stats::t.test(
      x_closure,
      x_baseline,
      var.equal = TRUE,
      conf.level = conf_level
    )
    tibble::tibble(
      n = n_b + n_c,
      estimate = as.numeric(
        ttest_result$estimate[1] - ttest_result$estimate[2]
      ),
      p.value = ttest_result$p.value,
      method = "unpaired two-sample t-test"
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

  df_long <- df |>
    tidyr::pivot_longer(
      cols = -c(simulation, scenario, !!rlang::sym(grouping_by)),
      names_to = "metric",
      values_to = "value"
    )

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
    "total_explicit_catch" = "Total catch from DTS (%)",
    "non_dts_catch" = "Total catch from non-DTS (%)",
    "total_fishing_effort" = "Fishing effort (%)",
    # "total_fuel_consumption" = "Fuel consumption (%)",
    "total_revenue" = "Total revenue (%)",
    "total_explicit_revenue" = "Total revenue from DTS (%)",
    "non_dts_revenue" = "Total revenue from non-DTS (%)",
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
    "Total catch from DTS (%)",
    "Total revenue from DTS (%)",
    "Total catch from non-DTS (%)",
    "Total revenue from non-DTS (%)",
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
  paired = TRUE,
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
        method = "unpaired two-sample t-test"
      ))
    }
    ttest_result <- stats::t.test(
      x_closure,
      x_baseline,
      var.equal = TRUE,
      conf.level = conf_level
    )
    tibble::tibble(
      n = n_b + n_c,
      estimate = as.numeric(
        ttest_result$estimate[1] - ttest_result$estimate[2]
      ),
      p.value = ttest_result$p.value,
      method = "unpaired two-sample t-test"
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

  df_long <- df |>
    tidyr::pivot_longer(
      cols = -c(simulation, scenario, !!rlang::sym(grouping_by)),
      names_to = "metric",
      values_to = "value"
    )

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
    "total_explicit_catch" = "Total catch from DTS (mt)",
    "non_dts_catch" = "Total catch from non-DTS (mt)",
    "total_fishing_effort" = "Fishing effort (h)",
    # "total_fuel_consumption" = "Fuel consumption (l)",
    "total_revenue" = "Total revenue (USD)",
    "total_explicit_revenue" = "Total revenue from DTS (USD)",
    "non_dts_revenue" = "Total revenue from non-DTS (USD)",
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
    "Total catch from DTS (mt)",
    "Total catch from non-DTS (mt)",
    "Total revenue (USD)",
    "Total revenue from DTS (USD)",
    "Total revenue from non-DTS (USD)",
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
    "total_explicit_catch" = "Total catch from DTS (%)",
    "non_dts_catch" = "Total catch from non-DTS (%)",
    "total_fishing_effort" = "Fishing effort (%)",
    # "total_fuel_consumption" = "Fuel consumption (%)",
    "total_revenue" = "Total revenue (%)",
    "total_explicit_revenue" = "Total revenue from DTS (%)",
    "non_dts_revenue" = "Total revenue from non-DTS (%)",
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
    "Total catch from DTS (%)",
    "Total revenue from DTS (%)",
    "Total catch from non-DTS (%)",
    "Total revenue from non-DTS (%)",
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
  #     - Mean diamond uses ACTUAL percent_change (not clipped)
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

  # Pre-compute the TRUE mean of percent_change (not clipped) for each group
  # This is: mean( (C_i - B_i) / |B_i| )
  # Include significance for coloring the mean point
  mean_df <- pct_change_sims |>
    dplyr::group_by(metric, !!rlang::sym(grouping_by)) |>
    dplyr::summarise(
      mean_pct = mean(.data$percent_change, na.rm = TRUE),
      significant = dplyr::first(.data$significant),
      .groups = "drop"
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
    "* Significant differences\n\u00b9 Closest port to Humboldt area\n\u00b2 Closest port to Morro Bay area"
  } else {
    "* Significant differences"
  }

  box_legend_guide <- if (grouping_by == "harbour") {
    ggplot2::guide_legend(title.position = "right", ncol = 1)
  } else {
    ggplot2::guide_legend(nrow = 1)
  }

  n_x <- length(unique(pct_change_sims[[grouping_by]]))
  n_facets <- length(unique(pct_change_sims$metric))

  diff_plot <- ggplot2::ggplot(
    pct_change_sims,
    ggplot2::aes(
      x = !!rlang::sym(grouping_by),
      y = .data$percent_change_plot
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.2) +
    ggplot2::geom_boxplot(
      fill = "grey88",
      width = 0.7,
      outlier.shape = NA,
      linewidth = 0.25
    ) +
    # Mean of percent changes - small circle
    ggplot2::geom_point(
      data = mean_df,
      ggplot2::aes(
        x = !!rlang::sym(grouping_by),
        y = .data$mean_pct
      ),
      inherit.aes = FALSE,
      size = 1.5,
      shape = 19,
      color = "grey60"
    ) +
    # Percent change of means - colored diamond (defines direction)
    ggplot2::geom_point(
      data = pct_of_means_df,
      ggplot2::aes(
        x = !!rlang::sym(grouping_by),
        y = .data$pct_of_means,
        fill = .data$direction
      ),
      inherit.aes = FALSE,
      size = 2,
      shape = 23
    ) +
    # Significance asterisk at top of panel
    ggplot2::geom_text(
      data = sig_box_annotations,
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
      expand = ggplot2::expansion(mult = c(0.1, 0.15))
    ) +
    ggplot2::scale_x_discrete(labels = box_x_labels) +
    ggplot2::scale_fill_manual(
      values = c("positive" = "#4a9e6b", "negative" = "#c0534a"),
      labels = c(
        "positive" = "Positive change",
        "negative" = "Negative change"
      ),
      name = box_caption,
      na.value = "grey70",
      guide = box_legend_guide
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
  profit_units = "percent"
) {
  stopifnot(length(run_labels) == length(loglike_scenarios_outputs_list))
  stopifnot(profit_units %in% c("percent", "absolute"))
  p_adjust_method <- match.arg(
    p_adjust_method,
    c("none", "holm", "BH", "bonferroni", "hochberg", "hommel", "BY", "fdr")
  )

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

  # Paired t-test per (run_type, metric)
  test_results <- pct_change_by_sim |>
    dplyr::group_by(run_type, metric) |>
    dplyr::group_modify(
      ~ {
        d <- .x$closure - .x$baseline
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
    "total_explicit_catch" = "Total catch\nfrom DTS",
    "non_dts_catch" = "Total catch\nfrom non-DTS",
    "total_revenue" = "Total revenue",
    "total_explicit_revenue" = "Total revenue\nfrom DTS",
    "non_dts_revenue" = "Total revenue\nfrom non-DTS",
    "net_profit" = "Net profit"
  )

  metric_order <- c(
    "Fishing effort",
    "Steaming effort",
    "Total time at sea",
    "Distance traveled",
    "Total catch",
    "Total catch\nfrom DTS",
    "Total catch\nfrom non-DTS",
    "Total revenue",
    "Total revenue\nfrom DTS",
    "Total revenue\nfrom non-DTS",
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


## Spatial significance maps (Gi* and Cluster-Extent Permutation Test) ----

generate_spatial_significance_maps <- function(
  leaseblock_vmslike_fe_by_metier_baseline,
  leaseblock_vmslike_fe_by_metier_closure,
  closure_areas_file,
  mask_3rule,
  rule_3 = TRUE,
  conservative_distance_km = 5,
  primary_alpha = 0.2,
  n_perm = 1000
) {
  # ---- 1) Aggregate effort across metiers per pixel x simulation ----
  message(
    "== Step 1: Aggregate effort across metiers per pixel x simulation =="
  )
  tictoc::tic("Step 1: Aggregate effort")
  baseline_raw <- leaseblock_vmslike_fe_by_metier_baseline$vms_cumtime_leaseblock_metier_full_simu
  closure_raw <- leaseblock_vmslike_fe_by_metier_closure$vms_cumtime_leaseblock_metier_full_simu

  aggregate_effort <- function(sf_data) {
    sf_data |>
      sf::st_drop_geometry() |>
      dplyr::group_by(simulation, Index) |>
      dplyr::summarise(tdiff_h = sum(tdiff_h, na.rm = TRUE), .groups = "drop")
  }

  effort_baseline <- aggregate_effort(baseline_raw)
  effort_closure <- aggregate_effort(closure_raw)
  tictoc::toc()

  # Grid geometry reference
  message("== Step 2: Build grid reference ==")
  tictoc::tic("Step 2: Grid reference")
  grid_ref <- baseline_raw |>
    dplyr::select(Index, geometry) |>
    dplyr::distinct(Index, .keep_all = TRUE) |>
    dplyr::arrange(Index)

  all_indices <- grid_ref$Index
  n_pixels <- length(all_indices)
  message(sprintf("  -> %d unique pixels", n_pixels))
  tictoc::toc()

  # ---- 2) Build paired difference matrices ----
  sims_baseline <- sort(unique(effort_baseline$simulation))
  sims_closure <- sort(unique(effort_closure$simulation))
  n_sims <- min(length(sims_baseline), length(sims_closure))
  sims_baseline <- sims_baseline[1:n_sims]
  sims_closure <- sims_closure[1:n_sims]

  # build_matrix <- function(effort_df, sim_ids, pixel_ids) {
  #   complete_grid <- tidyr::expand_grid(simulation = sim_ids, Index = pixel_ids)
  #   effort_complete <- complete_grid |>
  #     dplyr::left_join(effort_df, by = c("simulation", "Index")) |>
  #     dplyr::mutate(tdiff_h = tidyr::replace_na(tdiff_h, 0))
  #   mat <- effort_complete |>
  #     tidyr::pivot_wider(names_from = simulation, values_from = tdiff_h) |>
  #     dplyr::arrange(Index) |>
  #     dplyr::select(-Index) |>
  #     as.matrix()
  #   rownames(mat) <- pixel_ids
  #   return(mat)
  # }
  #
  # mat_baseline <- build_matrix(effort_baseline, sims_baseline, all_indices)
  # mat_closure <- build_matrix(effort_closure, sims_closure, all_indices)
  # diff_mat <- mat_closure - mat_baseline
  #
  # # Per-pixel summary statistics
  # obs_mean_diff <- rowMeans(diff_mat)
  # obs_sd_diff <- apply(diff_mat, 1, sd)
  # obs_t_stat <- obs_mean_diff / (obs_sd_diff / sqrt(n_sims))
  # obs_t_stat[is.nan(obs_t_stat) | is.infinite(obs_t_stat)] <- 0

  # ---- 3) Paired data for Gi* ----
  message("== Step 3: Compute per-pixel mean difference ==")
  tictoc::tic("Step 3: Per-pixel mean difference")
  baseline_agg <- effort_baseline |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      tdiff_baseline = sum(tdiff_h, na.rm = TRUE),
      .groups = "drop"
    )
  closure_agg <- effort_closure |>
    dplyr::group_by(Index) |>
    dplyr::summarise(
      tdiff_closure = sum(tdiff_h, na.rm = TRUE),
      .groups = "drop"
    )

  cell_summary <- dplyr::full_join(baseline_agg, closure_agg, by = "Index") |>
    dplyr::mutate(
      tdiff_baseline = tidyr::replace_na(tdiff_baseline, 0),
      tdiff_closure = tidyr::replace_na(tdiff_closure, 0),
      mean_diff = (tdiff_closure - tdiff_baseline) / n_sims
    )

  results_sf <- grid_ref |>
    dplyr::left_join(cell_summary, by = "Index") |>
    sf::st_as_sf() |>
    sf::st_make_valid()
  tictoc::toc()

  # ---- 4) Getis-Ord Gi* Hot Spot Analysis ----
  message("== Step 4: Getis-Ord Gi* Hot Spot Analysis ==")
  message("  -> Computing centroids...")
  tictoc::tic("Step 4a: Centroids")
  coords <- sf::st_centroid(results_sf) |> sf::st_coordinates()
  tictoc::toc()

  message("  -> Building distance-based neighbor list (dnearneigh)...")
  tictoc::tic("Step 4b: dnearneigh")
  conservative_distance_deg <- conservative_distance_km * 0.009
  dnb_conservative <- spdep::dnearneigh(
    coords,
    d1 = 0,
    d2 = conservative_distance_deg
  )
  tictoc::toc()

  message("  -> Converting to spatial weights list (nb2listw)...")
  tictoc::tic("Step 4c: nb2listw")
  dlw_conservative <- spdep::nb2listw(
    dnb_conservative,
    style = "B",
    zero.policy = TRUE
  )
  tictoc::toc()

  message("  -> Computing localG (Gi* statistic)...")
  tictoc::tic("Step 4d: localG")
  gi_star <- spdep::localG(
    results_sf$mean_diff,
    dlw_conservative,
    zero.policy = TRUE
  )

  tictoc::toc()

  message("== Step 4e: Classifying hot/cold spots ==")
  tictoc::tic("Step 4e: Hotspot classification")
  results_sf <- results_sf |>
    dplyr::mutate(
      gi_star = as.numeric(gi_star),
      gi_star_p = 2 * stats::pnorm(-abs(.data$gi_star)),
      hotspot_class = dplyr::case_when(
        gi_star_p >= 0.1 ~ "Not significant",
        gi_star > 0 & gi_star_p < 0.001 ~ "Hot spot (p < 0.001)",
        gi_star > 0 & gi_star_p < 0.005 ~ "Hot spot (p < 0.005)",
        gi_star > 0 & gi_star_p < 0.01 ~ "Hot spot (p < 0.01)",
        gi_star > 0 & gi_star_p < 0.05 ~ "Hot spot (p < 0.05)",
        gi_star > 0 & gi_star_p < 0.1 ~ "Hot spot (p < 0.1)",
        gi_star < 0 & gi_star_p < 0.001 ~ "Cold spot (p < 0.001)",
        gi_star < 0 & gi_star_p < 0.005 ~ "Cold spot (p < 0.005)",
        gi_star < 0 & gi_star_p < 0.01 ~ "Cold spot (p < 0.01)",
        gi_star < 0 & gi_star_p < 0.05 ~ "Cold spot (p < 0.05)",
        gi_star < 0 & gi_star_p < 0.1 ~ "Cold spot (p < 0.1)",
        TRUE ~ "Not significant"
      ),
      hotspot_class = factor(
        hotspot_class,
        levels = c(
          "Cold spot (p < 0.001)",
          "Cold spot (p < 0.005)",
          "Cold spot (p < 0.01)",
          "Cold spot (p < 0.05)",
          "Cold spot (p < 0.1)",
          "Not significant",
          "Hot spot (p < 0.1)",
          "Hot spot (p < 0.05)",
          "Hot spot (p < 0.01)",
          "Hot spot (p < 0.005)",
          "Hot spot (p < 0.001)"
        )
      )
    )

  tictoc::toc()

  # ---- 5) Cluster-Extent Permutation Test ----
  # nb <- spdep::poly2nb(grid_ref, queen = TRUE)
  # nb_mat <- spdep::nb2mat(nb, style = "B", zero.policy = TRUE)
  #
  # find_max_cluster_size <- function(stat_vec, threshold, adjacency_mat) {
  #   supra <- which(abs(stat_vec) > threshold)
  #   if (length(supra) == 0) {
  #     return(0)
  #   }
  #   sub_adj <- adjacency_mat[supra, supra, drop = FALSE]
  #   g <- igraph::graph_from_adjacency_matrix(
  #     sub_adj,
  #     mode = "undirected",
  #     diag = FALSE
  #   )
  #   comps <- igraph::components(g)
  #   return(max(comps$csize))
  # }
  #
  # find_all_clusters <- function(stat_vec, threshold, adjacency_mat, pixel_ids) {
  #   supra <- which(abs(stat_vec) > threshold)
  #   if (length(supra) == 0) {
  #     return(dplyr::tibble(
  #       Index = integer(),
  #       cluster_id = integer(),
  #       stat = double()
  #     ))
  #   }
  #   sub_adj <- adjacency_mat[supra, supra, drop = FALSE]
  #   g <- igraph::graph_from_adjacency_matrix(
  #     sub_adj,
  #     mode = "undirected",
  #     diag = FALSE
  #   )
  #   comps <- igraph::components(g)
  #   dplyr::tibble(
  #     Index = pixel_ids[supra],
  #     cluster_id = comps$membership,
  #     stat = stat_vec[supra]
  #   )
  # }
  #
  # t_threshold <- stats::qt(1 - primary_alpha / 2, df = n_sims - 1)
  #
  # obs_max_cluster <- find_max_cluster_size(obs_t_stat, t_threshold, nb_mat)
  # obs_clusters <- find_all_clusters(
  #   obs_t_stat,
  #   t_threshold,
  #   nb_mat,
  #   all_indices
  # )
  #
  # set.seed(42)
  # null_max_clusters <- numeric(n_perm)
  # for (p in seq_len(n_perm)) {
  #   swap <- sample(c(TRUE, FALSE), n_sims, replace = TRUE)
  #   perm_diff <- diff_mat
  #   perm_diff[, swap] <- -perm_diff[, swap]
  #   perm_mean <- rowMeans(perm_diff)
  #   perm_sd <- apply(perm_diff, 1, sd)
  #   perm_t <- perm_mean / (perm_sd / sqrt(n_sims))
  #   perm_t[is.nan(perm_t) | is.infinite(perm_t)] <- 0
  #   null_max_clusters[p] <- find_max_cluster_size(perm_t, t_threshold, nb_mat)
  # }
  #
  # cluster_sizes <- obs_clusters |>
  #   dplyr::group_by(cluster_id) |>
  #   dplyr::summarise(
  #     cluster_size = dplyr::n(),
  #     mean_t = mean(stat),
  #     mean_diff_h = mean(obs_mean_diff[match(Index, all_indices)]),
  #     .groups = "drop"
  #   ) |>
  #   dplyr::mutate(
  #     p_value = purrr::map_dbl(cluster_size, ~ mean(null_max_clusters >= .x)),
  #     significant = p_value < 0.05
  #   ) |>
  #   dplyr::arrange(dplyr::desc(cluster_size))
  #
  # pixel_results <- grid_ref |>
  #   dplyr::left_join(
  #     obs_clusters |> dplyr::left_join(cluster_sizes, by = "cluster_id"),
  #     by = "Index"
  #   ) |>
  #   dplyr::mutate(
  #     mean_diff = obs_mean_diff[match(Index, all_indices)],
  #     t_statistic = obs_t_stat[match(Index, all_indices)],
  #     direction = dplyr::case_when(
  #       is.na(cluster_id) ~ "n.s.",
  #       mean_diff > 0 ~ "increase",
  #       mean_diff < 0 ~ "decrease",
  #       TRUE ~ "n.s."
  #     ),
  #     sig_cluster = ifelse(!is.na(significant) & significant, TRUE, FALSE)
  #   )

  # ---- 6) Styling elements ----
  message("== Step 6: Styling elements (CRS, masking, shapefiles) ==")
  tictoc::tic("Step 6: Styling elements")
  closure_areas_sf <- sf::st_read(closure_areas_file, quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_transform(4326)

  closure_union <- sf::st_union(closure_areas_sf)

  states <- ggplot2::map_data("state", region = "california")
  states_bbox <- list(
    xmin = min(states$long, na.rm = TRUE),
    xmax = max(states$long, na.rm = TRUE),
    ymin = min(states$lat, na.rm = TRUE),
    ymax = max(states$lat, na.rm = TRUE)
  )

  # Transform to WGS84 for plotting
  results_sf <- sf::st_transform(results_sf, 4326)
  # pixel_results <- sf::st_transform(pixel_results, 4326)

  # Optional rule-3 masking
  if (isTRUE(rule_3)) {
    mask_idx <- unique(mask_3rule$Index)
    results_sf <- results_sf |> dplyr::filter(Index %in% mask_idx)
    # pixel_results <- pixel_results |> dplyr::filter(Index %in% mask_idx)
  }

  tictoc::toc()

  # ---- 7) Gi* Hot Spot Map ----
  message("== Step 7: Building Gi* Hot Spot Map ==")
  tictoc::tic("Step 7: Gi* plot")
  hotspot_colors <- c(
    "Cold spot (p < 0.001)" = "#023858",
    "Cold spot (p < 0.005)" = "#045a8d",
    "Cold spot (p < 0.01)" = "#0570b0",
    "Cold spot (p < 0.05)" = "#3690c0",
    "Cold spot (p < 0.1)" = "#74a9cf",
    "Not significant" = "grey85",
    "Hot spot (p < 0.1)" = "#fb6a4a",
    "Hot spot (p < 0.05)" = "#ef3b2c",
    "Hot spot (p < 0.01)" = "#cb181d",
    "Hot spot (p < 0.005)" = "#a50f15",
    "Hot spot (p < 0.001)" = "#67000d"
  )

  # Drop unused factor levels for a cleaner legend
  results_sf$hotspot_class <- droplevels(results_sf$hotspot_class)
  hotspot_colors_used <- hotspot_colors[
    names(hotspot_colors) %in% levels(results_sf$hotspot_class)
  ]

  p_gi_star <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = states,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = NA,
      color = "black",
      linewidth = 0.1
    ) +
    ggplot2::geom_sf(
      data = results_sf,
      ggplot2::aes(fill = hotspot_class),
      color = NA
    ) +
    ggplot2::scale_fill_manual(
      values = hotspot_colors_used,
      name = "Hot/Cold Spot",
      drop = FALSE
    ) +
    ggplot2::geom_sf(
      data = closure_union,
      fill = NA,
      color = "blue",
      linewidth = 0.3
    ) +
    ggplot2::coord_sf(
      xlim = c(states_bbox$xmin, states_bbox$xmax),
      ylim = c(states_bbox$ymin, states_bbox$ymax),
      crs = 4326
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 9),
      legend.text = ggplot2::element_text(size = 8),
      legend.position = "right"
    ) +
    ggplot2::labs(
      title = paste0(
        "Getis-Ord Gi* Hot Spot Analysis (d = ",
        conservative_distance_km,
        " km)"
      ),
      subtitle = "Darker = stronger cluster membership"
    )

  # ---- 8) Cluster-Extent Permutation Test Map ----
  # cluster_colors <- c("increase" = "#d73027", "decrease" = "#4575b4")
  #
  # p_clusters <- ggplot2::ggplot() +
  #   ggplot2::geom_polygon(
  #     data = states,
  #     ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
  #     fill = NA,
  #     color = "black",
  #     linewidth = 0.1
  #   ) +
  #   ggplot2::geom_sf(
  #     data = pixel_results |> dplyr::filter(!is.na(cluster_id) & !sig_cluster),
  #     fill = "grey80",
  #     color = NA,
  #     alpha = 0.4
  #   ) +
  #   ggplot2::geom_sf(
  #     data = pixel_results |> dplyr::filter(sig_cluster),
  #     ggplot2::aes(fill = direction),
  #     color = NA
  #   ) +
  #   ggplot2::scale_fill_manual(
  #     values = cluster_colors,
  #     name = "FE Change",
  #     labels = c("increase" = "Increase", "decrease" = "Decrease")
  #   ) +
  #   ggplot2::geom_sf(
  #     data = closure_union,
  #     fill = NA,
  #     color = "blue",
  #     linewidth = 0.3
  #   ) +
  #   ggplot2::coord_sf(
  #     xlim = c(states_bbox$xmin, states_bbox$xmax),
  #     ylim = c(states_bbox$ymin, states_bbox$ymax),
  #     crs = 4326
  #   ) +
  #   ggplot2::theme_minimal() +
  #   ggplot2::theme(
  #     axis.title = ggplot2::element_blank(),
  #     axis.text = ggplot2::element_blank(),
  #     axis.ticks = ggplot2::element_blank(),
  #     plot.title = ggplot2::element_text(size = 12, face = "bold"),
  #     legend.title = ggplot2::element_text(size = 9),
  #     legend.text = ggplot2::element_text(size = 8),
  #     legend.position = "right"
  #   ) +
  #   ggplot2::labs(
  #     title = "Significant Spatial Clusters of Fishing Effort Change",
  #     subtitle = sprintf(
  #       "Cluster-extent permutation test (n_perm = %d, FWER < 0.05)",
  #       n_perm
  #     ),
  #     caption = "Grey = supra-threshold but non-significant clusters"
  #   )

  tictoc::toc()

  message("== Done! ==")
  return(list(
    p_gi_star = p_gi_star,
    results_sf = results_sf
  ))
}


## Cross-scenario gradient FE comparison ----

generate_gradient_fe_comparison_plots <- function(
  vmslike_baseline_ref_sf,
  vmslike_closure_ref_sf,
  vmslike_baseline_comp_sf,
  vmslike_closure_comp_sf,
  closure_areas_file,
  land_map_file,
  label_reference = "Scenario A",
  label_comparison = "Scenario B",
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

  # ---- 2. Aggregate FE to buffers for all 4 inputs ----
  agg_to_buf <- function(fe_data) {
    aggregate_tdiff_to_buffers(
      fe_data,
      buffers,
      value_col = "tdiff_h",
      out_col = "fe_tdiff_h",
      crs_area = 3310,
      na_as_zero = TRUE
    )
  }

  baseline_ref_buf <- agg_to_buf(avg_over_sims(vmslike_baseline_ref_sf))
  closure_ref_buf <- agg_to_buf(avg_over_sims(vmslike_closure_ref_sf))
  baseline_comp_buf <- agg_to_buf(avg_over_sims(vmslike_baseline_comp_sf))
  closure_comp_buf <- agg_to_buf(avg_over_sims(vmslike_closure_comp_sf))

  # Zero out effort inside lease areas for closure scenarios
  closure_ref_buf$fe_tdiff_h[closure_ref_buf$distance_km == 0] <- 0
  closure_comp_buf$fe_tdiff_h[closure_comp_buf$distance_km == 0] <- 0

  # ---- 3. Compute closure effects (closure - baseline) per scenario ----
  area_km2 <- as.numeric(
    sf::st_area(sf::st_transform(baseline_ref_buf, 3310))
  ) /
    1e6

  time_diff <- 10

  effect_ref <- baseline_ref_buf |>
    dplyr::mutate(
      area_km2 = area_km2,
      closure_effect = (closure_ref_buf$fe_tdiff_h - .data$fe_tdiff_h) /
        .data$area_km2,
      Scenario = label_reference,
      distance = distance_km,
      TimeDiff = time_diff,
      WeightedEffect = closure_effect / TimeDiff
    )

  effect_comp <- baseline_comp_buf |>
    dplyr::mutate(
      area_km2 = area_km2,
      closure_effect = (closure_comp_buf$fe_tdiff_h - .data$fe_tdiff_h) /
        .data$area_km2,
      Scenario = label_comparison,
      distance = distance_km,
      TimeDiff = time_diff,
      WeightedEffect = closure_effect / TimeDiff
    )

  fe_effects <- rbind(effect_ref, effect_comp) |>
    dplyr::mutate(
      Scenario = factor(
        Scenario,
        levels = c(label_reference, label_comparison)
      ),
      distance = as.numeric(distance),
      TimeDiff = as.numeric(TimeDiff)
    )

  # ---- 4. Fit GAMs per lease area ----
  gamre_combined <- list()
  for (complex_site in unique(fe_effects$lease_area)) {
    gamre_combined[[complex_site]] <- mgcv::gam(
      closure_effect ~
        s(distance, by = Scenario, k = 6) +
        Scenario,
      family = gaussian(),
      data = fe_effects |>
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

  # ---- 5. Compute derivatives ----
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
      Scenario = factor(
        c(label_reference, label_comparison),
        levels = c(label_reference, label_comparison)
      )
    )
    new_data_comb_plus <- tidyr::expand_grid(
      distance = seq(h / 2, distance_max + (h / 2), by = 0.01),
      TimeDiff = 1,
      Scenario = factor(
        c(label_reference, label_comparison),
        levels = c(label_reference, label_comparison)
      )
    )
    new_data_comb_minus <- tidyr::expand_grid(
      distance = seq(-h / 2, distance_max - (h / 2), by = 0.01),
      TimeDiff = 1,
      Scenario = factor(
        c(label_reference, label_comparison),
        levels = c(label_reference, label_comparison)
      )
    )

    exclude_terms <- c(
      "s(ComplexName,Scenario)",
      "s(distance,ComplexName):ScenarioPost",
      "s(distance,ComplexName):ScenarioPre"
    )

    Xp <- stats::predict(
      model,
      newdata = dplyr::filter(
        new_data_comb,
        Scenario == label_comparison
      ),
      type = "lpmatrix",
      exclude = exclude_terms,
      newdata.guaranteed = FALSE
    )
    Xpre <- stats::predict(
      model,
      newdata = dplyr::filter(
        new_data_comb,
        Scenario == label_reference
      ),
      type = "lpmatrix",
      exclude = c("Scenario", exclude_terms),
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
        )
      )

    diff_gear_fitted <- dplyr::bind_rows(diff_gear_fitted, diff_smooths2)
  }

  # ---- 6. Build highlight data ----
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

  # ---- 7. Create plots ----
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

    # Response plot (identity link: plot .diff directly)
    response_plots[[site_name]] <- ggplot2::ggplot(
      data = df_subset,
      ggplot2::aes(x = distance, y = .diff)
    ) +
      ggplot2::geom_line(
        linewidth = 0.8,
        ggplot2::aes(linetype = .significant, group = segment_id)
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = .diff - 1.96 * .se,
          ymax = .diff + 1.96 * .se
        ),
        alpha = 0.2
      ) +
      ggplot2::geom_hline(yintercept = 0, alpha = 0.5) +
      ggplot2::theme_bw() +
      ggplot2::scale_x_continuous(
        breaks = custom_breaks,
        expand = c(0, 0),
        limits = c(0, distance_plot_max),
        labels = round(custom_breaks, 1),
        guide = ggplot2::guide_axis(check.overlap = TRUE)
      ) +
      ggplot2::scale_linetype_manual(values = line_labels, name = "") +
      ggplot2::labs(
        title = clean_name,
        x = "Distance (km)",
        y = paste0(
          "Difference in closure effect (AFH/km\u00b2)\n",
          label_comparison,
          " \u2212 ",
          label_reference
        )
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

  # ---- 8. Combine derivative plots with shared centered legend ----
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

  # ---- 9. Fit plots (both scenarios' closure effects) ----
  model_map <- list(
    "Humboldt" = gamre_combined$Humboldt,
    "Morro Bay" = gamre_combined$`Morro Bay`
  )

  fit_plots <- list()

  for (complex_site in unique(fe_effects$lease_area)) {
    gamre <- model_map[[complex_site]]

    new_data_fit <- tidyr::expand_grid(
      distance = seq(0, distance_max, by = 0.1),
      TimeDiff = 1,
      Scenario = factor(
        c(label_reference, label_comparison),
        levels = c(label_reference, label_comparison)
      ),
      lease_area = complex_site
    )

    predictions_combined <- gratia::fitted_values(gamre, data = new_data_fit)

    fit_plots[[complex_site]] <- ggplot2::ggplot(
      data = predictions_combined |>
        dplyr::filter(lease_area == complex_site),
      ggplot2::aes(x = distance, y = .fitted, colour = Scenario)
    ) +
      ggplot2::geom_line(linewidth = 0.5) +
      ggplot2::geom_ribbon(
        data = predictions_combined |>
          dplyr::filter(lease_area == complex_site),
        ggplot2::aes(
          x = distance,
          ymin = .lower_ci,
          ymax = .upper_ci,
          fill = Scenario
        ),
        alpha = 0.2,
        colour = NA
      ) +
      ggplot2::geom_point(
        data = fe_effects |>
          dplyr::filter(
            lease_area == complex_site,
            distance <= distance_max
          ),
        ggplot2::aes(x = distance, y = closure_effect),
        size = 1
      ) +
      ggplot2::geom_hline(yintercept = 0, alpha = 0.3, linetype = "dashed") +
      ggplot2::labs(
        title = paste(complex_site, "OWF"),
        x = "Distance (km)",
        y = "Closure effect (AFH / km\u00b2)"
      ) +
      ggplot2::scale_color_manual(
        values = stats::setNames(
          c("#388beaff", "red"),
          c(label_reference, label_comparison)
        )
      ) +
      ggplot2::scale_fill_manual(
        values = stats::setNames(
          c("#388beaff", "red"),
          c(label_reference, label_comparison)
        )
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
generate_abundance_change_comparison <- function(
  species_distribution,
  closure_areas_file,
  displace_outputs_main_path,
  displace_raw_inputs_path,
  run_version_a = "california_scenario_paper_2.0",
  run_version_b = "california_ncdscenario_paper_2.0",
  scenarios = c("baseline", "closure"),
  simus = paste0("simu", 1:50),
  paired_simus = NULL,
  target_tstep = 70129,
  nbstks = 6,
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

  read_popnodes <- function(scenario_path, simus, nbstks) {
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

  run_versions <- c(run_version_a, run_version_b)
  all_dat <- list()
  for (rv in run_versions) {
    for (sc in scenarios) {
      key <- paste(rv, sc, sep = "|")
      spath <- file.path(displace_outputs_main_path, rv, sc)
      all_dat[[key]] <- read_popnodes(spath, simus, nbstks)
    }
  }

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

  # t=0 abundances from species_distribution + Stock_abundances_at_szgroup
  t0_results <- list()
  for (rv in run_versions) {
    abund_file <- file.path(
      displace_raw_inputs_path,
      rv,
      "POPULATIONS",
      "Stock_abundances_at_szgroup.csv"
    )
    abund_szgroup <- read.csv(abund_file, header = TRUE, check.names = FALSE)
    total_N_per_sp <- setNames(
      rowSums(dplyr::select(abund_szgroup, -stock), na.rm = TRUE),
      abund_szgroup$stock
    )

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

  lab_a <- sub("california_(.*)_paper_.*", "\\1", run_version_a)
  lab_b <- sub("california_(.*)_paper_.*", "\\1", run_version_b)

  # Closure effect (% change between final absolute abundances) per version
  abs_wide <- df |>
    dplyr::select(scenario, movement, area, total_N0) |>
    tidyr::pivot_wider(
      names_from = c(scenario, movement),
      values_from = total_N0,
      names_sep = "__"
    )

  cl_a_name <- paste0("Closure effect (", lab_a, ")")
  cl_b_name <- paste0("Closure effect (", lab_b, ")")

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

  comp_colors <- setNames(c("#0f172a", "#3b82f6"), c(cl_a_name, cl_b_name))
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
  axis_fmt <- function(x) sprintf("%+.0f%%", x)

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
        subtitle = comp_subtitles[comp_name],
        x = NULL,
        y = "% change (absolute)"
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
      title = sprintf(
        "%s changes between scenarios — All (tstep %s)",
        quantity_label_cap,
        target_tstep
      ),
      subtitle = sprintf(
        "%% change between final absolute %s values for each pairwise comparison",
        quantity_label
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 14),
        plot.subtitle = ggplot2::element_text(colour = "grey50", size = 10),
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
