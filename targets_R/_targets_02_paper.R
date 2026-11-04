# _targets_02_paper.R
#
# Pipeline 2 — Generate the figures and tables for the paper.
#
# Reads the public inputs from the repo's data/ and everything else from
# Nextcloud through the "shared" link (r/config.R): the DISPLACE outputs
# parsed by the analysis repo, its data-processing outputs and the DISPLACE
# inputs. Writes figures to figures/ and tables to tables/.

library(targets)
library(tarchetypes)

Sys.setenv(TAR_PROJECT = "02_paper")

# Source all paper functions and the package/config setup (r/config.R also
# loads r/machine.R: the machine and its number of workers).
tar_source("r/functions_paper.R")
tar_source("r/config.R")
tar_source("r/functions_observed.R")

tar_option_set(
  # Attached in each worker, as r/config.R attaches them here: the functions
  # call many of them without pkg::
  packages = c(
    "tidyverse", "here", "glue", "sf", "lwgeom", "dplyr", "tidyr", "tibble",
    "purrr", "readr", "stringr", "forcats", "ggplot2", "rlang", "mgcv",
    "broom", "gratia", "cowplot", "patchwork", "scales", "ggrepel",
    "ggnewscale", "paletteer", "classInt", "data.table", "maps"
  ),
  format = "rds",
  # Targets run in parallel, each in a fresh R process (one task per worker,
  # then replaced), so the memory of a target (a vmslike file is about 12 GB
  # once read) is released before the next starts. Workers load and save
  # their own data. Workers per machine: r/machine.R (as in the analysis repo).
  controller = crew::crew_controller_local(
    workers = machine_profile$workers,
    tasks_max = 1
  ),
  storage = "worker",
  retrieval = "worker",
  memory = "transient",
  garbage_collection = TRUE
)
# sf_use_s2(FALSE) (r/config.R) only applies to this process; the workers get
# it from sf's environment variable, which they inherit
Sys.setenv("_SF_USE_S2" = "false")

# ---- DISPLACE outputs --------------------------------------------------------
# Parsed by the analysis repo (DISPLACE-westcoast-analysis, model-outputs
# pipeline: targets_R/_targets_model_outputs.R) into Nextcloud
# displace_processed_outputs/<app>/<scenario>/, one folder per run and
# scenario, each with <type>_<suffix>.rds and manifest_<suffix>.csv. Every
# replicate was checked complete before parsing, so nothing is dropped here.
# displace_processed_outputs_dir (r/config.R) reaches it through the "shared"
# link; relative, so the store is valid on every machine.
processed_output <- function(app, scenario, file) {
  file.path(displace_processed_outputs_dir, app, scenario, file)
}

# ---- Other inputs from Nextcloud ---------------------------------------------
# Outputs of the analysis repo's data-processing pipeline
data_processing_file <- function(file) {
  file.path(nextcloud_data_dir, "processed", "data_processing", file)
}
# Processed DISPLACE inputs of an application (<spe> folder: harboursspe,
# metiersspe, ...)
displace_input_file <- function(app, spe, file) {
  file.path(
    displace_inputs_dir, "DISPLACE_processed_inputs",
    paste0("DISPLACE_input_", app), paste0(spe, "_", app), file
  )
}
# Explicit stocks of the model: DISPLACE population index and FAO code
explicit_stock_codes <- data.frame(
  idx = 0:3,
  fao_code = c("SAB", "MIP", "SJZ", "SJU")
)
# Habitat layers of the explicit stocks (contour<idx>_*.shp and .dbf, see the
# species_distribution_files target), as the list of sf grids by FAO code that
# the figures use: idx, fao_code, GRIDCODE (habitat value), geometry
read_species_distribution <- function(files) {
  shp <- grep("\\.shp$", files, value = TRUE)
  idx <- as.integer(sub("^contour([0-9]+)_.*", "\\1", basename(shp)))
  out <- lapply(seq_along(shp), function(i) {
    x <- sf::st_read(shp[i], quiet = TRUE)
    sf::st_sf(
      idx = idx[i],
      fao_code = explicit_stock_codes$fao_code[match(idx[i], explicit_stock_codes$idx)],
      GRIDCODE = x$GRIDCODE,
      geometry = sf::st_geometry(x)
    )
  })
  names(out) <- explicit_stock_codes$fao_code[match(idx, explicit_stock_codes$idx)]
  out
}

# Check the manifests of the exported runs: each listed file is there with
# the recorded size, every run has the same replicates and DISPLACE build.
# Returns the manifests, stacked.
check_processed_outputs <- function(manifest_files) {
  m <- do.call(rbind, lapply(manifest_files, function(f) {
    x <- utils::read.csv(f, stringsAsFactors = FALSE)
    x$path <- file.path(dirname(f), x$file)
    x
  }))
  size <- file.size(m$path)
  bad <- m$file[is.na(size) | size != m$bytes]
  if (length(bad)) {
    stop("Processed outputs missing or not as in their manifest: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }
  if (length(unique(m$replicates)) != 1 || length(unique(m$displace_sha)) != 1) {
    stop("The runs differ in replicates or DISPLACE build", call. = FALSE)
  }
  m
}

# ---- Pipeline --------------------------------------------------------------

list(
  # --------------------------------------------------------------------------
  # Shared figure styling
  # --------------------------------------------------------------------------
  # Centralised palette for +/- direction encoding used by the boxplots
  # (generate_change_report_table_disaggregated_boxplot,
  # generate_fe_significance_bia_boxplot) and the slope-comparison figure
  # (r/fig_slope_scenario_vs_ncdscenario_v2.R). Edit here to restyle all of
  # them at once.
  tar_target(
    direction_palette,
    list(
      positive = list(color = "#bb4949", alpha = 0.45),
      negative = list(color = "#2166AC", alpha = 0.20)
    )
  ),

  # --------------------------------------------------------------------------
  # Inputs
  # --------------------------------------------------------------------------
  # Public inputs are in the repo's data/ (copied from the analysis repo's
  # data/). The rest is read from Nextcloud through the "shared" link
  # (r/config.R): the data-processing outputs of the analysis repo
  # (nextcloud_data_dir/processed/data_processing) and the DISPLACE inputs of
  # the scenario application (displace_inputs_dir), the same for the
  # validation and no-closure-diffusion runs.
  tar_target(
    name = closure_areas_file,
    command = file.path(
      "data", "lease_areas", "ca_lease_areas_2024", "ca_lease_areas_2024.shp"
    ),
    format = "file"
  ),
  tar_target(
    name = spatial_grid_path,
    command = file.path(
      nextcloud_data_dir, "raw", "boem_ocs_block_grid",
      "boem_ocs_block_grid_shore_eez.shp"
    ),
    format = "file"
  ),
  tar_target(
    name = land_map_file,
    command = file.path("data", "boundaries", "NE_10m_Land", "ne_10m_land.shp"),
    format = "file"
  ),
  # Raw DISPLACE inputs of the scenario application (GRAPH/, POPULATIONS/)
  tar_target(
    name = displace_raw_inputs_path,
    command = file.path(
      displace_inputs_dir, "DISPLACE_raw_inputs", "westcoast_scenario"
    )
  ),
  tar_target(
    name = stock_assessment_data_folder,
    command = file.path("data", "populations", "stock_assessment_parameters")
  ),
  # Scaling of the stock-assessment SSB to the modelled area: the model covers
  # the whole coast, so a share of 1 for every stock (as in the analysis repo's
  # calibration/validate.R)
  tar_target(
    pop_prop_ca,
    tibble::tibble(spp = c("SAB", "MIP", "SJZ", "SJU"), prop_ca = 1)
  ),

  # Data-processing outputs of the analysis repo. We track the file path of
  # each, so the store holds no copy; each consumer reads the .rds where it is
  # used.
  tar_target(
    mask_3rule_file,
    data_processing_file("rule_3_blocks_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    dis_grap_shp_file,
    data_processing_file("displace_graph_extent.rds"),
    format = "file"
  ),
  tar_target(
    displace_harbours_file,
    data_processing_file("displace_harbours.rds"),
    format = "file"
  ),
  # Harbours of the model, port_id as the analysis repo's fisheries pipeline
  # names it
  tar_target(
    generate_harbors_oi,
    readRDS(displace_harbours_file) |>
      dplyr::rename(port_id = portid)
  ),
  tar_target(
    fishing_within_leases_assessment_file,
    data_processing_file("fishing_within_leases_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    port_grouping_file,
    data_processing_file("port_grouping_2011_2023.rds"),
    format = "file"
  ),
  # PacFIN gears by class (DTS-trawl / DTS-line / DTS-trap / Non-DTS)
  tar_target(
    gear_classification_file,
    file.path("data", "lookups", "pacfin_gears_classification.csv"),
    format = "file"
  ),
  # Metiers of the model and the PacFIN gears in each
  tar_target(
    metier_gear_classification_table,
    generate_metier_gear_classification_table(gear_classification_file)
  ),

  # Habitat of the explicit stocks (Liu et al. 2023 SDMs, mean 2011-2023), as
  # DISPLACE reads it: POPULATIONS/SpatialLayers/contour<idx>_small_*.shp. The
  # medium and large layers are copies of the small one.
  tar_target(
    species_distribution_files,
    {
      shp <- file.path(
        displace_raw_inputs_path, "POPULATIONS", "SpatialLayers",
        sprintf("contour%d_small_0-1-2-3-4-5.shp", explicit_stock_codes$idx)
      )
      c(shp, sub("\\.shp$", ".dbf", shp))
    },
    format = "file"
  ),
  tar_target(
    species_distribution,
    read_species_distribution(species_distribution_files)
  ),

  # --------------------------------------------------------------------------
  # Observed data (validation)
  # --------------------------------------------------------------------------
  # Built from the confidential data-processing files, as the analysis repo's
  # calibration/validate.R does (r/functions_observed.R). The pings file is
  # large (~400 MB, clipped to the graph area): build these on SLURM.
  tar_target(
    vms_tickets_filtered_file,
    data_processing_file("vms_tickets_filtered_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    vms_pings_filtered_file,
    data_processing_file("vms_pings_filtered_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    fishing_time_by_ocs_block_file,
    data_processing_file("fishing_time_by_ocs_block_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    vessels_id_mapping,
    generate_vessel_id_mapping(
      readRDS(vms_tickets_filtered_file)$filtered_tix_data_from_merge
    )
  ),
  tar_target(
    leaseblocks_oi,
    build_leaseblocks_oi(readRDS(dis_grap_shp_file), spatial_grid_path)
  ),
  # All the obs_* objects from one read of the tickets and pings
  tar_target(
    observed_vmstix_summaries,
    {
      vmstix <- read_observed_vmstix(
        vms_tickets_filtered_file, vms_pings_filtered_file, leaseblocks_oi
      )
      list(
        obs_validation_metrics =
          generate_obs_validation_metrics(vmstix, vessels_id_mapping),
        obs_lease_fe = generate_obs_lease_fe(vmstix, closure_areas_file),
        obs_effort_by_VesselId =
          generate_obs_effort_by_VesselId(vmstix, vessels_id_mapping),
        obs_landings_by_VesselId =
          generate_obs_landings_by_VesselId(vmstix, vessels_id_mapping),
        obs_landings_by_species =
          generate_obs_landings_by_species(vmstix, vessels_id_mapping)
      )
    }
  ),
  tar_target(
    obs_validation_metrics,
    observed_vmstix_summaries$obs_validation_metrics
  ),
  tar_target(obs_lease_fe, observed_vmstix_summaries$obs_lease_fe),
  tar_target(
    obs_effort_by_VesselId,
    observed_vmstix_summaries$obs_effort_by_VesselId
  ),
  tar_target(
    obs_landings_by_VesselId,
    observed_vmstix_summaries$obs_landings_by_VesselId
  ),
  tar_target(
    obs_landings_by_species,
    observed_vmstix_summaries$obs_landings_by_species
  ),
  # Share of the fleet's revenue from fishing inside each lease area (weighted
  # by the share of each trip's fishing time inside it), and the port, vessel
  # and state that rely most on the leases: numbers for the text (as the
  # analysis repo's report target lease_revenue_reliance_paragraph). From the
  # matched pings, not clipped to the graph area; it names a vessel, so it
  # stays in the store, never exported.
  tar_target(
    lease_revenue_reliance_paragraph,
    compute_matched_vmstix_lease_port_reliance(
      readRDS(vms_pings_filtered_file),
      closure_areas_file,
      readRDS(port_grouping_file),
      proportional_effort = TRUE
    )
  ),
  tar_target(
    vms_cumtime_leaseblock_vessel,
    build_vms_cumtime_leaseblock_vessel(
      fishing_time_by_ocs_block_file,
      vessels_id_mapping
    )
  ),

  # --------------------------------------------------------------------------
  # Study area figure
  # --------------------------------------------------------------------------
  # The DISPLACE graph (GRAPH/coord2.dat, graph2.dat). The figure functions
  # take it as general_directories$main.path.param.gis, as in the analysis repo.
  tar_target(
    displace_graph_files,
    file.path(displace_raw_inputs_path, "GRAPH", c("coord2.dat", "graph2.dat")),
    format = "file"
  ),
  tar_target(
    general_directories_for_study_area,
    list(main.path.param.gis = dirname(dirname(displace_graph_files[1])))
  ),

  # --------------------------------------------------------------------------
  # Lease-area adjustments figure (2016-Trident → 2018 → 2021-Final)
  # --------------------------------------------------------------------------
  tar_target(
    lease_area_versions_file,
    file.path("data", "lease_areas", "lease_area_versions", "lease_area_versions.shp"),
    format = "file"
  ),
  tar_target(
    lease_area_adjustments_figure,
    generate_lease_area_adjustments_figure(
      lease_area_versions_file,
      general_directories_for_study_area,
      generate_harbors_oi,
      readRDS(dis_grap_shp_file)$dis_graph_area_sf
    )
  ),

  # --------------------------------------------------------------------------
  # Validation run
  # --------------------------------------------------------------------------
  # Manifests of the processed outputs (see processed_output() above), and
  # their check. The .rds file targets below track the files themselves.
  tar_target(
    manifest_validation_file,
    processed_output("westcoast_validation", "baseline", "manifest_validation.csv"),
    format = "file"
  ),
  tar_target(
    manifest_baseline_file,
    processed_output("westcoast_scenario", "baseline", "manifest_baseline.csv"),
    format = "file"
  ),
  tar_target(
    manifest_closure_file,
    processed_output("westcoast_scenario", "closure", "manifest_closure.csv"),
    format = "file"
  ),
  tar_target(
    manifest_nodiff_closure_file,
    processed_output(
      "westcoast_scenario_nodiff", "closure", "manifest_nodiff_closure.csv"
    ),
    format = "file"
  ),
  tar_target(
    processed_outputs_manifest,
    check_processed_outputs(c(
      manifest_validation_file,
      manifest_baseline_file,
      manifest_closure_file,
      manifest_nodiff_closure_file
    ))
  ),

  # Validation outputs. Each consumer reads the .rds at its call site so the
  # targets store never holds a duplicate copy of the dataframe.
  tar_target(
    loglike_validation_output_file,
    processed_output("westcoast_validation", "baseline", "loglike_validation.rds"),
    format = "file"
  ),
  tar_target(
    vmslike_validation_output_file,
    processed_output("westcoast_validation", "baseline", "vmslike_validation.rds"),
    format = "file"
  ),

  ## Validation objects ----
  tar_target(
    tbl1_validation_summary,
    generate_validation_summary_table(
      readRDS(loglike_validation_output_file),
      readRDS(vmslike_validation_output_file),
      obs_validation_metrics,
      conf_level = 0.95,
      normality_alpha = 0.05,
      include_normality_p = FALSE
    )
  ),
  tar_target(
    tbl2_lease_fe_summary,
    assess_fe_within_closures(
      readRDS(vmslike_validation_output_file),
      obs_lease_fe,
      closure_areas_file
    )
  ),
  tar_target(
    fig1_fit_plots,
    generate_validation_fit_plots(
      readRDS(loglike_validation_output_file),
      readRDS(vmslike_validation_output_file),
      obs_effort_by_VesselId,
      obs_landings_by_VesselId,
      obs_landings_by_species,
      explicit_sp = c('sablefish', 'dover', 'thornyhead')
    )
  ),
  tar_target(
    vmslike_validation_sf,
    generate_vmslike_sf(
      readRDS(vmslike_validation_output_file),
      spatial_grid_path
    )
  ),
  tar_target(
    fig2_spatial_validation,
    generate_spatial_fe_validation(
      vmslike_validation_sf,
      vms_cumtime_leaseblock_vessel,
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
      generate_harbors_oi,
      fe_variable = "fe_cumT",
      rule_3 = TRUE,
      break_type = "quantile",
      prob_method = "norm"
    )
  ),
  tar_target(
    figS1_spatial_diff_validation,
    generate_validation_fe_differences_map(
      vmslike_validation_sf,
      vms_cumtime_leaseblock_vessel,
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
      generate_harbors_oi,
      fe_variable = "fe_cumT",
      rule_3 = TRUE,
      break_type = "quantile",
      prob_method = "norm"
    )
  ),

  ## SSB fit ----
  # popstats_validation.rds: SSB (t) by year and species, mean of the
  # replicates.
  tar_target(
    popstats_validation_file,
    processed_output("westcoast_validation", "baseline", "popstats_validation.rds"),
    format = "file"
  ),
  tar_target(
    ssb_fit_plot,
    generate_ssb_fit_plot(
      stock_assessment_data_folder,
      readRDS(popstats_validation_file),
      pop_prop_ca
    )
  ),

  # --------------------------------------------------------------------------
  # Scenarios (movement diffusion)
  # --------------------------------------------------------------------------
  # Scenario outputs: one dataframe per .rds, one .rds per (run, scenario).
  # The no-closure-diffusion run has no baseline of its own: its closure is
  # compared with the scenario run's baseline, so vmslike_baseline /
  # loglike_baseline are reused across both scenario blocks below.
  tar_target(
    vmslike_baseline_file,
    processed_output("westcoast_scenario", "baseline", "vmslike_baseline.rds"),
    format = "file"
  ),
  tar_target(
    vmslike_closure_file,
    processed_output("westcoast_scenario", "closure", "vmslike_closure.rds"),
    format = "file"
  ),
  tar_target(
    loglike_baseline_file,
    processed_output("westcoast_scenario", "baseline", "loglike_baseline.rds"),
    format = "file"
  ),
  tar_target(
    loglike_closure_file,
    processed_output("westcoast_scenario", "closure", "loglike_closure.rds"),
    format = "file"
  ),
  tar_target(
    names_harbours_file,
    displace_input_file("westcoast_scenario", "harboursspe", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names,
    read.table(
      displace_input_file("westcoast_scenario", "metiersspe", "metier_names.dat"),
      header = TRUE
    )
  ),

  tar_target(
    vessels_fishing_in_closures,
    select_vessels_fishing_in_closures(
      list(
        baseline = readRDS(vmslike_baseline_file),
        closure = readRDS(vmslike_closure_file)
      ),
      closure_areas_file
    )
  ),
  tar_target(
    loglike_by_metier_scenarios_outputs,
    generate_metier_disagregated_loglike_scenarios_outputs(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_closure_file)
      ),
      metiers_names,
      names_harbours_file,
      vessels_fishing_in_closures
    )
  ),

  tar_target(
    vmslike_scenario_baseline_sf,
    generate_vmslike_sf(
      readRDS(vmslike_baseline_file),
      spatial_grid_path
    )
  ),
  tar_target(
    vmslike_scenario_closure_sf,
    generate_vmslike_sf(
      readRDS(vmslike_closure_file),
      spatial_grid_path
    )
  ),

  ## Scenario figure/table objects ----
  tar_target(
    scenario_diff_maps,
    generate_scenario_diff_maps(
      vmslike_scenario_closure_sf,
      vmslike_scenario_baseline_sf,
      closure_areas_file,
      readRDS(mask_3rule_file),
      land_map_file,
      generate_harbors_oi,
      rule_3 = TRUE
    )
  ),
  tar_target(
    gradient_fe_plots,
    generate_gradient_fe_plots(
      vmslike_scenario_baseline_sf,
      vmslike_scenario_closure_sf,
      closure_areas_file,
      land_map_file
    )
  ),
  tar_target(
    detail_spatial_diff_with_gradient,
    generate_detail_spatial_diff_with_gradient(
      scenario_diff_maps,
      gradient_fe_plots
    )
  ),

  tar_target(
    scenario_summary_table,
    generate_scenario_summary_table(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_closure_file)
      )
    )
  ),

  tar_target(
    metier_change_report_table,
    generate_change_report_table_disaggregated(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "metier"
    )
  ),
  tar_target(
    metier_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "metier",
      palette = direction_palette
    )
  ),
  tar_target(
    harbour_change_report_table,
    generate_change_report_table_disaggregated(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "harbour"
    )
  ),
  tar_target(
    harbour_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "harbour",
      palette = direction_palette
    )
  ),
  # By state of the harbour (WA / OR / CA)
  tar_target(
    state_change_report_table,
    generate_change_report_table_disaggregated(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "state"
    )
  ),
  tar_target(
    state_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "state",
      palette = direction_palette
    )
  ),
  tar_target(
    lease_vessel_change_report_table,
    generate_change_report_table_disaggregated(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "lease_vessel"
    )
  ),
  tar_target(
    lease_vessel_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "lease_vessel",
      palette = direction_palette
    )
  ),
  tar_target(
    which_lease_change_report_table,
    generate_change_report_table_disaggregated(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "which_lease"
    )
  ),
  tar_target(
    which_lease_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_scenarios_outputs,
      grouping_by = "which_lease",
      palette = direction_palette
    )
  ),

  # --------------------------------------------------------------------------
  # No-closure-diffusion (nodiff) scenarios
  # --------------------------------------------------------------------------
  # The no-closure-diffusion run has no baseline of its own: we reuse
  # vmslike_baseline_file / loglike_baseline_file from above and only need
  # file targets for its closure.
  tar_target(
    vmslike_nodiff_closure_file,
    processed_output(
      "westcoast_scenario_nodiff", "closure", "vmslike_nodiff_closure.rds"
    ),
    format = "file"
  ),
  tar_target(
    loglike_nodiff_closure_file,
    processed_output(
      "westcoast_scenario_nodiff", "closure", "loglike_nodiff_closure.rds"
    ),
    format = "file"
  ),
  tar_target(
    names_harbours_file_nodiff_scenario,
    displace_input_file("westcoast_scenario_nodiff", "harboursspe", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names_nodiff_scenario,
    read.table(
      displace_input_file("westcoast_scenario_nodiff", "metiersspe", "metier_names.dat"),
      header = TRUE
    )
  ),

  tar_target(
    vessels_fishing_in_closures_nodiff_scenario,
    select_vessels_fishing_in_closures(
      list(
        baseline = readRDS(vmslike_baseline_file),
        closure = readRDS(vmslike_nodiff_closure_file)
      ),
      closure_areas_file
    )
  ),
  tar_target(
    loglike_by_metier_nodiff_scenarios_outputs,
    generate_metier_disagregated_loglike_scenarios_outputs(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_nodiff_closure_file)
      ),
      metiers_names_nodiff_scenario,
      names_harbours_file_nodiff_scenario,
      vessels_fishing_in_closures_nodiff_scenario
    )
  ),

  tar_target(
    vmslike_nodiff_scenario_baseline_sf,
    generate_vmslike_sf(
      readRDS(vmslike_baseline_file),
      spatial_grid_path
    )
  ),
  tar_target(
    vmslike_nodiff_scenario_closure_sf,
    generate_vmslike_sf(
      readRDS(vmslike_nodiff_closure_file),
      spatial_grid_path
    )
  ),

  tar_target(
    nodiff_scenario_diff_maps,
    generate_scenario_diff_maps(
      vmslike_nodiff_scenario_closure_sf,
      vmslike_nodiff_scenario_baseline_sf,
      closure_areas_file,
      readRDS(mask_3rule_file),
      land_map_file,
      generate_harbors_oi,
      rule_3 = TRUE
    )
  ),
  tar_target(
    nodiff_gradient_fe_plots,
    generate_gradient_fe_plots(
      vmslike_nodiff_scenario_baseline_sf,
      vmslike_nodiff_scenario_closure_sf,
      closure_areas_file,
      land_map_file
    )
  ),
  tar_target(
    detail_nodiff_spatial_diff_with_gradient_humboldt,
    generate_detail_spatial_diff_with_gradient_humboldt(
      nodiff_scenario_diff_maps,
      nodiff_gradient_fe_plots,
      gradient_fe_plots
    )
  ),
  tar_target(
    nodiff_scenario_summary_table,
    generate_scenario_summary_table(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_nodiff_closure_file)
      ),
      paired = FALSE
    )
  ),
  tar_target(
    nodiff_metier_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_nodiff_scenarios_outputs,
      grouping_by = "metier",
      paired = FALSE,
      palette = direction_palette
    )
  ),
  tar_target(
    nodiff_harbour_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_nodiff_scenarios_outputs,
      grouping_by = "harbour",
      paired = FALSE,
      palette = direction_palette
    )
  ),
  tar_target(
    nodiff_state_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_nodiff_scenarios_outputs,
      grouping_by = "state",
      paired = FALSE,
      palette = direction_palette
    )
  ),
  tar_target(
    nodiff_which_lease_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_nodiff_scenarios_outputs,
      grouping_by = "which_lease",
      paired = FALSE,
      palette = direction_palette
    )
  ),

  # Combined change-report table for the Humboldt vessel group: BAU vs the
  # movement closure and the no-closure-diffusion closure side-by-side.
  # Exported as CSV inside export_nodiff_scenario_tables_csv below.
  tar_target(
    humboldt_combined_change_table,
    generate_humboldt_combined_change_table(
      which_lease_change_report_table,
      nodiff_which_lease_change_report_table_boxplot,
      lease_area = "Humboldt"
    )
  ),

  # --------------------------------------------------------------------------
  # Cross-scenario comparisons
  # --------------------------------------------------------------------------
  tar_target(
    scenario_summary_slope_plot,
    generate_scenario_summary_slope_plot(
      list(
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_closure_file)
        ),
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_nodiff_closure_file)
        )
      ),
      run_labels = c("Closure with\nexchange", "Closure with\nno-exchange"),
      paired = FALSE,
      test_method = "ttest",
      p_adjust_method = "BY",
      palette = direction_palette
    )
  ),
  tar_target(
    lease_contribution_table,
    generate_lease_contribution_table(
      readRDS(vmslike_baseline_file),
      readRDS(loglike_baseline_file),
      names_harbours_file,
      closure_areas_file
    )
  ),

  # Popnodes (popnodes_inc, written at steps 26281 and 70129): one
  # data.table per (run, scenario). The two runs share a baseline, so there
  # are three files (baseline + two closures).
  tar_target(
    popnodes_baseline_file,
    processed_output("westcoast_scenario", "baseline", "popnodes_baseline.rds"),
    format = "file"
  ),
  tar_target(
    popnodes_closure_file,
    processed_output("westcoast_scenario", "closure", "popnodes_closure.rds"),
    format = "file"
  ),
  tar_target(
    popnodes_nodiff_closure_file,
    processed_output(
      "westcoast_scenario_nodiff", "closure", "popnodes_nodiff_closure.rds"
    ),
    format = "file"
  ),
  # Starting abundance by stock and size group of the scenario runs (the
  # no-closure-diffusion run has the same file)
  tar_target(
    stock_abundances_file,
    file.path(
      displace_raw_inputs_path, "POPULATIONS", "Stock_abundances_at_szgroup.csv"
    ),
    format = "file"
  ),
  tar_target(
    abundance_change_comparison_plots,
    {
      # Build the keyed list expected by generate_abundance_change_comparison
      # ("<run_version>|<scenario>"). The shared baseline .rds is reused
      # under both run-version keys.
      run_a <- "westcoast_scenario"
      run_b <- "westcoast_scenario_nodiff"
      baseline_dt <- readRDS(popnodes_baseline_file)
      popnodes_outputs <- list(
        baseline_dt,
        readRDS(popnodes_closure_file),
        baseline_dt,
        readRDS(popnodes_nodiff_closure_file)
      )
      names(popnodes_outputs) <- c(
        paste(run_a, "baseline", sep = "|"),
        paste(run_a, "closure", sep = "|"),
        paste(run_b, "baseline", sep = "|"),
        paste(run_b, "closure", sep = "|")
      )
      generate_abundance_change_comparison(
        species_distribution = species_distribution,
        closure_areas_file = closure_areas_file,
        popnodes_outputs = popnodes_outputs,
        stock_abundances_file = stock_abundances_file,
        run_version_a = run_a,
        run_version_b = run_b,
        popnodes_metric = "N0"
      )
    }
  ),

  # --------------------------------------------------------------------------
  # Exports
  # --------------------------------------------------------------------------
  tar_target(
    export_figures,
    export_plots(
      list(
        list(
          file = "fig-fit_plots.png",
          plot = fig1_fit_plots,
          w = 12,
          h = 4.5
        ),
        list(
          file = "fig-spatial_validation.png",
          plot = fig2_spatial_validation$spatial_validation_figure,
          w = 10,
          h = 6
        ),
        list(
          file = "fig-spatial_diff_validation.png",
          plot = figS1_spatial_diff_validation,
          w = 5,
          h = 8
        ),
        list(file = "fig-ssb_fit_plot.png", plot = ssb_fit_plot, w = 6, h = 5),
        list(
          file = "fig-detail_spatial_diff_with_gradient.png",
          plot = detail_spatial_diff_with_gradient,
          w = 12,
          h = 8
        ),
        list(
          file = "fig-scenario_diff_map.png",
          plot = scenario_diff_maps$full_spatial_diff_figure,
          w = 5,
          h = 8
        ),
        list(
          file = "fig-harbour_change_report_table_boxplot.png",
          plot = harbour_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-state_change_report_table_boxplot.png",
          plot = state_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-metier_change_report_table_boxplot.png",
          plot = metier_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-lease_vessel_change_report_table_boxplot.png",
          plot = lease_vessel_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-which_lease_change_report_table_boxplot.png",
          plot = which_lease_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-fe_dts_trap_bia_significance_combined.png",
          plot = fe_dts_trap_bia_significance_combined,
          w = 10,
          h = 12
        ),
        list(
          file = "figS-lease_area_adjustments.png",
          plot = lease_area_adjustments_figure,
          w = 7,
          h = 7
        )
      ),
      out_dir = here::here("figures")
    )
  ),
  tar_target(
    export_nodiff_scenario_figures,
    export_plots(
      specs = list(
        list(
          file = "fig-detail_nodiff_spatial_diff_with_gradient_humboldt.png",
          plot = detail_nodiff_spatial_diff_with_gradient_humboldt,
          w = 10,
          h = 5
        ),
        list(
          file = "fig-nodiff_metier_change_report_table_boxplot.png",
          plot = nodiff_metier_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-nodiff_harbour_change_report_table_boxplot.png",
          plot = nodiff_harbour_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-nodiff_state_change_report_table_boxplot.png",
          plot = nodiff_state_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-nodiff_which_lease_change_report_table_boxplot.png",
          plot = nodiff_which_lease_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-comparison_slope_scenario_vs_nodiff_scenario.png",
          plot = scenario_summary_slope_plot$slope_plot,
          w = 8,
          h = 5
        ),
        list(
          file = "fig-abundance_closure_effect_scenario_vs_nodiff_scenario.png",
          plot = abundance_change_comparison_plots$combined,
          w = 10,
          h = 4
        )
      ),
      out_dir = here::here("figures", "movement_scenarios")
    )
  ),

  tar_target(
    export_tables_csv,
    {
      fwla <- readRDS(fishing_within_leases_assessment_file)
      pg <- readRDS(port_grouping_file)
      export_tables_to_csv(
        named_tables = list(
          "scenario_summary_table" = scenario_summary_table |>
            dplyr::select(
              metric,
              mean_baseline,
              mean_closure,
              percent_diff_pm,
              method
            ),
          "metier_change_report_table" = metier_change_report_table$all_table |>
            dplyr::mutate(
              method = metier_change_report_table$test_results$method[1]
            ),
          "harbour_change_report_table" = harbour_change_report_table$all_table |>
            dplyr::mutate(
              method = harbour_change_report_table$test_results$method[1]
            ),
          "state_change_report_table" = state_change_report_table$all_table |>
            dplyr::mutate(
              method = state_change_report_table$test_results$method[1]
            ),
          "lease_vessel_change_report_table" = lease_vessel_change_report_table$all_table |>
            dplyr::mutate(
              method = lease_vessel_change_report_table$test_results$method[1]
            ),
          "which_lease_change_report_table" = which_lease_change_report_table$all_table |>
            dplyr::mutate(
              method = which_lease_change_report_table$test_results$method[1]
            ),
          "validation_summary_table" = tbl1_validation_summary$summary_table_df |>
            dplyr::filter(!grepl("\\(loglike\\)", Metric)),
          "lease_fe_summary" = tbl2_lease_fe_summary |>
            dplyr::select(-Difference),
          "top_species_in_leases" = fwla$top_species_in_leases |>
            dplyr::filter(pct_cumsum <= 99),
          "top_species_in_humboldt" = fwla$top_species_in_humboldt |>
            dplyr::filter(pct_cumsum <= 99),
          "top_species_in_morrobay" = fwla$top_species_in_morrobay |>
            dplyr::filter(pct_cumsum <= 99),
          "dts_port_summary" = pg$dts_port_summary_99_csv |>
            dplyr::select(-rev),
          "port_crosswalk" = pg$port_xwalk_df |>
            dplyr::select(portname, type, primary_port_name),
          "metier_gear_classification" = metier_gear_classification_table
        ),
        out_dir = here::here("tables")
      )
    }
  ),
  tar_target(
    export_nodiff_scenario_tables_csv,
    export_tables_to_csv(
      named_tables = list(
        "nodiff_scenario_summary_table" = nodiff_scenario_summary_table |>
          dplyr::select(
            metric,
            mean_baseline,
            mean_closure,
            percent_diff_pm,
            method
          ),
        "nodiff_metier_change_report_table" = nodiff_metier_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = nodiff_metier_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "nodiff_harbour_change_report_table" = nodiff_harbour_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = nodiff_harbour_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "nodiff_state_change_report_table" = nodiff_state_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = nodiff_state_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "nodiff_which_lease_change_report_table" = nodiff_which_lease_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = nodiff_which_lease_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "humboldt_combined_change_table" = humboldt_combined_change_table
      ),
      out_dir = here::here("tables", "movement_scenarios")
    )
  ),

  tar_target(
    export_lease_contribution_table,
    export_tables_to_csv(
      named_tables = list(
        "lease_contribution_table" = lease_contribution_table
      ),
      out_dir = here::here("tables")
    )
  ),

  ## Whale Feeding BIA (Area_Type == "Feeding", ImportScor == 3) significance
  ## analysis for dts_trap

  tar_target(
    bia_shapefile,
    # NOAA Biologically Important Areas, West Coast (BIA II; public download,
    # as in the California paper)
    file.path("data", "BIA_II_WC", "WC_WGS84.shp"),
    format = "file"
  ),

  tar_target(
    leaseblock_vmslike_fe_dts_trap_persim_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping_persim(
      readRDS(vmslike_baseline_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "metier",
      metier_filter = "dts_trap"
    )
  ),

  tar_target(
    leaseblock_vmslike_fe_dts_trap_persim_closure,
    calculate_leaseblock_vmslike_fe_by_grouping_persim(
      readRDS(vmslike_closure_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "metier",
      metier_filter = "dts_trap"
    )
  ),

  tar_target(
    fe_dts_trap_bia_significance_maps,
    generate_fe_significance_bia_maps(
      leaseblock_vmslike_fe_dts_trap_persim_closure,
      leaseblock_vmslike_fe_dts_trap_persim_baseline,
      bia_shapefile,
      readRDS(mask_3rule_file),
      general_directories_for_study_area,
      rule_3 = TRUE,
      grouping_by = "metier",
      # Set bia_area_type / bia_import_score to NULL to drop that filter.
      bia_area_type = NULL,
      bia_import_score = 3
    )
  ),
  tar_target(
    fe_dts_trap_bia_significance_boxplot,
    generate_fe_significance_bia_boxplot(
      leaseblock_vmslike_fe_dts_trap_persim_closure,
      leaseblock_vmslike_fe_dts_trap_persim_baseline,
      bia_shapefile,
      closure_areas_file,
      general_directories_for_study_area,
      exclude_closure_areas = FALSE,
      # Set bia_area_type / bia_import_score to NULL to drop that filter.
      bia_area_type = NULL,
      bia_import_score = 3,
      paired = FALSE,
      test_method = "ttest",
      palette = direction_palette
    )
  ),

  # Combined figure: BIA significance maps (A) stacked over the per-whale
  # boxplot (B). Inline assembly using patchwork.
  tar_target(
    fe_dts_trap_bia_significance_combined,
    patchwork::wrap_plots(
      fe_dts_trap_bia_significance_maps,
      fe_dts_trap_bia_significance_boxplot$plot,
      ncol = 1,
      heights = c(1.4, 1)
    ) +
      patchwork::plot_annotation(
        tag_levels = "A",
        theme = ggplot2::theme(
          plot.tag = ggplot2::element_text(size = 14, face = "bold")
        )
      )
  )
)
