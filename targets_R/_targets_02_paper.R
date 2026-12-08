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
tar_source("r/functions_supplement.R")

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

# ---- Outputs: files, not objects ---------------------------------------------
# The targets store keeps paths only (format = "file"), never the objects: a
# figure or table object carries the data it was built from (ggplots of ~1 GB
# each), and a full run filled the home quota (2026-11-03). So:
#  - a figure or table target writes its PNG or CSV (figures/, tables/) and
#    returns the path;
#  - a large intermediate object read by later targets is saved as .rds in
#    Nextcloud (paper_processed_outputs_dir, r/config.R) and its target returns
#    the path; the targets that use it read it with readRDS().

# Writes `plot` to <out_dir>/<file> (export_plots) and returns the path
save_figure <- function(plot, file, w, h, out_dir = "figures") {
  export_plots(list(list(file = file, plot = plot, w = w, h = h)), out_dir = out_dir)
  file.path(out_dir, file)
}
# Writes each table to <out_dir>/tbl-<name>.csv, or <name>.csv when the name
# already starts with "tbl" (manuscript tables: tbl1-..., tblS1-...;
# export_tables_to_csv), and
# returns the paths
save_tables <- function(named_tables, out_dir = "tables") {
  export_tables_to_csv(named_tables, out_dir = out_dir)
}
# all_table of a change-report table or boxplot, with its test method
change_table <- function(x) {
  x$all_table |> dplyr::mutate(method = x$test_results$method[1])
}
# Saves `x` as <paper_processed_outputs_dir>/<name>.rds and returns the path
save_paper_output <- function(x, name) {
  dir.create(paper_processed_outputs_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(paper_processed_outputs_dir, paste0(name, ".rds"))
  saveRDS(x, path)
  path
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
# the recorded size, the runs of an application have the same replicates, and
# every run has the same DISPLACE build.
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
  # Replicates must match within an application (baseline and closure of
  # westcoast_scenario); applications may differ (e.g. 75 vs 50 replicates).
  n_rep <- tapply(m$replicates, m$application, function(x) length(unique(x)))
  if (any(n_rep != 1)) {
    stop("The runs of an application differ in replicates: ",
         paste(names(n_rep)[n_rep != 1], collapse = ", "), call. = FALSE)
  }
  if (length(unique(m$displace_sha)) != 1) {
    stop("The runs differ in DISPLACE build", call. = FALSE)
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
  # (generate_scenario_summary_slope_plot). Edit here to restyle all of them
  # at once.
  tar_target(
    direction_palette,
    list(
      positive = list(color = "#2166AC", alpha = 0.20),
      negative = list(color = "#bb4949", alpha = 0.45)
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
    save_tables(list(
      "tblS13-metier_gear_classification" =
        generate_metier_gear_classification_table(gear_classification_file)
    )),
    format = "file"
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
    save_figure(
      generate_lease_area_adjustments_figure(
        lease_area_versions_file,
        general_directories_for_study_area,
        generate_harbors_oi,
        readRDS(dis_grap_shp_file)$dis_graph_area_sf
      ),
      "fig1-lease_area_adjustments.png", w = 7.6, h = 7
    ),
    format = "file"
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

  ## Validation figures and tables ----
  tar_target(
    tbl1_validation_summary,
    save_tables(list(
      "tblS6-validation_summary_table" = generate_validation_summary_table(
        readRDS(loglike_validation_output_file),
        readRDS(vmslike_validation_output_file),
        obs_validation_metrics,
        conf_level = 0.95,
        normality_alpha = 0.05,
        include_normality_p = FALSE
      )$summary_table_df |>
        dplyr::filter(!grepl("\\(loglike\\)", Metric)) |>
        # Source tag of the kept rows, not shown in the paper
        dplyr::mutate(Metric = sub(" \\(vmslike\\)", "", Metric))
    )),
    format = "file"
  ),
  tar_target(
    tbl2_lease_fe_summary,
    save_tables(list(
      "tblS7-lease_fe_summary" = assess_fe_within_closures(
        readRDS(vmslike_validation_output_file),
        obs_lease_fe,
        closure_areas_file
      ) |>
        dplyr::select(-Difference)
    )),
    format = "file"
  ),
  tar_target(
    fig1_fit_plots,
    save_figure(
      generate_validation_fit_plots(
        readRDS(loglike_validation_output_file),
        readRDS(vmslike_validation_output_file),
        obs_effort_by_VesselId,
        obs_landings_by_VesselId,
        obs_landings_by_species,
        explicit_sp = c('sablefish', 'dover', 'thornyhead')
      ),
      "fig2-fit_plots.png", w = 12, h = 4.5
    ),
    format = "file"
  ),
  # Simulated effort per grid cell and replicate (intermediate, Nextcloud)
  tar_target(
    vmslike_validation_sf_file,
    save_paper_output(
      generate_vmslike_sf(
        readRDS(vmslike_validation_output_file),
        spatial_grid_path
      ),
      "vmslike_validation_sf"
    ),
    format = "file"
  ),
  tar_target(
    fig2_spatial_validation,
    save_figure(
      generate_spatial_fe_validation(
        readRDS(vmslike_validation_sf_file),
        vms_cumtime_leaseblock_vessel,
        spatial_grid_path,
        readRDS(mask_3rule_file),
        closure_areas_file,
        generate_harbors_oi,
        fe_variable = "fe_cumT",
        rule_3 = TRUE,
        break_type = "quantile",
        prob_method = "norm"
      )$spatial_validation_figure,
      "fig3-spatial_validation.png", w = 12, h = 6
    ),
    format = "file"
  ),
  tar_target(
    figS1_spatial_diff_validation,
    save_figure(
      generate_validation_fe_differences_map(
        readRDS(vmslike_validation_sf_file),
        vms_cumtime_leaseblock_vessel,
        spatial_grid_path,
        readRDS(mask_3rule_file),
        closure_areas_file,
        generate_harbors_oi,
        fe_variable = "fe_cumT",
        rule_3 = TRUE,
        break_type = "quantile",
        prob_method = "norm"
      ),
      "figS8-spatial_diff_validation.png", w = 5, h = 8
    ),
    format = "file"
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
    save_figure(
      generate_ssb_fit_plot(
        stock_assessment_data_folder,
        readRDS(popstats_validation_file),
        pop_prop_ca
      ),
      "figS7-ssb_fit_plot.png", w = 6, h = 5
    ),
    format = "file"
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
  # Loglike by metier, harbour, state and lease group (intermediate, Nextcloud)
  tar_target(
    loglike_by_metier_scenarios_outputs_file,
    save_paper_output(
      generate_metier_disagregated_loglike_scenarios_outputs(
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_closure_file)
        ),
        metiers_names,
        names_harbours_file,
        vessels_fishing_in_closures
      ),
      "loglike_by_metier_scenarios_outputs"
    ),
    format = "file"
  ),

  # Simulated effort per grid cell and replicate (intermediates, Nextcloud).
  # The baseline grid is also the no-closure-diffusion run's baseline.
  tar_target(
    vmslike_scenario_baseline_sf_file,
    save_paper_output(
      generate_vmslike_sf(readRDS(vmslike_baseline_file), spatial_grid_path),
      "vmslike_scenario_baseline_sf"
    ),
    format = "file"
  ),
  tar_target(
    vmslike_scenario_closure_sf_file,
    save_paper_output(
      generate_vmslike_sf(readRDS(vmslike_closure_file), spatial_grid_path),
      "vmslike_scenario_closure_sf"
    ),
    format = "file"
  ),

  ## Scenario figures and tables ----
  # Effort-difference maps (full area and zoomed lease areas) and the effort
  # gradient around the leases, in one target: the detail figure combines the
  # two.
  tar_target(
    scenario_spatial_figures,
    {
      scenario_diff_maps <- generate_scenario_diff_maps(
        readRDS(vmslike_scenario_closure_sf_file),
        readRDS(vmslike_scenario_baseline_sf_file),
        closure_areas_file,
        readRDS(mask_3rule_file),
        land_map_file,
        generate_harbors_oi,
        rule_3 = TRUE
      )
      gradient_fe_plots <- generate_gradient_fe_plots(
        readRDS(vmslike_scenario_baseline_sf_file),
        readRDS(vmslike_scenario_closure_sf_file),
        closure_areas_file,
        land_map_file
      )
      c(
        save_figure(
          generate_detail_spatial_diff_with_gradient(scenario_diff_maps, gradient_fe_plots),
          "fig4-detail_spatial_diff_with_gradient.png", w = 12, h = 8
        ),
        save_figure(
          scenario_diff_maps$full_spatial_diff_figure,
          "figS9-scenario_diff_map.png", w = 5, h = 8
        )
      )
    },
    format = "file"
  ),
  # The Humboldt effort gradient of the scenario run (the data of its response
  # curve), the main curve of the no-closure-diffusion detail figure
  # (intermediate, Nextcloud; small)
  tar_target(
    gradient_humboldt_ref_file,
    save_paper_output(
      list(
        response_humboldt = list(
          data = generate_gradient_fe_plots(
            readRDS(vmslike_scenario_baseline_sf_file),
            readRDS(vmslike_scenario_closure_sf_file),
            closure_areas_file,
            land_map_file
          )$response_humboldt$data
        )
      ),
      "gradient_humboldt_ref"
    ),
    format = "file"
  ),

  tar_target(
    scenario_summary_table,
    save_tables(list(
      "tbl1-scenario_summary_table" = generate_scenario_summary_table(
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_closure_file)
        )
      ) |>
        dplyr::select(metric, mean_baseline, mean_closure, percent_diff_pm, method)
    )),
    format = "file"
  ),

  # Change-report tables (CSV) and boxplots (PNG) by metier, harbour, state
  # (WA / OR / CA) and lease group
  tar_target(
    metier_change_report_table,
    save_tables(list(
      "metier_change_report_table" = change_table(generate_change_report_table_disaggregated(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "metier"
      ))
    )),
    format = "file"
  ),
  tar_target(
    metier_change_report_table_boxplot,
    save_figure(
      generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "metier",
        palette = direction_palette
      )$change_plot,
      "fig5-metier_change_report_table_boxplot.png", w = 8, h = 12
    ),
    format = "file"
  ),
  tar_target(
    harbour_change_report_table,
    save_tables(list(
      "harbour_change_report_table" = change_table(generate_change_report_table_disaggregated(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "harbour"
      ))
    )),
    format = "file"
  ),
  tar_target(
    harbour_change_report_table_boxplot,
    save_figure(
      generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "harbour",
        palette = direction_palette
      )$change_plot,
      "fig6-harbour_change_report_table_boxplot.png", w = 8, h = 12
    ),
    format = "file"
  ),
  tar_target(
    state_change_report_table,
    save_tables(list(
      "state_change_report_table" = change_table(generate_change_report_table_disaggregated(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "state"
      ))
    )),
    format = "file"
  ),
  tar_target(
    state_change_report_table_boxplot,
    save_figure(
      generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "state",
        palette = direction_palette
      )$change_plot,
      "fig-state_change_report_table_boxplot.png", w = 8, h = 12
    ),
    format = "file"
  ),
  tar_target(
    lease_vessel_change_report_table,
    save_tables(list(
      "lease_vessel_change_report_table" = change_table(generate_change_report_table_disaggregated(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "lease_vessel"
      ))
    )),
    format = "file"
  ),
  tar_target(
    lease_vessel_change_report_table_boxplot,
    save_figure(
      generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "lease_vessel",
        palette = direction_palette
      )$change_plot,
      "figS11-lease_vessel_change_report_table_boxplot.png", w = 8, h = 12
    ),
    format = "file"
  ),
  tar_target(
    which_lease_change_report_table,
    save_tables(list(
      "which_lease_change_report_table" = change_table(generate_change_report_table_disaggregated(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "which_lease"
      ))
    )),
    format = "file"
  ),
  tar_target(
    which_lease_change_report_table_boxplot,
    save_figure(
      generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_scenarios_outputs_file),
        grouping_by = "which_lease",
        palette = direction_palette
      )$change_plot,
      "figS12-which_lease_change_report_table_boxplot.png", w = 8, h = 12
    ),
    format = "file"
  ),

  # --------------------------------------------------------------------------
  # No-closure-diffusion (nodiff) scenarios
  # --------------------------------------------------------------------------
  # The no-closure-diffusion run has no baseline of its own: we reuse
  # vmslike_baseline_file / loglike_baseline_file and the baseline effort grid
  # from above and only need file targets for its closure.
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
    loglike_by_metier_nodiff_scenarios_outputs_file,
    save_paper_output(
      generate_metier_disagregated_loglike_scenarios_outputs(
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_nodiff_closure_file)
        ),
        metiers_names_nodiff_scenario,
        names_harbours_file_nodiff_scenario,
        vessels_fishing_in_closures_nodiff_scenario
      ),
      "loglike_by_metier_nodiff_scenarios_outputs"
    ),
    format = "file"
  ),
  tar_target(
    vmslike_nodiff_scenario_closure_sf_file,
    save_paper_output(
      generate_vmslike_sf(readRDS(vmslike_nodiff_closure_file), spatial_grid_path),
      "vmslike_nodiff_scenario_closure_sf"
    ),
    format = "file"
  ),

  ## No-closure-diffusion figures and tables ----
  # Humboldt detail: no-exchange effort-difference map; gradient of the
  # scenario run (with exchange) with the no-exchange gradient overlaid
  tar_target(
    detail_nodiff_spatial_diff_with_gradient_humboldt,
    save_figure(
      generate_detail_spatial_diff_with_gradient_humboldt(
        generate_scenario_diff_maps(
          readRDS(vmslike_nodiff_scenario_closure_sf_file),
          readRDS(vmslike_scenario_baseline_sf_file),
          closure_areas_file,
          readRDS(mask_3rule_file),
          land_map_file,
          generate_harbors_oi,
          rule_3 = TRUE,
          diff_label = "no-exchange - BAU"
        ),
        # Main curve, with its confidence band: the scenario run (closure
        # with exchange)
        readRDS(gradient_humboldt_ref_file),
        # Overlaid in red: the no-closure-diffusion run (no-exchange)
        generate_gradient_fe_plots(
          readRDS(vmslike_scenario_baseline_sf_file),
          readRDS(vmslike_nodiff_scenario_closure_sf_file),
          closure_areas_file,
          land_map_file
        )
      ),
      "figS17-detail_nodiff_spatial_diff_with_gradient_humboldt.png", w = 10, h = 5,
      out_dir = file.path("figures", "movement_scenarios")
    ),
    format = "file"
  ),
  tar_target(
    nodiff_scenario_summary_table,
    save_tables(
      list(
        "tblS12-nodiff_scenario_summary_table" = generate_scenario_summary_table(
          list(
            baseline = readRDS(loglike_baseline_file),
            closure = readRDS(loglike_nodiff_closure_file)
          ),
          paired = FALSE
        ) |>
          dplyr::select(metric, mean_baseline, mean_closure, percent_diff_pm, method)
      ),
      out_dir = file.path("tables", "movement_scenarios")
    ),
    format = "file"
  ),
  # Change-report boxplots (PNG) and their tables (CSV), from the same object
  tar_target(
    nodiff_metier_change_report_table_boxplot,
    {
      x <- generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_nodiff_scenarios_outputs_file),
        grouping_by = "metier",
        paired = FALSE,
        palette = direction_palette,
        y_label = "Change (no-exchange vs baseline)"
      )
      c(
        save_figure(x$change_plot, "figS14-nodiff_metier_change_report_table_boxplot.png",
                    w = 8, h = 12, out_dir = file.path("figures", "movement_scenarios")),
        save_tables(list("nodiff_metier_change_report_table" = change_table(x)),
                    out_dir = file.path("tables", "movement_scenarios"))
      )
    },
    format = "file"
  ),
  tar_target(
    nodiff_harbour_change_report_table_boxplot,
    {
      x <- generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_nodiff_scenarios_outputs_file),
        grouping_by = "harbour",
        paired = FALSE,
        palette = direction_palette,
        y_label = "Change (no-exchange vs baseline)"
      )
      c(
        save_figure(x$change_plot, "figS15-nodiff_harbour_change_report_table_boxplot.png",
                    w = 8, h = 12, out_dir = file.path("figures", "movement_scenarios")),
        save_tables(list("nodiff_harbour_change_report_table" = change_table(x)),
                    out_dir = file.path("tables", "movement_scenarios"))
      )
    },
    format = "file"
  ),
  tar_target(
    nodiff_state_change_report_table_boxplot,
    {
      x <- generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_nodiff_scenarios_outputs_file),
        grouping_by = "state",
        paired = FALSE,
        palette = direction_palette,
        y_label = "Change (no-exchange vs baseline)"
      )
      c(
        save_figure(x$change_plot, "fig-nodiff_state_change_report_table_boxplot.png",
                    w = 8, h = 12, out_dir = file.path("figures", "movement_scenarios")),
        save_tables(list("nodiff_state_change_report_table" = change_table(x)),
                    out_dir = file.path("tables", "movement_scenarios"))
      )
    },
    format = "file"
  ),
  tar_target(
    nodiff_which_lease_change_report_table_boxplot,
    {
      x <- generate_change_report_table_disaggregated_boxplot(
        readRDS(loglike_by_metier_nodiff_scenarios_outputs_file),
        grouping_by = "which_lease",
        paired = FALSE,
        palette = direction_palette,
        y_label = "Change (no-exchange vs baseline)"
      )
      c(
        save_figure(x$change_plot, "figS16-nodiff_which_lease_change_report_table_boxplot.png",
                    w = 8, h = 12, out_dir = file.path("figures", "movement_scenarios")),
        save_tables(list("nodiff_which_lease_change_report_table" = change_table(x)),
                    out_dir = file.path("tables", "movement_scenarios"))
      )
    },
    format = "file"
  ),

  # Combined change-report table for the Humboldt vessel group: BAU vs the
  # movement closure and the no-closure-diffusion closure side-by-side, from
  # the two which-lease tables (CSV)
  tar_target(
    humboldt_combined_change_table,
    save_tables(
      list(
        "tblS11-humboldt_combined_change_table" = generate_humboldt_combined_change_table(
          list(all_table = readr::read_csv(which_lease_change_report_table, show_col_types = FALSE)),
          list(all_table = readr::read_csv(
            grep("\\.csv$", nodiff_which_lease_change_report_table_boxplot, value = TRUE),
            show_col_types = FALSE
          )),
          lease_area = "Humboldt"
        )
      ),
      out_dir = file.path("tables", "movement_scenarios")
    ),
    format = "file"
  ),

  # Tables S8 (metiers) and S10 (ports): % change relative to BAU of every
  # metric, with exchange (OWF) and without (no exchange) side by side, for
  # the groups with at least one significant change, from the change-report
  # tables (CSV)
  tar_target(
    significant_change_tables,
    save_tables(
      list(
        "tblS8-metier_significant_change_table" = generate_significant_change_table(
          metier_change_report_table,
          grep("\\.csv$", nodiff_metier_change_report_table_boxplot, value = TRUE),
          grouping_by = "metier"
        ),
        "tblS10-harbour_significant_change_table" = generate_significant_change_table(
          harbour_change_report_table,
          grep("\\.csv$", nodiff_harbour_change_report_table_boxplot, value = TRUE),
          grouping_by = "harbour"
        )
      ),
      out_dir = file.path("tables", "movement_scenarios")
    ),
    format = "file"
  ),

  # --------------------------------------------------------------------------
  # Cross-scenario comparisons
  # --------------------------------------------------------------------------
  tar_target(
    scenario_summary_slope_plot,
    save_figure(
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
      )$slope_plot,
      "fig-comparison_slope_scenario_vs_nodiff_scenario.png", w = 8, h = 5,
      out_dir = file.path("figures", "movement_scenarios")
    ),
    format = "file"
  ),
  # Figure 7 for the vessels landing in Eureka, from the two port change
  # tables (with exchange, no-exchange)
  tar_target(
    eureka_slope_plot,
    save_figure(
      generate_port_slope_plot(
        harbour_change_report_table,
        grep("\\.csv$", nodiff_harbour_change_report_table_boxplot, value = TRUE),
        port = "EUREKA",
        palette = direction_palette
      ),
      "fig7-eureka_comparison_slope_scenario_vs_nodiff_scenario.png", w = 8, h = 4.5,
      out_dir = file.path("figures", "movement_scenarios")
    ),
    format = "file"
  ),
  tar_target(
    lease_contribution_table,
    save_tables(list(
      "tblS9-lease_contribution_table" = generate_lease_contribution_table(
        readRDS(vmslike_baseline_file),
        readRDS(loglike_baseline_file),
        names_harbours_file,
        closure_areas_file
      )
    )),
    format = "file"
  ),
  # Where vessels' landings (catch) move between ports under the closure, by
  # vessel group (Sankey)
  tar_target(
    port_transfers_sankey_catch_all,
    save_figure(
      generate_port_transfer_sankey(
        readRDS(loglike_baseline_file),
        readRDS(loglike_closure_file),
        vessels_fishing_in_closures,
        names_harbours_file,
        min_flow = 1
      ),
      "fig-port_transfers_sankey_catch_all.png", w = 9, h = 10
    ),
    format = "file"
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
      save_figure(
        generate_abundance_change_comparison(
          species_distribution = species_distribution,
          closure_areas_file = closure_areas_file,
          popnodes_outputs = popnodes_outputs,
          stock_abundances_file = stock_abundances_file,
          run_version_a = run_a,
          run_version_b = run_b,
          popnodes_metric = "N0"
        )$combined,
        "figS13-abundance_closure_effect_scenario_vs_nodiff_scenario.png", w = 10, h = 4,
        out_dir = file.path("figures", "movement_scenarios")
      )
    },
    format = "file"
  ),

  # --------------------------------------------------------------------------
  # Tables from the analysis repo's data processing
  # --------------------------------------------------------------------------
  tar_target(
    data_processing_tables,
    {
      fwla <- readRDS(fishing_within_leases_assessment_file)
      pg <- readRDS(port_grouping_file)
      save_tables(list(
        # Species and port names in title case (DOVER SOLE -> Dover Sole)
        "tblS1-top_species_in_leases" = fwla$top_species_in_leases |>
          dplyr::filter(pct_cumsum <= 99) |>
          dplyr::mutate(species = stringr::str_to_title(species)),
        "top_species_in_humboldt" = fwla$top_species_in_humboldt |>
          dplyr::filter(pct_cumsum <= 99),
        "top_species_in_morrobay" = fwla$top_species_in_morrobay |>
          dplyr::filter(pct_cumsum <= 99),
        # PacFIN port names in title case, with port_label()'s spelling
        # fixes (LAPUSH -> La Push, ...)
        "tblS2-dts_port_summary" = pg$dts_port_summary_99_csv |>
          dplyr::select(-rev) |>
          dplyr::mutate(PortName = port_label(PortName)),
        "tblS3-port_crosswalk" = pg$port_xwalk_df |>
          dplyr::select(portname, type, primary_port_name) |>
          dplyr::mutate(dplyr::across(
            c(portname, primary_port_name),
            port_label
          ))
      ))
    },
    format = "file"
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

  # dts_trap effort per grid cell and replicate (intermediates, Nextcloud)
  tar_target(
    leaseblock_vmslike_fe_dts_trap_persim_baseline_file,
    save_paper_output(
      calculate_leaseblock_vmslike_fe_by_grouping_persim(
        readRDS(vmslike_baseline_file),
        readRDS(loglike_by_metier_scenarios_outputs_file),
        spatial_grid_path,
        scenario = "baseline",
        grouping_by = "metier",
        metier_filter = "dts_trap"
      ),
      "leaseblock_vmslike_fe_dts_trap_persim_baseline"
    ),
    format = "file"
  ),
  tar_target(
    leaseblock_vmslike_fe_dts_trap_persim_closure_file,
    save_paper_output(
      calculate_leaseblock_vmslike_fe_by_grouping_persim(
        readRDS(vmslike_closure_file),
        readRDS(loglike_by_metier_scenarios_outputs_file),
        spatial_grid_path,
        scenario = "closure",
        grouping_by = "metier",
        metier_filter = "dts_trap"
      ),
      "leaseblock_vmslike_fe_dts_trap_persim_closure"
    ),
    format = "file"
  ),

  # Combined figure: BIA significance maps (A) stacked over the per-whale
  # boxplot (B), assembled with patchwork
  tar_target(
    fe_dts_trap_bia_significance_combined,
    {
      fe_closure <- readRDS(leaseblock_vmslike_fe_dts_trap_persim_closure_file)
      fe_baseline <- readRDS(leaseblock_vmslike_fe_dts_trap_persim_baseline_file)
      maps <- generate_fe_significance_bia_maps(
        fe_closure,
        fe_baseline,
        bia_shapefile,
        readRDS(mask_3rule_file),
        general_directories_for_study_area,
        closure_areas_file,
        rule_3 = TRUE,
        grouping_by = "metier",
        # Set bia_area_type / bia_import_score to NULL to drop that filter.
        bia_area_type = NULL,
        bia_import_score = 3
      )
      boxplot <- generate_fe_significance_bia_boxplot(
        fe_closure,
        fe_baseline,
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
      save_figure(
        # One layout for the two maps (A, B) and the boxplot (C): nested in
        # a patchwork of their own, the fixed-aspect maps did not fill their
        # row. Maps given more height (was 1.4:1 at h = 12) so they print
        # larger; tags drawn inside each panel's top-left corner, so they take
        # no row of their own above the legends
        patchwork::wrap_plots(
          A = maps[[1]], B = maps[[2]], C = boxplot$plot,
          design = "AB\nCC", heights = c(3.2, 1)
        ) +
          patchwork::plot_annotation(tag_levels = "A") &
          ggplot2::theme(
            plot.tag = ggplot2::element_text(size = 14, face = "bold"),
            plot.tag.position = c(0, 1),
            plot.tag.location = "plot"
          ),
        "figS10-fe_dts_trap_bia_significance_combined.png", w = 10, h = 13
      )
    },
    format = "file"
  ),

  # --------------------------------------------------------------------------
  # Supplementary figures and tables from the model inputs
  # --------------------------------------------------------------------------
  # Ported from the analysis repo (r/functions_supplement.R); they used to be
  # copied from its figures/other and tables/other.

  ## Population parameters: Figs S5, S18-S20, S22-S24, Tables S15-S19 ----
  # Stock-assessment parameters (public; data/populations, as in the analysis
  # repo)
  tar_target(
    stock_assessment_parameter_files,
    list.files(
      file.path("data", "populations", "stock_assessment_parameters"),
      pattern = "\\.(Rds|csv)$",
      full.names = TRUE
    ),
    format = "file"
  ),
  tar_target(
    population_parameter_figures_tables,
    {
      # The ported function writes its own file names; it draws into
      # temporary folders and the files are copied to the manuscript numbers
      fig_dir <- tempfile("pop_figs_")
      table_dir <- tempfile("pop_tables_")
      calculate_bio_params_and_generate_figures(
        pop_data_dir = dirname(stock_assessment_parameter_files[1]),
        fig_dir = fig_dir,
        table_dir = table_dir,
        # Share of each stock inside the modelled area: the whole west coast
        # is modelled, so 1 (no scaling), as the analysis repo does for
        # study_area "west_coast"
        pop_prop_ca = data.frame(
          spp = dts_explicit_codes()[order(dts_name_from_code(dts_explicit_codes()))],
          prop_ca = 1
        ),
        dpi = 600
      )
      out <- c(
        "fig-dts_fleet_selectivity_length.png" = "figures/figS5-dts_fleet_selectivity_length.png",
        "fig-dts_growth_relationship.png" = "figures/figS18-dts_growth_relationship.png",
        "fig-dts_length_weight_relationship.png" = "figures/figS19-dts_length_weight_relationship.png",
        "fig-dts_maturity_ogives.png" = "figures/figS20-dts_maturity_ogives.png",
        "fig-dts_ssb_time_series.png" = "figures/figS21-dts_ssb_time_series.png",
        "fig-dts_number_at_length.png" = "figures/figS22-dts_number_at_length.png",
        "fig-dts_stock_recruit_curves.png" = "figures/figS23-dts_stock_recruit_curves.png",
        "tbl-dts_growth_parameters.csv" = "tables/tblS15-dts_growth_parameters.csv",
        "tbl-dts_lw_parameters.csv" = "tables/tblS16-dts_lw_parameters.csv",
        "tbl-dts_maturity_parameters.csv" = "tables/tblS17-dts_maturity_parameters.csv",
        "tbl-dts_natural_mortality.csv" = "tables/tblS18-dts_natural_mortality.csv",
        "tbl-dts_stock_recruit_parameters.csv" = "tables/tblS19-dts_stock_recruit_parameters.csv"
      )
      src <- ifelse(
        grepl("\\.png$", names(out)),
        file.path(fig_dir, names(out)),
        file.path(table_dir, names(out))
      )
      stopifnot(all(file.copy(src, out, overwrite = TRUE)))
      unname(out)
    },
    format = "file"
  ),

  ## Fleet selectivity of each metier: Table S14 ----
  tar_target(
    metier_selectivity_fleet_table,
    save_tables(list(
      "tblS14-metier_selectivity_fleets" = generate_metier_selectivity_fleet_table(
        grep("DTS_fleet_selectivity\\.Rds$", stock_assessment_parameter_files, value = TRUE)
      )
    )),
    format = "file"
  ),

  ## Numbers quoted in the text ----
  # From the PacFIN fish tickets (Nextcloud, see fish_tickets_file below):
  # shares of DTS catch by type of fishing (Section 2.2), minor-metier numbers
  # (S3) and the DTS share of groundfish revenue (abstract, introduction).
  # Ported from the analysis repo's fisheries pipeline.
  tar_target(
    dts_vessel_selection_file,
    data_processing_file("dts_vessel_selection_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    dts_other_metier_summary,
    summarize_dts_other_metier(
      readRDS(fish_tickets_file),
      dts_event_threshold = dts_definition$event_threshold,
      dts_vessel_threshold = dts_definition$vessel_threshold,
      gear_classification_path = gear_classification_file
    )
  ),
  tar_target(
    dts_catch_numbers_tables,
    {
      x <- compute_dts_paragraph_numbers(
        dts_other_metier_summary,
        readRDS(dts_vessel_selection_file),
        readRDS(fish_tickets_file)
      )
      save_tables(list(
        "dts_catch_by_fishing_type" = x$main_text,
        "dts_minor_metier_numbers" = x$supplement
      ))
    },
    format = "file"
  ),
  tar_target(
    groundfish_revenue_share_table,
    save_tables(list(
      "groundfish_revenue_shares" =
        generate_groundfish_revenue_shares(readRDS(fish_tickets_file))$summary
    )),
    format = "file"
  ),
  # Vessels and trips at each step of the fleet selection, written by the
  # analysis repo's fisheries pipeline into the DISPLACE inputs (Nextcloud)
  tar_target(
    model_selection_counts_file,
    file.path(
      displace_inputs_dir, "DISPLACE_raw_inputs", "westcoast_validation",
      "FISHERIES", "model_selection_counts.csv"
    ),
    format = "file"
  ),
  tar_target(
    model_selection_counts_table,
    save_tables(list(
      "model_selection_counts" =
        readr::read_csv(model_selection_counts_file, show_col_types = FALSE)
    )),
    format = "file"
  ),
  # Fuel price used in the simulations: one price for every harbour
  # (fuel_price_liter of the vessel table in the DISPLACE inputs, written by
  # the analysis repo's fisheries pipeline: mean EFIN quote over the model's
  # harbours, 2023 USD, plus the 8.5% fuel tax). The pre-tax values are
  # derived with the same tax and the US gallon (3.78541 l).
  tar_target(
    vessels_specifications_input_file,
    file.path(
      displace_inputs_dir, "DISPLACE_raw_inputs", "westcoast_validation",
      "FISHERIES", "vessels_specifications_per_harbour_metiers.csv"
    ),
    format = "file"
  ),
  tar_target(
    fuel_price_table,
    {
      price <- unique(readr::read_csv(
        vessels_specifications_input_file,
        col_select = "fuel_price_liter", show_col_types = FALSE
      )$fuel_price_liter)
      stopifnot(length(price) == 1)
      fuel_tax <- 0.085
      save_tables(list("fuel_price" = tibble::tibble(
        usd_per_liter_after_tax = price,
        usd_per_liter_before_tax = price / (1 + fuel_tax),
        usd_per_gallon_before_tax = price / (1 + fuel_tax) * 3.78541,
        fuel_tax = fuel_tax
      )))
    },
    format = "file"
  ),
  # Calibration settings of the runs (analysis repo inputs/run_parameters.csv,
  # copied to data/model_settings): one row per run (validation, scenario,
  # scenario_nodiff)
  tar_target(
    run_parameters_file,
    file.path("data", "model_settings", "run_parameters.csv"),
    format = "file"
  ),
  tar_target(
    calibration_settings_table,
    save_tables(list(
      "calibration_settings" =
        readr::read_csv(run_parameters_file, show_col_types = FALSE) |>
          dplyr::select(-"notes")
    )),
    format = "file"
  ),
  # Table S5: the same settings as Parameter / Adjustment rows
  tar_target(
    calibration_parameters_table,
    save_tables(list(
      "tblS5-calibration_parameters" =
        generate_calibration_parameters_table(run_parameters_file)
    )),
    format = "file"
  ),

  ## Stock prices: Table S4 ----
  # DISPLACE input Stock_prices_data.csv (analysis repo
  # inputs/project_base_inputs/POPULATIONS), copied to data/populations/prices
  tar_target(
    stock_prices_file,
    file.path("data", "populations", "prices", "Stock_prices_data.csv"),
    format = "file"
  ),
  tar_target(
    stock_price_table,
    save_tables(list(
      "tblS4-stock_price_table" = generate_stock_price_table(stock_prices_file)
    )),
    format = "file"
  ),

  ## DTS fleet and landings: Figs S1-S4 ----
  # Full PacFIN fish tickets, processed by the analysis repo's data-processing
  # pipeline (confidential; Nextcloud). The figures are yearly landings
  # summaries.
  tar_target(
    fish_tickets_file,
    data_processing_file("fish_tickets_2011_2023.rds"),
    format = "file"
  ),
  tar_target(
    dts_selection_figures,
    {
      figs <- generate_dts_selection_figures(
        readRDS(fish_tickets_file),
        dts_event_threshold = dts_definition$event_threshold,
        dts_vessel_threshold = dts_definition$vessel_threshold,
        dts_species_lookup = dts_species_code_lookup,
        gear_classification_file = gear_classification_file
      )
      files <- c(
        dts_events_and_vessels_figure = "figS1-dts_fleet_metiers.png",
        dts_catch_by_trip_type = "figS2-dts_catch_by_trip_type.png",
        pct_catch_by_metier = "figS3-pct_catch_by_metier.png",
        dts_landings_by_dts_metier = "figS4-dts_landings_by_dts_metier.png"
      )
      vapply(names(files), function(f) {
        save_figure(
          figs[[f]], files[[f]],
          w = dts_selection_figure_sizes[[f]][["w"]],
          h = dts_selection_figure_sizes[[f]][["h"]]
        )
      }, character(1), USE.NAMES = FALSE)
    },
    format = "file"
  )
)
