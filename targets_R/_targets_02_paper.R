# _targets_02_paper.R
#
# Pipeline 2 — Generate the figures and tables for the paper.
#
# This pipeline is self-contained. It reads every input from data/ and writes
# figures to figures/ and tables to tables/. It is the pipeline external
# readers can run to reproduce the paper outputs.

library(targets)
library(tarchetypes)

Sys.setenv(TAR_PROJECT = "02_paper")

tar_option_set(
  packages = c("tidyverse", "here"),
  format = "rds"
)

# Source all paper functions and the package/config setup.
tar_source("r/functions_paper.R")
tar_source("r/config.R")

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
  # Static paths / file targets
  # --------------------------------------------------------------------------
  tar_target(
    name = closure_areas_file,
    command = here::here("data", "from_analysis", "shp", "ca_lease_areas_2024.shp"),
    format = "file"
  ),
  tar_target(
    name = spatial_grid_path,
    command = here::here("data", "from_analysis", "shp", "blocks_shore_eez.shp"),
    format = "file"
  ),
  tar_target(
    name = land_map_file,
    command = here::here("data", "repo_native", "NE_10m_Land", "ne_10m_land.shp"),
    format = "file"
  ),
  tar_target(
    name = displace_raw_inputs_path,
    command = here::here("data", "from_analysis", "displace_raw_inputs"),
  ),
  tar_target(
    name = stock_assessment_data_folder,
    command = here::here("data", "from_analysis", "stock_assessment"),
  ),

  # --------------------------------------------------------------------------
  # Pipeline objects (exported by 01_data_export as .rds files under data/).
  #
  # We track only the *file path* of each, so the targets store never holds
  # a duplicate copy of the object. Each consumer reads the .rds at the
  # point of use via readRDS(). Swap readRDS() for readr::read_csv() (etc.)
  # if a given export is later migrated to a different format.
  # --------------------------------------------------------------------------
  tar_target(
    general_directories_file,
    here::here("data", "from_analysis", "pipeline_objects", "general_directories.rds"),
    format = "file"
  ),
  tar_target(
    pop_prop_ca_file,
    here::here("data", "from_analysis", "pipeline_objects", "pop_prop_ca.rds"),
    format = "file"
  ),
  tar_target(
    species_distribution_file,
    here::here("data", "from_analysis", "pipeline_objects", "species_distribution.rds"),
    format = "file"
  ),
  # filtered_vmstix_data is confidential and is NOT bundled. Pipeline 01
  # exports the small aggregated summaries below (obs_*) which are what the
  # validation figures/tables actually consume.
  tar_target(
    obs_validation_metrics_file,
    here::here("data", "from_analysis", "pipeline_objects", "obs_validation_metrics.rds"),
    format = "file"
  ),
  tar_target(
    obs_lease_fe_file,
    here::here("data", "from_analysis", "pipeline_objects", "obs_lease_fe.rds"),
    format = "file"
  ),
  tar_target(
    obs_effort_by_VesselId_file,
    here::here("data", "from_analysis", "pipeline_objects", "obs_effort_by_VesselId.rds"),
    format = "file"
  ),
  tar_target(
    obs_landings_by_VesselId_file,
    here::here("data", "from_analysis", "pipeline_objects", "obs_landings_by_VesselId.rds"),
    format = "file"
  ),
  tar_target(
    obs_landings_by_species_file,
    here::here("data", "from_analysis", "pipeline_objects", "obs_landings_by_species.rds"),
    format = "file"
  ),
  tar_target(
    vms_cumtime_leaseblock_vessel_file,
    here::here("data", "from_analysis", "pipeline_objects", "vms_cumtime_leaseblock_vessel.rds"),
    format = "file"
  ),
  tar_target(
    mask_3rule_file,
    here::here("data", "from_analysis", "pipeline_objects", "mask_3rule.rds"),
    format = "file"
  ),
  tar_target(
    generate_harbors_oi_file,
    here::here("data", "from_analysis", "pipeline_objects", "generate_harbors_oi.rds"),
    format = "file"
  ),
  tar_target(
    dis_grap_shp_file,
    here::here("data", "from_analysis", "pipeline_objects", "dis_grap_shp.rds"),
    format = "file"
  ),
  tar_target(
    fishing_within_leases_assessment_file,
    here::here(
      "data",
      "from_analysis",
      "pipeline_objects",
      "fishing_within_leases_assessment.rds"
    ),
    format = "file"
  ),
  tar_target(
    port_grouping_file,
    here::here("data", "from_analysis", "pipeline_objects", "port_grouping.rds"),
    format = "file"
  ),

  # --------------------------------------------------------------------------
  # Study area figure
  # --------------------------------------------------------------------------
  tar_target(
    general_directories_for_study_area,
    {
      # create_study_area_figure reads GRAPH/{coord2,graph2}.dat from
      # main.path.param.gis. Point that at our local data/displace_raw_inputs/.
      gd <- readRDS(general_directories_file)
      gd$main.path.param.gis <- here::here("data", "from_analysis", "displace_raw_inputs")
      gd
    }
  ),

  # --------------------------------------------------------------------------
  # Lease-area adjustments figure (2016-Trident → 2018 → 2021-Final)
  # --------------------------------------------------------------------------
  tar_target(
    lease_area_versions_file,
    here::here("data", "repo_native", "lease_areas", "lease_area_versions.shp"),
    format = "file"
  ),
  tar_target(
    lease_area_adjustments_figure,
    generate_lease_area_adjustments_figure(
      lease_area_versions_file,
      general_directories_for_study_area,
      readRDS(generate_harbors_oi_file),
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
      readRDS(obs_validation_metrics_file),
      conf_level = 0.95,
      normality_alpha = 0.05,
      include_normality_p = FALSE
    )
  ),
  tar_target(
    tbl2_lease_fe_summary,
    assess_fe_within_closures(
      readRDS(vmslike_validation_output_file),
      readRDS(obs_lease_fe_file),
      closure_areas_file
    )
  ),
  tar_target(
    fig1_fit_plots,
    generate_validation_fit_plots(
      readRDS(loglike_validation_output_file),
      readRDS(vmslike_validation_output_file),
      readRDS(obs_effort_by_VesselId_file),
      readRDS(obs_landings_by_VesselId_file),
      readRDS(obs_landings_by_species_file),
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
      readRDS(vms_cumtime_leaseblock_vessel_file),
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
      readRDS(generate_harbors_oi_file),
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
      readRDS(vms_cumtime_leaseblock_vessel_file),
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
      readRDS(generate_harbors_oi_file),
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
      readRDS(pop_prop_ca_file)$pop_prop_ca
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
    here::here("data", "from_analysis", "displace_raw_inputs", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names,
    read.table(
      here::here("data", "from_analysis", "displace_raw_inputs", "metier_names.dat"),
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
      readRDS(generate_harbors_oi_file),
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
    here::here("data", "from_analysis", "displace_raw_inputs", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names_nodiff_scenario,
    read.table(
      here::here("data", "from_analysis", "displace_raw_inputs", "metier_names.dat"),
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
      readRDS(generate_harbors_oi_file),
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
        species_distribution = readRDS(species_distribution_file),
        closure_areas_file = closure_areas_file,
        popnodes_outputs = popnodes_outputs,
        displace_raw_inputs_path = displace_raw_inputs_path,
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
          w = 6,
          h = 6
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
          w = 6,
          h = 6
        ),
        list(
          file = "fig-harbour_change_report_table_boxplot.png",
          plot = harbour_change_report_table_boxplot$change_plot,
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
            dplyr::select(portname, type, primary_port_name)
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
    here::here("data", "repo_native", "BIA_II_WC", "WC_WGS84.shp"),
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
