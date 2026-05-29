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
    command = here::here("data", "shp", "ca_lease_areas_2024.shp"),
    format = "file"
  ),
  tar_target(
    name = spatial_grid_path,
    command = here::here("data", "shp", "blocks_shore_eez.shp"),
    format = "file"
  ),
  tar_target(
    name = land_map_file,
    command = here::here("data", "NE_10m_Land", "ne_10m_land.shp"),
    format = "file"
  ),
  tar_target(
    name = displace_outputs_main_path,
    command = here::here("data", "displace_outputs")
  ),
  tar_target(
    name = displace_raw_inputs_path,
    command = here::here("data", "displace_raw_inputs"),
  ),
  tar_target(
    name = stock_assessment_data_folder,
    command = here::here("data", "stock_assessment"),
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
    here::here("data", "pipeline_objects", "general_directories.rds"),
    format = "file"
  ),
  tar_target(
    updated_implicit_sp_inputs_file,
    here::here("data", "pipeline_objects", "updated_implicit_sp_inputs.rds"),
    format = "file"
  ),
  tar_target(
    pop_names_file,
    here::here("data", "pipeline_objects", "pop_names.rds"),
    format = "file"
  ),
  tar_target(
    pop_prop_ca_file,
    here::here("data", "pipeline_objects", "pop_prop_ca.rds"),
    format = "file"
  ),
  tar_target(
    species_distribution_file,
    here::here("data", "pipeline_objects", "species_distribution.rds"),
    format = "file"
  ),
  # filtered_vmstix_data is confidential and is NOT bundled. Pipeline 01
  # exports the small aggregated summaries below (obs_*) which are what the
  # validation figures/tables actually consume.
  tar_target(
    vessels_id_mapping_file,
    here::here("data", "pipeline_objects", "vessels_id_mapping.rds"),
    format = "file"
  ),
  tar_target(
    obs_validation_metrics_file,
    here::here("data", "pipeline_objects", "obs_validation_metrics.rds"),
    format = "file"
  ),
  tar_target(
    obs_lease_fe_file,
    here::here("data", "pipeline_objects", "obs_lease_fe.rds"),
    format = "file"
  ),
  tar_target(
    obs_effort_by_VesselId_file,
    here::here("data", "pipeline_objects", "obs_effort_by_VesselId.rds"),
    format = "file"
  ),
  tar_target(
    obs_landings_by_VesselId_file,
    here::here("data", "pipeline_objects", "obs_landings_by_VesselId.rds"),
    format = "file"
  ),
  tar_target(
    obs_landings_by_species_file,
    here::here("data", "pipeline_objects", "obs_landings_by_species.rds"),
    format = "file"
  ),
  tar_target(
    vessels_specifications_file,
    here::here("data", "pipeline_objects", "vessels_specifications.rds"),
    format = "file"
  ),
  tar_target(
    vms_cumtime_leaseblock_vessel_file,
    here::here("data", "pipeline_objects", "vms_cumtime_leaseblock_vessel.rds"),
    format = "file"
  ),
  tar_target(
    mask_3rule_file,
    here::here("data", "pipeline_objects", "mask_3rule.rds"),
    format = "file"
  ),
  tar_target(
    generate_harbors_oi_file,
    here::here("data", "pipeline_objects", "generate_harbors_oi.rds"),
    format = "file"
  ),
  tar_target(
    dis_grap_shp_file,
    here::here("data", "pipeline_objects", "dis_grap_shp.rds"),
    format = "file"
  ),
  tar_target(
    analysis_time_range_file,
    here::here("data", "pipeline_objects", "analysis_time_range.rds"),
    format = "file"
  ),
  tar_target(
    fishing_within_leases_assessment_file,
    here::here(
      "data",
      "pipeline_objects",
      "fishing_within_leases_assessment.rds"
    ),
    format = "file"
  ),
  tar_target(
    port_grouping_file,
    here::here("data", "pipeline_objects", "port_grouping.rds"),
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
      gd$main.path.param.gis <- here::here("data", "displace_raw_inputs")
      gd
    }
  ),

  # --------------------------------------------------------------------------
  # Lease-area adjustments figure (2016-Trident → 2018 → 2021-Final)
  # --------------------------------------------------------------------------
  tar_target(
    lease_area_versions_file,
    here::here("data", "lease_areas", "lease_area_versions.shp"),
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
  tar_target(
    general_directories_validation,
    {
      gd <- readRDS(general_directories_file)
      gd$application <- "california_validation_paper_2.38"
      gd$main.path.ibm <- here::here("data", "displace_raw_inputs")
      gd
    }
  ),
  # Preprocessed validation outputs (produced by pipeline 01).
  # Each consumer reads the .rds at its call site so the targets store
  # never holds a duplicate copy of the dataframe.
  tar_target(
    loglike_validation_output_file,
    here::here("data", "displace_outputs", "loglike_validation.rds"),
    format = "file"
  ),
  tar_target(
    vmslike_validation_output_file,
    here::here("data", "displace_outputs", "vmslike_validation.rds"),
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
  # popstats_validation.rds holds only agg_pop_stats_year_sim (the sole
  # downstream use), so no element accessor is needed.
  tar_target(
    popstats_validation_file,
    here::here("data", "displace_outputs", "popstats_validation.rds"),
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
  tar_target(scenarios, c("baseline", "closure")),
  tar_target(
    scenario_run_version,
    "california_scenario_paper_2.0"
  ),
  # Preprocessed scenario outputs (produced by pipeline 01). Each .rds holds
  # a single dataframe — one per (run, scenario). The movement-diffusion and
  # no-closure-diffusion runs share a baseline, so vmslike_baseline /
  # loglike_baseline are reused across both scenario blocks below.
  tar_target(
    vmslike_baseline_file,
    here::here("data", "displace_outputs", "vmslike_baseline.rds"),
    format = "file"
  ),
  tar_target(
    vmslike_closure_file,
    here::here("data", "displace_outputs", "vmslike_closure.rds"),
    format = "file"
  ),
  tar_target(
    loglike_baseline_file,
    here::here("data", "displace_outputs", "loglike_baseline.rds"),
    format = "file"
  ),
  tar_target(
    loglike_closure_file,
    here::here("data", "displace_outputs", "loglike_closure.rds"),
    format = "file"
  ),
  tar_target(
    names_harbours_file,
    here::here("data", "displace_raw_inputs", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names,
    read.table(
      here::here("data", "displace_raw_inputs", "metier_names.dat"),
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
  # No-closure-diffusion (NCD) scenarios
  # --------------------------------------------------------------------------
  tar_target(ncdscenarios, c("baseline", "closure")),
  tar_target(ncdscenario_run_version, "california_ncdscenario_paper_2.0"),

  # Preprocessed NCD scenario outputs (produced by pipeline 01). The
  # baseline run is shared with the movement-diffusion scenarios, so we
  # reuse vmslike_baseline_file / loglike_baseline_file from above and only
  # need new file targets for the NCD closure.
  tar_target(
    vmslike_ncd_closure_file,
    here::here("data", "displace_outputs", "vmslike_ncd_closure.rds"),
    format = "file"
  ),
  tar_target(
    loglike_ncd_closure_file,
    here::here("data", "displace_outputs", "loglike_ncd_closure.rds"),
    format = "file"
  ),
  tar_target(
    names_harbours_file_ncdscenario,
    here::here("data", "displace_raw_inputs", "names_harbours.dat"),
    format = "file"
  ),
  tar_target(
    metiers_names_ncdscenario,
    read.table(
      here::here("data", "displace_raw_inputs", "metier_names.dat"),
      header = TRUE
    )
  ),

  tar_target(
    vessels_fishing_in_closures_ncdscenario,
    select_vessels_fishing_in_closures(
      list(
        baseline = readRDS(vmslike_baseline_file),
        closure = readRDS(vmslike_ncd_closure_file)
      ),
      closure_areas_file
    )
  ),
  tar_target(
    loglike_by_metier_ncdscenarios_outputs,
    generate_metier_disagregated_loglike_scenarios_outputs(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_ncd_closure_file)
      ),
      metiers_names_ncdscenario,
      names_harbours_file_ncdscenario,
      vessels_fishing_in_closures_ncdscenario
    )
  ),

  tar_target(
    vmslike_ncdscenario_baseline_sf,
    generate_vmslike_sf(
      readRDS(vmslike_baseline_file),
      spatial_grid_path
    )
  ),
  tar_target(
    vmslike_ncdscenario_closure_sf,
    generate_vmslike_sf(
      readRDS(vmslike_ncd_closure_file),
      spatial_grid_path
    )
  ),

  tar_target(
    ncdscenario_diff_maps,
    generate_scenario_diff_maps(
      vmslike_ncdscenario_closure_sf,
      vmslike_ncdscenario_baseline_sf,
      closure_areas_file,
      readRDS(mask_3rule_file),
      land_map_file,
      readRDS(generate_harbors_oi_file),
      rule_3 = TRUE
    )
  ),
  tar_target(
    ncd_gradient_fe_plots,
    generate_gradient_fe_plots(
      vmslike_ncdscenario_baseline_sf,
      vmslike_ncdscenario_closure_sf,
      closure_areas_file,
      land_map_file
    )
  ),
  tar_target(
    detail_ncd_spatial_diff_with_gradient_humboldt,
    generate_detail_spatial_diff_with_gradient_humboldt(
      ncdscenario_diff_maps,
      ncd_gradient_fe_plots,
      gradient_fe_plots
    )
  ),
  tar_target(
    ncdscenario_summary_table,
    generate_scenario_summary_table(
      list(
        baseline = readRDS(loglike_baseline_file),
        closure = readRDS(loglike_ncd_closure_file)
      ),
      paired = FALSE
    )
  ),
  tar_target(
    ncd_metier_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "metier",
      paired = FALSE,
      palette = direction_palette
    )
  ),
  tar_target(
    ncd_harbour_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "harbour",
      paired = FALSE,
      palette = direction_palette
    )
  ),
  tar_target(
    ncd_which_lease_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "which_lease",
      paired = FALSE,
      palette = direction_palette
    )
  ),

  # Combined change-report table for the Humboldt vessel group: BAU vs the
  # movement closure and the no-closure-diffusion closure side-by-side.
  # Exported as CSV inside export_ncdscenario_tables_csv below.
  tar_target(
    humboldt_combined_change_table,
    generate_humboldt_combined_change_table(
      which_lease_change_report_table,
      ncd_which_lease_change_report_table_boxplot,
      lease_area = "Humboldt"
    )
  ),

  # --------------------------------------------------------------------------
  # Cross-scenario comparisons
  # --------------------------------------------------------------------------
  tar_target(
    scenario_summary_comparison_boxplot,
    generate_scenario_summary_comparison_boxplot(
      list(
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_closure_file)
        ),
        list(
          baseline = readRDS(loglike_baseline_file),
          closure = readRDS(loglike_ncd_closure_file)
        )
      ),
      run_labels = c("Movement", "No-closure-difussion")
    )
  ),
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
          closure = readRDS(loglike_ncd_closure_file)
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

  tar_target(
    closure_vs_closure_comparison_boxplot,
    generate_closure_vs_closure_comparison_boxplot(
      loglike_reference_closure = list(
        closure = readRDS(loglike_closure_file)
      ),
      loglike_contrast_closure = list(
        closure = readRDS(loglike_ncd_closure_file)
      ),
      reference_label = "Movement closure",
      contrast_label = "No-closure-difussion closure"
    )
  ),

  # Popnodes — pre-parsed by pipeline 01 into one .rds per (run, scenario).
  # The movement and no-closure-diffusion runs share a baseline, so we
  # only have three files (baseline + two closures).
  tar_target(
    popnodes_baseline_file,
    here::here("data", "displace_outputs", "popnodes_baseline.rds"),
    format = "file"
  ),
  tar_target(
    popnodes_closure_file,
    here::here("data", "displace_outputs", "popnodes_closure.rds"),
    format = "file"
  ),
  tar_target(
    popnodes_ncd_closure_file,
    here::here("data", "displace_outputs", "popnodes_ncd_closure.rds"),
    format = "file"
  ),
  tar_target(
    abundance_change_comparison_plots,
    {
      # Build the keyed list expected by generate_abundance_change_comparison
      # ("<run_version>|<scenario>"). The shared baseline .rds is reused
      # under both run-version keys.
      run_a <- "california_scenario_paper_2.0"
      run_b <- "california_ncdscenario_paper_2.0"
      baseline_dt <- readRDS(popnodes_baseline_file)
      popnodes_outputs <- list(
        baseline_dt,
        readRDS(popnodes_closure_file),
        baseline_dt,
        readRDS(popnodes_ncd_closure_file)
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
    export_ncdscenario_figures,
    export_plots(
      specs = list(
        list(
          file = "fig-detail_ncd_spatial_diff_with_gradient_humboldt.png",
          plot = detail_ncd_spatial_diff_with_gradient_humboldt,
          w = 10,
          h = 5
        ),
        list(
          file = "fig-ncd_metier_change_report_table_boxplot.png",
          plot = ncd_metier_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-ncd_harbour_change_report_table_boxplot.png",
          plot = ncd_harbour_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-ncd_which_lease_change_report_table_boxplot.png",
          plot = ncd_which_lease_change_report_table_boxplot$change_plot,
          w = 8,
          h = 12
        ),
        list(
          file = "fig-comparison_boxplot_scenario_vs_ncdscenario.png",
          plot = scenario_summary_comparison_boxplot$change_plot,
          w = 10,
          h = 6
        ),
        list(
          file = "fig-comparison_boxplot_closure_vs_ncdclosure.png",
          plot = closure_vs_closure_comparison_boxplot$change_plot,
          w = 10,
          h = 4
        ),
        list(
          file = "fig-comparison_slope_scenario_vs_ncdscenario.png",
          plot = scenario_summary_slope_plot$slope_plot,
          w = 8,
          h = 5
        ),
        list(
          file = "fig-abundance_closure_effect_scenario_vs_ncdscenario.png",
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
    export_ncdscenario_tables_csv,
    export_tables_to_csv(
      named_tables = list(
        "ncdscenario_summary_table" = ncdscenario_summary_table |>
          dplyr::select(
            metric,
            mean_baseline,
            mean_closure,
            percent_diff_pm,
            method
          ),
        "ncd_metier_change_report_table" = ncd_metier_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = ncd_metier_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "ncd_harbour_change_report_table" = ncd_harbour_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = ncd_harbour_change_report_table_boxplot$test_results$method[
              1
            ]
          ),
        "ncd_which_lease_change_report_table" = ncd_which_lease_change_report_table_boxplot$all_table |>
          dplyr::mutate(
            method = ncd_which_lease_change_report_table_boxplot$test_results$method[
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

  ## Testing diagregated data

  tar_target(
    leaseblock_vmslike_fe_by_harbour_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_baseline_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "harbour" # Options: metier, harbour, lease_vessel
    )
  ),

  tar_target(
    leaseblock_vmslike_fe_by_harbour_closure,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_closure_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "harbour" # Options: metier, harbour, lease_vessel
    )
  ),

  tar_target(
    fe_harbour_comparison_report_maps,
    generate_fe_comparison_report_maps(
      leaseblock_vmslike_fe_by_harbour_closure,
      leaseblock_vmslike_fe_by_harbour_baseline,
      closure_areas_file,
      readRDS(mask_3rule_file),
      rule_3 = TRUE,
      break_type = "quantile",
      grouping_by = "harbour"
    )
  ),

  ## Metier entanglement analysis

  tar_target(
    leaseblock_vmslike_fe_by_metier_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_baseline_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "metier" # Options: metier, harbour, lease_vessel
    )
  ),

  tar_target(
    leaseblock_vmslike_fe_by_metier_closure,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_closure_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "metier" # Options: metier, harbour, lease_vessel
    )
  ),

  ## Whale Feeding BIA (Area_Type == "Feeding", ImportScor == 3) significance
  ## analysis for dts_trap

  tar_target(
    bia_shapefile,
    here::here("data", "BIA_II_WC", "WC_WGS84.shp"),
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
