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

# ---- Helpers ---------------------------------------------------------------

# Build a minimal "general_directories" list pointing at the local data/
# directory so that functions which expect general_directories_updated or
# general_directories_validation (e.g. create_study_area_figure,
# generate_relative_effort_validation_plot) can resolve paths within this
# repo rather than on private storage.
local_general_directories <- function(application = NA_character_) {
  raw <- here::here("data", "displace_raw_inputs")
  list(
    main.path.ibm = raw, # harboursspe_<app>/, metiersspe_<app>/
    main.path.param.gis = raw, # contains GRAPH/ subfolder
    application = application
  )
}

# ---- Pipeline --------------------------------------------------------------

list(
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
  tar_target(
    filtered_vmstix_data_file,
    here::here("data", "pipeline_objects", "filtered_vmstix_data.rds"),
    format = "file"
  ),
  tar_target(
    vessels_id_mapping_file,
    here::here("data", "pipeline_objects", "vessels_id_mapping.rds"),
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
  tar_target(
    study_area_figure,
    create_study_area_figure(
      general_directories_for_study_area,
      closure_areas_file,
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
      readRDS(filtered_vmstix_data_file),
      readRDS(vessels_id_mapping_file),
      conf_level = 0.95,
      normality_alpha = 0.05,
      include_normality_p = FALSE
    )
  ),
  tar_target(
    tbl2_lease_fe_summary,
    assess_fe_within_closures(
      readRDS(vmslike_validation_output_file),
      readRDS(filtered_vmstix_data_file),
      closure_areas_file
    )
  ),
  tar_target(
    fig1_fit_plots,
    generate_validation_fit_plots(
      readRDS(loglike_validation_output_file),
      readRDS(vmslike_validation_output_file),
      readRDS(filtered_vmstix_data_file),
      readRDS(vessels_id_mapping_file),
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
      readRDS(filtered_vmstix_data_file),
      readRDS(vessels_id_mapping_file),
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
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
      readRDS(filtered_vmstix_data_file),
      readRDS(vessels_id_mapping_file),
      spatial_grid_path,
      readRDS(mask_3rule_file),
      closure_areas_file,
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

  ## Internal check ----
  # tar_target(
  #   relative_effort_validation_plot,
  #   generate_relative_effort_validation_plot(
  #     readRDS(loglike_validation_output_file),
  #     readRDS(filtered_vmstix_data_file),
  #     readRDS(vessels_id_mapping_file),
  #     readRDS(vessels_specifications_file),
  #     general_directories_validation
  #   )
  # ),

  # --------------------------------------------------------------------------
  # Scenarios (movement diffusion)
  # --------------------------------------------------------------------------
  tar_target(scenarios, c("baseline", "closure")),
  tar_target(
    scenario_run_version,
    "california_scenario_paper_2.0"
  ),
  # Preprocessed scenario outputs (produced by pipeline 01). Each .rds holds
  # a list keyed by scenario name ("baseline", "closure") with the full
  # dataframe that generate_vmslike_scenarios_outputs() or
  # generate_loglike_scenarios_outputs() would have returned.
  tar_target(
    vmslike_scenarios_outputs_file,
    here::here("data", "displace_outputs", "vmslike_scenarios.rds"),
    format = "file"
  ),
  tar_target(
    loglike_scenarios_outputs_file,
    here::here("data", "displace_outputs", "loglike_scenarios.rds"),
    format = "file"
  ),
  tar_target(
    names_harbours_file,
    here::here(
      "data",
      "displace_raw_inputs",
      scenario_run_version,
      paste0("harboursspe_", scenario_run_version),
      "names_harbours.dat"
    ),
    format = "file"
  ),
  tar_target(
    metiers_names,
    {
      dir <- here::here(
        "data",
        "displace_raw_inputs",
        scenario_run_version,
        paste0("metiersspe_", scenario_run_version),
        "metier_names.dat"
      )
      read.table(dir, header = TRUE)
    }
  ),

  tar_target(
    vessels_fishing_in_closures,
    select_vessels_fishing_in_closures(
      readRDS(vmslike_scenarios_outputs_file),
      closure_areas_file
    )
  ),
  tar_target(
    loglike_by_metier_scenarios_outputs,
    generate_metier_disagregated_loglike_scenarios_outputs(
      readRDS(loglike_scenarios_outputs_file),
      metiers_names,
      names_harbours_file,
      vessels_fishing_in_closures
    )
  ),

  tar_target(
    leaseblock_vmslike_fe_by_metier_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "metier"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_metier_closure,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "metier"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_harbour_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "harbour"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_harbour_closure,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "harbour"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_which_lease_baseline,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "which_lease"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_which_lease_closure,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_scenarios_outputs_file),
      loglike_by_metier_scenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "which_lease"
    )
  ),

  ## Scenario figure/table objects ----
  tar_target(
    scenario_diff_maps,
    generate_scenario_diff_maps(
      leaseblock_vmslike_fe_by_metier_closure,
      leaseblock_vmslike_fe_by_metier_baseline,
      closure_areas_file,
      readRDS(mask_3rule_file),
      rule_3 = TRUE,
      grouping_by = "metier"
    )
  ),
  tar_target(
    gradient_fe_plots,
    generate_gradient_fe_plots(
      leaseblock_vmslike_fe_by_metier_baseline,
      leaseblock_vmslike_fe_by_metier_closure,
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
    figS_effort_by_port,
    generate_effort_group_maps(
      data_closure = leaseblock_vmslike_fe_by_harbour_closure,
      data_baseline = leaseblock_vmslike_fe_by_harbour_baseline,
      closure_areas_file = closure_areas_file,
      mask_3rule = readRDS(mask_3rule_file),
      grouping_by = "harbour",
      rule_3 = TRUE,
      break_type = "quantile"
    )
  ),

  tar_target(
    scenario_summary_table_old,
    generate_scenario_summary_table_old(readRDS(loglike_scenarios_outputs_file))
  ),
  tar_target(
    scenario_summary_table,
    generate_scenario_summary_table(readRDS(loglike_scenarios_outputs_file))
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
      grouping_by = "metier"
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
      grouping_by = "harbour"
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
      grouping_by = "lease_vessel"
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
      grouping_by = "which_lease"
    )
  ),

  # --------------------------------------------------------------------------
  # No-closure-diffusion (NCD) scenarios
  # --------------------------------------------------------------------------
  tar_target(ncdscenarios, c("baseline", "closure")),
  tar_target(ncdscenario_run_version, "california_ncdscenario_paper_2.0"),

  # Preprocessed NCD scenario outputs (produced by pipeline 01).
  tar_target(
    vmslike_ncdscenarios_outputs_file,
    here::here("data", "displace_outputs", "vmslike_ncdscenarios.rds"),
    format = "file"
  ),
  tar_target(
    loglike_ncdscenarios_outputs_file,
    here::here("data", "displace_outputs", "loglike_ncdscenarios.rds"),
    format = "file"
  ),
  tar_target(
    names_harbours_file_ncdscenario,
    here::here(
      "data",
      "displace_raw_inputs",
      ncdscenario_run_version,
      paste0("harboursspe_", ncdscenario_run_version),
      "names_harbours.dat"
    ),
    format = "file"
  ),
  tar_target(
    metiers_names_ncdscenario,
    {
      dir <- here::here(
        "data",
        "displace_raw_inputs",
        ncdscenario_run_version,
        paste0("metiersspe_", ncdscenario_run_version),
        "metier_names.dat"
      )
      read.table(dir, header = TRUE)
    }
  ),

  tar_target(
    vessels_fishing_in_closures_ncdscenario,
    select_vessels_fishing_in_closures(
      readRDS(vmslike_ncdscenarios_outputs_file),
      closure_areas_file
    )
  ),
  tar_target(
    loglike_by_metier_ncdscenarios_outputs,
    generate_metier_disagregated_loglike_scenarios_outputs(
      readRDS(loglike_ncdscenarios_outputs_file),
      metiers_names_ncdscenario,
      names_harbours_file_ncdscenario,
      vessels_fishing_in_closures_ncdscenario
    )
  ),

  tar_target(
    leaseblock_vmslike_fe_by_metier_baseline_ncdscenario,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_ncdscenarios_outputs_file),
      loglike_by_metier_ncdscenarios_outputs,
      spatial_grid_path,
      scenario = "baseline",
      grouping_by = "metier"
    )
  ),
  tar_target(
    leaseblock_vmslike_fe_by_metier_closure_ncdscenario,
    calculate_leaseblock_vmslike_fe_by_grouping(
      readRDS(vmslike_ncdscenarios_outputs_file),
      loglike_by_metier_ncdscenarios_outputs,
      spatial_grid_path,
      scenario = "closure",
      grouping_by = "metier"
    )
  ),

  tar_target(
    ncdscenario_diff_maps,
    generate_scenario_diff_maps(
      leaseblock_vmslike_fe_by_metier_closure_ncdscenario,
      leaseblock_vmslike_fe_by_metier_baseline_ncdscenario,
      closure_areas_file,
      readRDS(mask_3rule_file),
      rule_3 = TRUE,
      grouping_by = "metier"
    )
  ),
  tar_target(
    ncd_gradient_fe_plots,
    generate_gradient_fe_plots(
      leaseblock_vmslike_fe_by_metier_baseline_ncdscenario,
      leaseblock_vmslike_fe_by_metier_closure_ncdscenario,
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
      readRDS(loglike_ncdscenarios_outputs_file),
      paired = TRUE
    )
  ),
  tar_target(
    ncd_metier_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "metier",
      paired = TRUE
    )
  ),
  tar_target(
    ncd_harbour_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "harbour",
      paired = TRUE
    )
  ),
  tar_target(
    ncd_which_lease_change_report_table_boxplot,
    generate_change_report_table_disaggregated_boxplot(
      loglike_by_metier_ncdscenarios_outputs,
      grouping_by = "which_lease",
      paired = TRUE
    )
  ),

  # --------------------------------------------------------------------------
  # Cross-scenario comparisons
  # --------------------------------------------------------------------------
  tar_target(
    scenario_summary_comparison_boxplot,
    generate_scenario_summary_comparison_boxplot(
      list(
        readRDS(loglike_scenarios_outputs_file),
        readRDS(loglike_ncdscenarios_outputs_file)
      ),
      run_labels = c("Movement", "No-closure-difussion")
    )
  ),
  tar_target(
    gradient_comparison_movement_vs_ncd,
    generate_gradient_fe_comparison_plots(
      leaseblock_vmslike_fe_by_metier_baseline,
      leaseblock_vmslike_fe_by_metier_closure,
      leaseblock_vmslike_fe_by_metier_baseline_ncdscenario,
      leaseblock_vmslike_fe_by_metier_closure_ncdscenario,
      closure_areas_file,
      land_map_file,
      label_reference = "Movement",
      label_comparison = "No Closure Difussion"
    )
  ),
  # Popnodes — raw popnodes_inc_simu*.dat files bundled by pipeline 01
  # so generate_abundance_change_comparison() can read them directly.
  # We declare them as format = "file" dependencies to trigger reruns if
  # the bundled files change.
  tar_target(
    popnodes_scenario_baseline_dir,
    {
      d <- here::here(
        "data",
        "displace_outputs",
        "california_scenario_paper_2.0",
        "baseline"
      )
      list.files(
        d,
        pattern = "^popnodes_inc_simu[0-9]+\\.dat$",
        full.names = TRUE
      )
    },
    format = "file"
  ),
  tar_target(
    popnodes_scenario_closure_dir,
    {
      d <- here::here(
        "data",
        "displace_outputs",
        "california_scenario_paper_2.0",
        "closure"
      )
      list.files(
        d,
        pattern = "^popnodes_inc_simu[0-9]+\\.dat$",
        full.names = TRUE
      )
    },
    format = "file"
  ),
  tar_target(
    popnodes_ncdscenario_baseline_dir,
    {
      d <- here::here(
        "data",
        "displace_outputs",
        "california_ncdscenario_paper_2.0",
        "baseline"
      )
      list.files(
        d,
        pattern = "^popnodes_inc_simu[0-9]+\\.dat$",
        full.names = TRUE
      )
    },
    format = "file"
  ),
  tar_target(
    popnodes_ncdscenario_closure_dir,
    {
      d <- here::here(
        "data",
        "displace_outputs",
        "california_ncdscenario_paper_2.0",
        "closure"
      )
      list.files(
        d,
        pattern = "^popnodes_inc_simu[0-9]+\\.dat$",
        full.names = TRUE
      )
    },
    format = "file"
  ),
  tar_target(
    abundance_change_comparison_plots,
    {
      # Force dependency on the popnodes file targets so targets reruns
      # this target if any of the bundled .dat files change. The function
      # itself reads from displace_outputs_main_path/<run>/<scenario>/.
      .dep <- list(
        popnodes_scenario_baseline_dir,
        popnodes_scenario_closure_dir,
        popnodes_ncdscenario_baseline_dir,
        popnodes_ncdscenario_closure_dir
      )
      generate_abundance_change_comparison(
        species_distribution = readRDS(species_distribution_file),
        closure_areas_file = closure_areas_file,
        displace_outputs_main_path = displace_outputs_main_path,
        displace_raw_inputs_path = displace_raw_inputs_path,
        run_version_a = "california_scenario_paper_2.0",
        run_version_b = "california_ncdscenario_paper_2.0",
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
        list(file = "fig-fit_plots.png", plot = fig1_fit_plots, w = 14, h = 6),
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
          file = "figS-study_area.png",
          plot = study_area_figure$displace_study_area_figure,
          w = 12,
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
          w = 12,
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
          )
      ),
      out_dir = here::here("tables", "movement_scenarios")
    )
  )
)
