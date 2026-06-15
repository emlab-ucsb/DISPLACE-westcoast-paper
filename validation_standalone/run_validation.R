# =============================================================================
# run_validation.R  --  Standalone validation figures & tables
# =============================================================================
#
# Self-contained script that regenerates ONLY the validation figures and
# tables of the DISPLACE California paper, outside of the targets pipeline.
#
# It does NOT modify or depend on the targets store. It reuses (sources) the
# existing project functions in r/functions_paper.R and r/config.R unchanged,
# reads the required inputs from data/, and writes every output INTO THIS
# folder:
#
#   validation_standalone/figures/   <- PNGs
#   validation_standalone/tables/    <- CSVs
#
# The validation outputs reproduced here mirror these pipeline targets in
# targets_R/_targets_02_paper.R (the "Validation run" + "SSB fit" sections):
#
#   tbl1_validation_summary        -> tbl-validation_summary_table.csv
#   tbl2_lease_fe_summary          -> tbl-lease_fe_summary.csv
#   fig1_fit_plots                 -> fig-fit_plots.png
#   fig2_spatial_validation        -> fig-spatial_validation.png
#   figS1_spatial_diff_validation  -> fig-spatial_diff_validation.png
#   ssb_fit_plot                   -> fig-ssb_fit_plot.png
#
# Usage (from the repository root):
#
#   source("validation_standalone/run_validation.R")
#
# Prerequisites are the same as the main pipeline: renv::restore() and the
# heavy displace_outputs/ .rds files placed under
# data/from_analysis/displace_outputs/ (see the repo README "Data policy").
# =============================================================================

# ---- Locate the repository root --------------------------------------------
# `here` anchors on the .Rproj / .git at the repo root, so this works no
# matter the working directory from which the script is sourced.
suppressPackageStartupMessages(library(here))
repo_root <- here::here()

# ---- Load packages, global options, and the project functions --------------
# These are sourced read-only; nothing in r/ is modified.
source(file.path(repo_root, "r", "config.R"))
source(file.path(repo_root, "r", "functions_paper.R"))

# ---- Output folders (inside THIS standalone folder) ------------------------
out_base   <- file.path(repo_root, "validation_standalone")
out_figs   <- file.path(out_base, "figures")
out_tables <- file.path(out_base, "tables")
dir.create(out_figs,   recursive = TRUE, showWarnings = FALSE)
dir.create(out_tables, recursive = TRUE, showWarnings = FALSE)

# ---- Input paths -----------------------------------------------------------
data_dir       <- file.path(repo_root, "data")
displace_out   <- file.path(data_dir, "from_analysis", "displace_outputs")
pipeline_obj   <- file.path(data_dir, "from_analysis", "pipeline_objects")
shp_dir        <- file.path(data_dir, "from_analysis", "shp")
stock_dir      <- file.path(data_dir, "from_analysis", "stock_assessment")

closure_areas_file <- file.path(shp_dir, "ca_lease_areas_2024.shp")
spatial_grid_path  <- file.path(shp_dir, "blocks_shore_eez.shp")

loglike_validation_output_file <- file.path(displace_out, "loglike_validation.rds")
vmslike_validation_output_file <- file.path(displace_out, "vmslike_validation.rds")
popstats_validation_file       <- file.path(displace_out, "popstats_validation.rds")

obs_validation_metrics_file    <- file.path(pipeline_obj, "obs_validation_metrics.rds")
obs_lease_fe_file              <- file.path(pipeline_obj, "obs_lease_fe.rds")
obs_effort_by_VesselId_file    <- file.path(pipeline_obj, "obs_effort_by_VesselId.rds")
obs_landings_by_VesselId_file  <- file.path(pipeline_obj, "obs_landings_by_VesselId.rds")
obs_landings_by_species_file   <- file.path(pipeline_obj, "obs_landings_by_species.rds")
vms_cumtime_leaseblock_vessel_file <- file.path(pipeline_obj, "vms_cumtime_leaseblock_vessel.rds")
mask_3rule_file                <- file.path(pipeline_obj, "mask_3rule.rds")
generate_harbors_oi_file       <- file.path(pipeline_obj, "generate_harbors_oi.rds")
pop_prop_ca_file               <- file.path(pipeline_obj, "pop_prop_ca.rds")

# ---- Sanity check that required inputs exist --------------------------------
required_inputs <- c(
  closure_areas_file, spatial_grid_path,
  loglike_validation_output_file, vmslike_validation_output_file,
  popstats_validation_file, obs_validation_metrics_file, obs_lease_fe_file,
  obs_effort_by_VesselId_file, obs_landings_by_VesselId_file,
  obs_landings_by_species_file, vms_cumtime_leaseblock_vessel_file,
  mask_3rule_file, generate_harbors_oi_file, pop_prop_ca_file
)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop(
    "Missing required input file(s):\n  ",
    paste(missing_inputs, collapse = "\n  "),
    "\n\nThe heavy displace_outputs/ .rds files are not shipped in git; ",
    "see the repo README 'Data policy' for how to obtain them."
  )
}

# =============================================================================
# Build the validation objects (mirrors the targets, computed inline)
# =============================================================================

message("[1/6] tbl1_validation_summary ...")
tbl1_validation_summary <- generate_validation_summary_table(
  readRDS(loglike_validation_output_file),
  readRDS(vmslike_validation_output_file),
  readRDS(obs_validation_metrics_file),
  conf_level = 0.95,
  normality_alpha = 0.05,
  include_normality_p = FALSE
)

message("[2/6] tbl2_lease_fe_summary ...")
tbl2_lease_fe_summary <- assess_fe_within_closures(
  readRDS(vmslike_validation_output_file),
  readRDS(obs_lease_fe_file),
  closure_areas_file
)

message("[3/6] fig1_fit_plots ...")
fig1_fit_plots <- generate_validation_fit_plots(
  readRDS(loglike_validation_output_file),
  readRDS(vmslike_validation_output_file),
  readRDS(obs_effort_by_VesselId_file),
  readRDS(obs_landings_by_VesselId_file),
  readRDS(obs_landings_by_species_file),
  explicit_sp = c("sablefish", "dover", "thornyhead")
)

message("    building vmslike_validation_sf ...")
vmslike_validation_sf <- generate_vmslike_sf(
  readRDS(vmslike_validation_output_file),
  spatial_grid_path
)

message("[4/6] fig2_spatial_validation ...")
fig2_spatial_validation <- generate_spatial_fe_validation(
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

message("[5/6] figS1_spatial_diff_validation ...")
figS1_spatial_diff_validation <- generate_validation_fe_differences_map(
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

message("[6/6] ssb_fit_plot ...")
ssb_fit_plot <- generate_ssb_fit_plot(
  stock_dir,
  readRDS(popstats_validation_file),
  readRDS(pop_prop_ca_file)$pop_prop_ca
)

# =============================================================================
# Export figures (same sizes as the pipeline export_figures target)
# =============================================================================

message("Writing figures to ", out_figs, " ...")
export_plots(
  list(
    list(file = "fig-fit_plots.png",            plot = fig1_fit_plots,                              w = 12, h = 4.5),
    list(file = "fig-spatial_validation.png",   plot = fig2_spatial_validation$spatial_validation_figure, w = 10, h = 6),
    list(file = "fig-spatial_diff_validation.png", plot = figS1_spatial_diff_validation,            w = 6,  h = 6),
    list(file = "fig-ssb_fit_plot.png",         plot = ssb_fit_plot,                                w = 6,  h = 5)
  ),
  out_dir = out_figs
)

# =============================================================================
# Export tables (same column selection as the pipeline export_tables_csv target)
# =============================================================================

message("Writing tables to ", out_tables, " ...")
export_tables_to_csv(
  named_tables = list(
    "validation_summary_table" = tbl1_validation_summary$summary_table_df |>
      dplyr::filter(!grepl("\\(loglike\\)", Metric)),
    "lease_fe_summary" = tbl2_lease_fe_summary |>
      dplyr::select(-Difference)
  ),
  out_dir = out_tables
)

message("Done. Validation figures and tables written under: ", out_base)
