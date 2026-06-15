# _targets_01_data_export.R
#
# Pipeline 1 — Export data for the paper repo.
#
# This pipeline extracts every input required by _targets_02_paper.R from the
# private DISPLACE-california-analysis project and serializes it into this
# repo's data/ directory so the paper pipeline can run standalone.
#
# It requires access to:
#   - The DISPLACE-california-analysis targets stores (setup, pop,
#     fisheries, data_processing pipelines).
#   - The raw DISPLACE inputs and outputs on shared storage.
#   - Stock assessment processed .Rds files.
#
# *** This pipeline cannot be run by external readers. ***
# The outputs it produces are committed to data/ so that pipeline 02 is
# self-contained.

library(targets)
library(tarchetypes)

Sys.setenv(TAR_PROJECT = "01_data_export")

tar_option_set(
  packages = c("tidyverse", "here", "glue", "sf", "data.table"),
  format = "rds"
)

# Parsers that turn raw DISPLACE .dat files into analysis-ready dataframes.
# Pipeline 01 invokes generate_*_outputs() from functions_data_export.R to
# preprocess loglike/vmslike/popstats outputs once.
tar_source("r/functions_data_export.R")

# ---- Paths into the private analysis project --------------------------------

analysis_project_root <- "/Users/pcarbomestre/Documents/2024/work/emLab/BOEM/R/DISPLACE-california-analysis"
analysis_stores_root <- "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/targets"

analysis_store <- function(pipeline) {
  file.path(analysis_stores_root, glue::glue("_targets_{pipeline}"))
}

# DISPLACE output/input roots
displace_outputs_main_path <- "/Users/Shared/Dropbox/mpa-outcomes/outputs/confidential/displace/displace_outputs"
displace_raw_inputs_path <- "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/displace_inputs/DISPLACE_raw_inputs"
# Processed inputs (harboursspe_*/ and metiersspe_*/ live here, one folder per
# run version). general_directories$main.path.ibm in the upstream pipeline
# points at whichever run version happened to be loaded last, so build the
# path explicitly per run version instead of trusting that field.
displace_processed_inputs_root <- "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/displace_inputs/DISPLACE_processed_inputs"
processed_inputs_path <- function(run_version) {
  file.path(
    displace_processed_inputs_root,
    paste0("DISPLACE_input_", run_version)
  )
}
stock_assessment_folder <- "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/data/pop_data/assessment_model_output/processed"

# Run versions — mirror _targets_paper.R
validation_run_version <- "california_validation_paper_2.38"
scenario_run_version <- "california_scenario_paper_2.0"
ncdscenario_run_version <- "california_ncdscenario_paper_2.0"

# Output destinations (in this repo).
# All DISPLACE run versions share a single parent directory
# (data/displace_outputs/) so that functions which expect the layout
# {displace_outputs_main_path}/{run_version}/{scenario} — e.g.
# generate_abundance_change_comparison — work unchanged.
data_dir <- here::here("data")
# Everything pipeline 01 produces is data derived from the private
# DISPLACE-california-analysis project, so it is grouped under data/from_analysis/.
# (data/repo_native/ holds the public assets shipped with the repo —
# BIA_II_WC/, NE_10m_Land/ — and is not written by this pipeline.)
from_analysis_dir <- file.path(data_dir, "from_analysis")
pipeline_objs_dir <- file.path(from_analysis_dir, "pipeline_objects")
displace_out_dir <- file.path(from_analysis_dir, "displace_outputs")
raw_inputs_dir <- file.path(from_analysis_dir, "displace_raw_inputs")
assessment_dir <- file.path(from_analysis_dir, "stock_assessment")
shp_dir <- file.path(from_analysis_dir, "shp")

for (d in c(
  pipeline_objs_dir,
  displace_out_dir,
  raw_inputs_dir,
  assessment_dir,
  shp_dir
)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

# ---- Helpers ----------------------------------------------------------------

# Read a target object from one of the analysis pipeline stores and save
# it as an .rds file under data/pipeline_objects/.
export_pipeline_object <- function(
  name,
  pipeline,
  out_dir = pipeline_objs_dir
) {
  obj <- targets::tar_read_raw(name, store = analysis_store(pipeline))
  out <- file.path(out_dir, paste0(name, ".rds"))
  saveRDS(obj, out)
  out
}

# Helper: path of a specific (run_version, scenario) folder on shared storage.
displace_scenario_path <- function(run_version, scenario) {
  file.path(displace_outputs_main_path, run_version, scenario)
}

# Helper: save an object to an .rds under data/displace_outputs/ and return
# the path (for format = "file" targets).
save_rds <- function(obj, name, out_dir = displace_out_dir) {
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }
  path <- file.path(out_dir, paste0(name, ".rds"))
  saveRDS(obj, path)
  path
}

# Copy the DISPLACE raw stock abundance file used by paper code
# (generate_abundance_change_comparison). The scenario and ncdscenario runs
# ship byte-identical files, so a single flat copy is written with a
# `_scenario` suffix and reused by both run versions downstream.
copy_stock_abundances <- function(run_version, dest_root) {
  if (!dir.exists(dest_root)) {
    dir.create(dest_root, recursive = TRUE)
  }
  src_file <- file.path(
    displace_raw_inputs_path,
    run_version,
    "POPULATIONS",
    "Stock_abundances_at_szgroup.csv"
  )
  dst_file <- file.path(dest_root, "Stock_abundances_at_szgroup_scenario.csv")
  file.copy(src_file, dst_file, overwrite = TRUE)
  dst_file
}

# Copy a required shapefile (all sidecar files) into data/shp/.
copy_shapefile <- function(src_shp, dest_dir = shp_dir) {
  stem <- tools::file_path_sans_ext(basename(src_shp))
  base <- dirname(src_shp)
  files <- list.files(
    base,
    pattern = paste0("^", stem, "\\."),
    full.names = TRUE
  )
  file.copy(files, dest_dir, overwrite = TRUE)
  file.path(dest_dir, basename(src_shp))
}

# Copy a file verbatim.
copy_file <- function(src, dst) {
  if (!dir.exists(dirname(dst))) {
    dir.create(dirname(dst), recursive = TRUE)
  }
  file.copy(src, dst, overwrite = TRUE)
  dst
}

# Copy harboursspe_<app>/names_harbours.dat and metiersspe_<app>/metier_names.dat
# from DISPLACE_processed_inputs/DISPLACE_input_<run_version>/ into
# data/displace_raw_inputs/ as single flat copies. The three run versions ship
# byte-identical files, so one copy each is sufficient for all downstream use.
copy_harbour_metier_files <- function(run_version) {
  src_root <- processed_inputs_path(run_version)
  specs <- list(
    list(
      sub = glue::glue("harboursspe_{run_version}"),
      name = "names_harbours.dat"
    ),
    list(
      sub = glue::glue("metiersspe_{run_version}"),
      name = "metier_names.dat"
    )
  )
  vapply(
    specs,
    function(s) {
      copy_file(
        file.path(src_root, s$sub, s$name),
        file.path(raw_inputs_dir, s$name)
      )
    },
    character(1)
  )
}

# ---- Pipeline ---------------------------------------------------------------

list(
  # Pipeline objects from other analysis-project pipelines -------------------
  tar_target(
    general_directories_rds,
    export_pipeline_object("general_directories", "setup"),
    format = "file"
  ),
  tar_target(
    updated_implicit_sp_inputs_rds,
    export_pipeline_object("updated_implicit_sp_inputs", "pop"),
    format = "file"
  ),
  tar_target(
    pop_names_rds,
    export_pipeline_object("pop_names", "pop"),
    format = "file"
  ),
  tar_target(
    pop_prop_ca_rds,
    export_pipeline_object("pop_prop_ca", "pop"),
    format = "file"
  ),
  tar_target(
    species_distribution_rds,
    export_pipeline_object("species_distribution", "pop"),
    format = "file"
  ),
  # filtered_vmstix_data is confidential (vessel-ping/trip level) and is NOT
  # exported. Pipeline 01 reduces it into small, aggregated obs_* objects
  # below, which is all pipeline 02 needs.
  tar_target(
    vessels_id_mapping_rds,
    export_pipeline_object("vessels_id_mapping", "fisheries"),
    format = "file"
  ),

  # Aggregated observation objects derived from filtered_vmstix_data.
  # These are safe to publish: they contain only vessel-anonymized or
  # fully-aggregated summaries used by the validation figures and tables.
  tar_target(
    obs_validation_metrics_rds,
    save_rds(
      generate_obs_validation_metrics(
        targets::tar_read_raw(
          "filtered_vmstix_data",
          store = analysis_store("fisheries")
        ),
        targets::tar_read_raw(
          "vessels_id_mapping",
          store = analysis_store("fisheries")
        )
      ),
      "obs_validation_metrics",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    obs_lease_fe_rds,
    save_rds(
      generate_obs_lease_fe(
        targets::tar_read_raw(
          "filtered_vmstix_data",
          store = analysis_store("fisheries")
        ),
        "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/data/shp/ca_lease_areas_2024.shp"
      ),
      "obs_lease_fe",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    obs_effort_by_VesselId_rds,
    save_rds(
      generate_obs_effort_by_VesselId(
        targets::tar_read_raw(
          "filtered_vmstix_data",
          store = analysis_store("fisheries")
        ),
        targets::tar_read_raw(
          "vessels_id_mapping",
          store = analysis_store("fisheries")
        )
      ),
      "obs_effort_by_VesselId",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    obs_landings_by_VesselId_rds,
    save_rds(
      generate_obs_landings_by_VesselId(
        targets::tar_read_raw(
          "filtered_vmstix_data",
          store = analysis_store("fisheries")
        ),
        targets::tar_read_raw(
          "vessels_id_mapping",
          store = analysis_store("fisheries")
        )
      ),
      "obs_landings_by_VesselId",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    obs_landings_by_species_rds,
    save_rds(
      generate_obs_landings_by_species(
        targets::tar_read_raw(
          "filtered_vmstix_data",
          store = analysis_store("fisheries")
        ),
        targets::tar_read_raw(
          "vessels_id_mapping",
          store = analysis_store("fisheries")
        )
      ),
      "obs_landings_by_species",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    vessels_specifications_rds,
    export_pipeline_object("vessels_specifications", "fisheries"),
    format = "file"
  ),
  # Revenue shares for the DTS focal species (sablefish, dover, thornyhead)
  # vs. the broader groundfish complex and total fish-ticket revenue.
  # raw_tix_data_2011_2023 is confidential, so only the aggregated summary
  # (revenue totals + % shares) and the matched groundfish species list are
  # published.
  tar_target(
    groundfish_revenue_shares_rds,
    save_rds(
      generate_groundfish_revenue_shares(
        targets::tar_read_raw(
          "raw_tix_data_2011_2023",
          store = analysis_store("data_processing")
        )
      ),
      "groundfish_revenue_shares",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  # DTS-fishing partitioning numbers cited in the paper (main text + SI).
  # raw_tix_data_2011_2023 and selection_oi_from_tix_2011_2023 are
  # confidential; only the aggregated main_text/supplement tables are
  # published.
  tar_target(
    dts_paragraph_numbers_rds,
    save_rds(
      compute_dts_paragraph_numbers(
        targets::tar_read_raw(
          "dts_other_metier_summary",
          store = analysis_store("data_processing")
        ),
        targets::tar_read_raw(
          "selection_oi_from_tix_2011_2023",
          store = analysis_store("data_processing")
        ),
        targets::tar_read_raw(
          "raw_tix_data_2011_2023",
          store = analysis_store("data_processing")
        )
      ),
      "dts_paragraph_numbers",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  # Observed fleet & per-port revenue contribution of trips that fished inside
  # the lease areas. filtered_vmstix_data_2011_2023 is confidential; only the
  # aggregated fleet/port shares are published.
  tar_target(
    lease_revenue_paragraph_numbers_rds,
    save_rds(
      compute_lease_revenue_paragraph_numbers(
        targets::tar_read_raw(
          "filtered_vmstix_data_2011_2023",
          store = analysis_store("data_processing")
        ),
        closure_areas_shp,
        targets::tar_read_raw(
          "port_grouping",
          store = analysis_store("data_processing")
        )
      ),
      "lease_revenue_paragraph_numbers",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  # Per-lease / per-port / per-vessel revenue reliance computed from the
  # matched VMS/fish-ticket object. filtered_vmstix_data_2011_2023 is
  # confidential; only the aggregated fleet/port/vessel shares are published.
  tar_target(
    matched_vmstix_lease_port_reliance_rds,
    save_rds(
      compute_matched_vmstix_lease_port_reliance(
        targets::tar_read_raw(
          "filtered_vmstix_data_2011_2023",
          store = analysis_store("data_processing")
        )$filtered_matched_vmstix,
        closure_areas_shp,
        targets::tar_read_raw(
          "port_grouping",
          store = analysis_store("data_processing")
        ),
        proportional_effort = TRUE
      ),
      "matched_vmstix_lease_port_reliance",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  # Two views of the per-Index observed effort, bundled as a single list:
  #   $spatial    per-Index (Index, geometry, n_ship, fe_len, fe_cumT) masked
  #               to n_ship >= 3. Safe for spatial representations.
  #   $aggregate  per-Index (Index, fe_cumT) covering ALL non-empty cells,
  #               with no n_ship column and no geometry. Used only for
  #               non-spatial aggregates (e.g. Δ distribution, R² scatter)
  #               where per-cell vessel counts cannot be inferred and no
  #               map is drawn.
  tar_target(
    vms_cumtime_leaseblock_vessel_rds,
    save_rds(
      {
        flat <- dplyr::bind_rows(
          targets::tar_read_raw(
            "vms_cumtime_leaseblock_vessel",
            store = analysis_store("fisheries")
          )
        ) |>
          dplyr::group_by(Index, geometry) |>
          dplyr::summarise(
            n_ship = sum(n_ship, na.rm = TRUE),
            fe_len = sum(fe_len, na.rm = TRUE),
            fe_cumT = sum(fe_cumT, na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::filter(fe_len != 0, fe_cumT != 0)

        list(
          spatial = dplyr::filter(flat, n_ship >= 3) |> dplyr::select(-n_ship),
          aggregate = flat |>
            sf::st_drop_geometry() |>
            dplyr::select(Index, fe_cumT)
        )
      },
      "vms_cumtime_leaseblock_vessel",
      out_dir = pipeline_objs_dir
    ),
    format = "file"
  ),
  tar_target(
    mask_3rule_rds,
    export_pipeline_object("mask_3rule", "fisheries"),
    format = "file"
  ),
  tar_target(
    generate_harbors_oi_rds,
    export_pipeline_object("generate_harbors_oi", "fisheries"),
    format = "file"
  ),
  tar_target(
    dis_grap_shp_rds,
    export_pipeline_object("dis_grap_shp", "fisheries"),
    format = "file"
  ),
  tar_target(
    analysis_time_range_rds,
    export_pipeline_object("analysis_time_range", "data_processing"),
    format = "file"
  ),
  tar_target(
    fishing_within_leases_assessment_rds,
    export_pipeline_object(
      "fishing_within_leases_assessment",
      "data_processing"
    ),
    format = "file"
  ),
  tar_target(
    port_grouping_rds,
    export_pipeline_object("port_grouping", "data_processing"),
    format = "file"
  ),

  # Shapefiles --------------------------------------------------------------
  tar_target(
    closure_areas_shp,
    copy_shapefile(
      "/Users/Shared/Dropbox/mpa-outcomes/data/confidential/displace/data/shp/ca_lease_areas_2024.shp"
    ),
    format = "file"
  ),
  tar_target(
    blocks_shore_eez_shp,
    {
      src <- targets::tar_read_raw(
        "blocks_shore_eez_file",
        store = analysis_store("data_processing")
      )
      copy_shapefile(src)
    },
    format = "file"
  ),

  # DISPLACE raw inputs referenced by paper functions -----------------------
  # Stock abundances are byte-identical across the scenario and ncdscenario
  # runs, so a single flat copy is written and reused by both downstream.
  tar_target(
    stock_abundances_csv,
    copy_stock_abundances(scenario_run_version, raw_inputs_dir),
    format = "file"
  ),

  # DISPLACE input helper files (names_harbours.dat, metier_names.dat). These
  # are byte-identical across all three run versions, so a single flat copy
  # of each is written under data/displace_raw_inputs/ and reused everywhere.
  tar_target(
    harbour_metier_files,
    copy_harbour_metier_files(scenario_run_version),
    format = "file"
  ),

  # GRAPH coord/graph files used by create_study_area_figure. In the source
  # pipeline these are read from whichever run version general_directories
  # last pointed at (ncdscenario run). They are also application-invariant
  # across our three run versions in practice, but we pin to the ncdscenario
  # run to match the source pipeline exactly.
  tar_target(
    graph_input_files,
    {
      graph_src <- file.path(
        displace_raw_inputs_path,
        ncdscenario_run_version,
        "GRAPH"
      )
      out_dir <- file.path(raw_inputs_dir, "GRAPH")
      if (!dir.exists(out_dir)) {
        dir.create(out_dir, recursive = TRUE)
      }
      files <- c("coord2.dat", "graph2.dat")
      vapply(
        files,
        function(f) copy_file(file.path(graph_src, f), file.path(out_dir, f)),
        character(1)
      )
    },
    format = "file"
  ),

  # DISPLACE simulation outputs — preprocessed -----------------------------
  # Each target runs one of the generate_*_outputs() parsers from
  # r/functions_paper.R against the raw .dat files on shared storage and
  # saves the resulting dataframe (or list) as a single .rds in
  # data/displace_outputs/. The set of .rds files here matches one-to-one
  # the set of tar_read(store = ...) calls in the source _targets_paper.R.
  #
  # Validation (one run, one scenario = baseline)
  tar_target(
    loglike_validation_rds,
    save_rds(
      generate_loglike_validation_output(
        displace_scenario_path(validation_run_version, "baseline"),
        targets::tar_read_raw(
          "updated_implicit_sp_inputs",
          store = analysis_store("pop")
        ),
        implicit_ssp = c("EOJ", "OTH")
      ),
      "loglike_validation"
    ),
    format = "file"
  ),
  tar_target(
    vmslike_validation_rds,
    save_rds(
      generate_vmslike_validation_output(
        displace_scenario_path(validation_run_version, "baseline")
      ),
      "vmslike_validation"
    ),
    format = "file"
  ),
  tar_target(
    popstats_validation_rds,
    save_rds(
      # Save only the element downstream uses; the source pipeline's
      # popstats_dis_baseline_output object is a list with an unused
      # second element.
      generate_popstats_dis_baseline_output(
        displace_scenario_path(validation_run_version, "baseline"),
        targets::tar_read_raw("pop_names", store = analysis_store("pop")),
        targets::tar_read_raw(
          "analysis_time_range",
          store = analysis_store("data_processing")
        )
      )$agg_pop_stats_year_sim,
      "popstats_validation"
    ),
    format = "file"
  ),

  # Scenarios — one .rds per (run, scenario) df, no list wrapping. The
  # movement-diffusion baseline is shared with the no-closure-diffusion
  # baseline (same DISPLACE run), so only one baseline file is written and
  # both scenarios reuse it downstream.
  tar_target(
    vmslike_baseline_rds,
    save_rds(
      generate_vmslike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(scenario_run_version, "baseline")),
          "baseline"
        )
      )[["baseline"]],
      "vmslike_baseline"
    ),
    format = "file"
  ),
  tar_target(
    vmslike_closure_rds,
    save_rds(
      generate_vmslike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(scenario_run_version, "closure")),
          "closure"
        )
      )[["closure"]],
      "vmslike_closure"
    ),
    format = "file"
  ),
  tar_target(
    vmslike_ncd_closure_rds,
    save_rds(
      generate_vmslike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(ncdscenario_run_version, "closure")),
          "closure"
        )
      )[["closure"]],
      "vmslike_ncd_closure"
    ),
    format = "file"
  ),
  tar_target(
    loglike_baseline_rds,
    save_rds(
      generate_loglike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(scenario_run_version, "baseline")),
          "baseline"
        ),
        targets::tar_read_raw(
          "updated_implicit_sp_inputs",
          store = analysis_store("pop")
        ),
        implicit_ssp = c("EOJ", "OTH")
      )[["baseline"]],
      "loglike_baseline"
    ),
    format = "file"
  ),
  tar_target(
    loglike_closure_rds,
    save_rds(
      generate_loglike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(scenario_run_version, "closure")),
          "closure"
        ),
        targets::tar_read_raw(
          "updated_implicit_sp_inputs",
          store = analysis_store("pop")
        ),
        implicit_ssp = c("EOJ", "OTH")
      )[["closure"]],
      "loglike_closure"
    ),
    format = "file"
  ),
  tar_target(
    loglike_ncd_closure_rds,
    save_rds(
      generate_loglike_scenarios_outputs(
        setNames(
          list(displace_scenario_path(ncdscenario_run_version, "closure")),
          "closure"
        ),
        targets::tar_read_raw(
          "updated_implicit_sp_inputs",
          store = analysis_store("pop")
        ),
        implicit_ssp = c("EOJ", "OTH")
      )[["closure"]],
      "loglike_ncd_closure"
    ),
    format = "file"
  ),

  # Popnodes — parse raw popnodes_inc_simu*.dat files into one combined
  # data.table per (run, scenario) and serialize. Pipeline 02 then reads
  # these .rds files instead of recopying ~538 MB of .dat into the repo.
  # The movement-diffusion baseline is shared with the no-closure-diffusion
  # baseline, so only one popnodes_baseline.rds is written.
  tar_target(
    popnodes_baseline_rds,
    save_rds(
      read_popnodes_outputs(
        displace_scenario_path(scenario_run_version, "baseline")
      ),
      "popnodes_baseline"
    ),
    format = "file"
  ),
  tar_target(
    popnodes_closure_rds,
    save_rds(
      read_popnodes_outputs(
        displace_scenario_path(scenario_run_version, "closure")
      ),
      "popnodes_closure"
    ),
    format = "file"
  ),
  tar_target(
    popnodes_ncd_closure_rds,
    save_rds(
      read_popnodes_outputs(
        displace_scenario_path(ncdscenario_run_version, "closure")
      ),
      "popnodes_ncd_closure"
    ),
    format = "file"
  ),

  # Stock assessment processed outputs -------------------------------------
  tar_target(
    stock_assessment_files,
    {
      files <- c(
        "shortspine_ssb_timeseries_in_mt.Rds",
        "DTS_spawning_stock_biomass.Rds"
      )
      vapply(
        files,
        function(f) {
          copy_file(
            file.path(stock_assessment_folder, f),
            file.path(assessment_dir, f)
          )
        },
        character(1)
      )
    },
    format = "file"
  )
)
