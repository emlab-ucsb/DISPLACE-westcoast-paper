# =============================================================================
# run_validation_firstN.R  --  Validation figures & tables, first N years only
# =============================================================================
#
# Companion to validation_standalone/run_validation.R. It regenerates the SAME
# six validation outputs, but restricting the DISPLACE simulation to its first
# `n_years` years and (optionally) to a subset of the Monte-Carlo replicates
# (simu1 .. simu50).
#
#   ---> EDIT `n_years` and `replicates` in the "Inputs" block below. <---
#   The script always resets these on every source() (clean slate), so
#   assigning them before sourcing has NO effect — edit them in the file.
#
# Time model
# ----------
# Each simulation tstep is ~1 hour, so one year ~= 8760 tsteps (verified: the
# 13-year validation run reaches tstep ~= 113928 ~= 13 * 8760). The script
# keeps only rows whose time index falls within the first `n_years` years:
#   * vmslike rows : tstep      <  n_years * HOURS_PER_YEAR
#   * loglike trips: tstep_dep  <  n_years * HOURS_PER_YEAR   (trip departure)
#
# Annualization (per-year averages; see note below)
# -------------------------------------------------
# The original functions express results as annual averages by dividing by the
# full 13-year period. Observed metrics are fixed 13-year empirical totals that
# cannot be subset in time. To keep the simulated-vs-observed comparison
# apples-to-apples we therefore compare AVERAGE ANNUAL RATES:
#   * simulated side : filtered N-year total / n_years
#   * observed side  : 13-year total / 13   (unchanged true annual average)
#
# This is achieved WITHOUT editing r/functions_paper.R:
#   1. For the spatial / fit functions (which already divide the simulated side
#      by 13 internally), we source patched copies in which ONLY the
#      simulated-side "/ 13" becomes "/ n_years"; the observed-side "/ 13" is
#      left intact.
#   2. For the two functions that report raw period totals with no internal
#      "/ 13" (generate_validation_summary_table, assess_fe_within_closures),
#      we instead scale the OBSERVED total inputs by n_years/13 so they describe
#      the same N-year window as the (already N-year) filtered simulation. Those
#      two functions are used completely unchanged.
#
# The SSB fit is year-indexed (agg_pop_stats_year_sim has a `year` column), so
# it is simply truncated to the first n_years years; no rescaling is needed.
#
# Replicate selection
# -------------------
# Both vmslike and loglike carry a `simulation` column with the Monte-Carlo
# replicate label ("simu1" .. "simu50"). `replicates` chooses which to keep:
#   * NULL (default)      -> all replicates present in the data
#   * c(1) / 1L / "simu1" -> only replicate simu1
#   * 1:10 / c(1,5,9)     -> those replicates (numbers or "simuN" both accepted)
# The replicate-level CIs in the summary / lease-FE tables are computed across
# the SELECTED replicates, so selecting a single replicate yields n = 1 and
# the +/- confidence half-widths become NA (a warning is emitted).
#
# NOTE: the SSB fit input (popstats_validation.rds) is already aggregated across
# replicates (no `simulation` column), so the replicate selection does NOT alter
# the SSB plot — only the year truncation applies to it.
#
# Outputs are written under THIS folder, in a per-(N, replicates) subfolder so
# different selections never overwrite each other:
#   validation_standalone_firstN/figures/first_<N>yr_<reptag>/
#   validation_standalone_firstN/tables/first_<N>yr_<reptag>/
# where <reptag> is "all" (default) or e.g. "simu1", "simu1-simu5".
#
# Usage (from the repository root):
#   1. Edit `n_years` and `replicates` in the "Inputs (EDIT HERE)" block below.
#   2. source("validation_standalone_firstN/run_validation_firstN.R")
# Each source() starts clean and uses exactly the values written in the file.
# =============================================================================

# ---- Inputs (EDIT HERE) -----------------------------------------------------
# This script ALWAYS runs from a clean slate: every source() resets the two
# inputs below to the values defined here, so a leftover `n_years` / `replicates`
# from a previous run can never silently carry over. To change what gets run,
# EDIT these two lines (assigning them before source() has no effect).
#
#   n_years    : number of first simulation years to keep (1..13).
#   replicates : which Monte-Carlo replicates to keep.
#                  NULL            -> all replicates present in the data
#                  1 / c(1,2,3) / 1:10 / "simu1"  -> that subset
n_years <- 13L # <-- EDIT: first N years (1..13)
replicates <- 50 # <-- EDIT: NULL = all; or e.g. 1, c(1,2,3), 1:10, "simu1"

n_years <- as.integer(n_years)
stopifnot(n_years >= 1L, n_years <= 13L)

# Normalise `replicates` to a character vector of "simuN" labels, or NULL.
normalise_replicates <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  if (is.numeric(x)) {
    if (any(x != as.integer(x)) || any(x < 1)) {
      stop("`replicates` numbers must be positive integers (e.g. 1, 1:10).")
    }
    return(paste0("simu", as.integer(x)))
  }
  x <- as.character(x)
  # Accept bare numbers given as strings, e.g. "1".
  x <- ifelse(grepl("^[0-9]+$", x), paste0("simu", x), x)
  if (!all(grepl("^simu[0-9]+$", x))) {
    stop(
      "`replicates` must be NULL, integers (1, 1:10), or 'simuN' labels; got: ",
      paste(x, collapse = ", ")
    )
  }
  x
}
replicates <- normalise_replicates(replicates)

HOURS_PER_YEAR <- 8760L # 1 tstep ~= 1 hour
TOTAL_SIM_YEARS <- 13L # full validation period (hardcoded upstream)
tstep_cutoff <- n_years * HOURS_PER_YEAR
obs_scale <- n_years / TOTAL_SIM_YEARS # 13-yr total -> N-yr-equivalent

# Compact, filesystem-safe tag for the selected replicates (for output paths).
replicate_tag <- function(reps) {
  if (is.null(reps)) {
    return("all")
  }
  nums <- sort(as.integer(sub("^simu", "", reps)))
  if (length(nums) == 1L) {
    return(paste0("simu", nums))
  }
  # Contiguous run -> "simuA-simuB"; otherwise list up to a few, then count.
  if (identical(nums, seq(nums[1], nums[length(nums)]))) {
    return(sprintf("simu%d-simu%d", nums[1], nums[length(nums)]))
  }
  if (length(nums) <= 4L) {
    return(paste0("simu", nums, collapse = "_"))
  }
  sprintf("simu_%dsel", length(nums))
}
rep_tag <- replicate_tag(replicates)

# ---- Locate the repository root ---------------------------------------------
suppressPackageStartupMessages(library(here))
repo_root <- here::here()

# ---- Load packages, global options, and the project functions (read-only) ---
source(file.path(repo_root, "r", "config.R"))
source(file.path(repo_root, "r", "functions_paper.R"))

# =============================================================================
# Build N-year overrides of the FOUR functions that divide the SIMULATED side
# by 13 internally, by patching ONLY the simulated-side "/ 13" lines.
# r/functions_paper.R is read but never modified.
# =============================================================================
.fp_path <- file.path(repo_root, "r", "functions_paper.R")
.fp_lines <- readLines(.fp_path, warn = FALSE)

# The exact simulated-side divisor lines to retarget from "/ 13" to
# "/ n_years", matched by their full trimmed text (incl. trailing commas) so an
# unrelated upstream edit fails loudly (below) rather than mis-patching.
.trim <- function(x) trimws(x)

# (a) Uniquely-textual simulated divisor lines (one occurrence each).
.unique_targets <- c(
  "fishingtime_sim = fishingtime_sim / 13,", # generate_validation_fit_plots (effort)
  "tons_sim = (catch_kg_sim / 1000) / 13,", # generate_validation_fit_plots (landings/vessel)
  "tons_sim = (kg_sim / 1000) / 13,", # generate_validation_fit_plots (landings/species)
  "dplyr::mutate(fe = .data$fe / 13)" # generate_validation_fe_differences_map (sim_sum)
)
.present <- vapply(
  .unique_targets,
  function(t) sum(.trim(.fp_lines) == t) == 1L,
  logical(1)
)
if (!all(.present)) {
  stop(
    "Expected simulated-side '/ 13' line(s) not found exactly once in ",
    "r/functions_paper.R — the upstream code changed. Problem with:\n  ",
    paste(.unique_targets[!.present], collapse = "\n  "),
    "\nReview the divisor handling before trusting the N-year results."
  )
}

# Build the patched text line-by-line, rewriting ONLY simulated-side divisors.
.patched <- .fp_lines

# (a) Direct replacements for the unique lines above.
for (i in seq_along(.patched)) {
  if (.trim(.patched[i]) %in% .unique_targets) {
    .patched[i] <- sub("/ 13", "/ n_years", .patched[i], fixed = TRUE)
  }
}

# (b) Disambiguate the simulated "dplyr::mutate(fe_cumT = fe_cumT / 13)" in
#     generate_spatial_fe_validation. The SAME text also appears for the two
#     OBSERVED blocks (obs_sum_spatial / obs_sum_aggregate). The simulated one
#     is the occurrence preceded (within its summarise()) by the unique line
#     "fe_cumT = mean(fe, na.rm = TRUE),". Patch only that occurrence.
.saw_sim_mean <- FALSE
.patched_sim_fe <- FALSE
for (i in seq_along(.patched)) {
  ln <- .trim(.patched[i])
  if (ln == "fe_cumT = mean(fe, na.rm = TRUE),") {
    .saw_sim_mean <- TRUE
  } else if (ln == "dplyr::mutate(fe_cumT = fe_cumT / 13)" && .saw_sim_mean) {
    .patched[i] <- sub("/ 13", "/ n_years", .patched[i], fixed = TRUE)
    .saw_sim_mean <- FALSE
    .patched_sim_fe <- TRUE
  }
}
if (!.patched_sim_fe) {
  stop(
    "Could not disambiguate the simulated 'fe_cumT / 13' divide in ",
    "generate_spatial_fe_validation. Aborting to avoid wrong scaling."
  )
}

# (c) Guard the Shapiro-Wilk normality test in generate_validation_summary_table
#     against tiny samples. The table reports each metric's mean with a t-based
#     confidence interval across replicates, and runs shapiro.test() purely to
#     diagnose the normality assumption behind that CI. Shapiro-Wilk is
#     undefined for n < 3 and ERRORS ("sample size must be between 3 and 5000"),
#     which aborts the whole run when only 1-2 replicates are selected. When a
#     CI cannot be built (n < 3) the normality check is meaningless anyway, so
#     we return NA instead of calling shapiro.test(). Matches the NA pattern the
#     other functions in r/functions_paper.R already use for small samples.
.shapiro_line <- "p <- stats::shapiro.test(x)$p.value"
.shapiro_guarded <- "p <- if (n >= 3) stats::shapiro.test(x)$p.value else NA_real_"
.n_shapiro <- sum(.trim(.patched) == .shapiro_line)
if (.n_shapiro < 1L) {
  stop(
    "Expected the Shapiro-Wilk line '",
    .shapiro_line,
    "' in ",
    "r/functions_paper.R was not found — the upstream code changed. ",
    "Review the normality guard before running with few replicates."
  )
}
for (i in seq_along(.patched)) {
  if (.trim(.patched[i]) == .shapiro_line) {
    .patched[i] <- sub(
      .shapiro_line,
      .shapiro_guarded,
      .patched[i],
      fixed = TRUE
    )
  }
}

# Evaluate the patched source in a child environment, then lift ONLY the
# affected functions into the global env so the originals are overridden for
# this run. `n_years` is visible via lexical scope of this script's env.
.patch_env <- new.env(parent = environment())
eval(parse(text = paste(.patched, collapse = "\n")), envir = .patch_env)

generate_validation_summary_table <- get(
  "generate_validation_summary_table",
  .patch_env
)
generate_validation_fit_plots <- get(
  "generate_validation_fit_plots",
  .patch_env
)
generate_spatial_fe_validation <- get(
  "generate_spatial_fe_validation",
  .patch_env
)
generate_validation_fe_differences_map <- get(
  "generate_validation_fe_differences_map",
  .patch_env
)

# Make `n_years` reachable from inside the lifted closures.
environment(generate_validation_summary_table) <- environment()
environment(generate_validation_fit_plots) <- environment()
environment(generate_spatial_fe_validation) <- environment()
environment(generate_validation_fe_differences_map) <- environment()

# ---- Output folders (inside THIS standalone folder, per-N) ------------------
out_base <- file.path(repo_root, "validation_standalone_firstN")
tag <- sprintf("first_%dyr_%s", n_years, rep_tag)
out_figs <- file.path(out_base, "figures", tag)
out_tables <- file.path(out_base, "tables", tag)
dir.create(out_figs, recursive = TRUE, showWarnings = FALSE)
dir.create(out_tables, recursive = TRUE, showWarnings = FALSE)

# ---- Input paths ------------------------------------------------------------
data_dir <- file.path(repo_root, "data")
displace_out <- file.path(data_dir, "from_analysis", "displace_outputs")
pipeline_obj <- file.path(data_dir, "from_analysis", "pipeline_objects")
shp_dir <- file.path(data_dir, "from_analysis", "shp")
stock_dir <- file.path(data_dir, "from_analysis", "stock_assessment")

closure_areas_file <- file.path(shp_dir, "ca_lease_areas_2024.shp")
spatial_grid_path <- file.path(shp_dir, "blocks_shore_eez.shp")

loglike_validation_output_file <- file.path(
  displace_out,
  "loglike_validation.rds"
)
vmslike_validation_output_file <- file.path(
  displace_out,
  "vmslike_validation.rds"
)
popstats_validation_file <- file.path(displace_out, "popstats_validation.rds")

obs_validation_metrics_file <- file.path(
  pipeline_obj,
  "obs_validation_metrics.rds"
)
obs_lease_fe_file <- file.path(pipeline_obj, "obs_lease_fe.rds")
obs_effort_by_VesselId_file <- file.path(
  pipeline_obj,
  "obs_effort_by_VesselId.rds"
)
obs_landings_by_VesselId_file <- file.path(
  pipeline_obj,
  "obs_landings_by_VesselId.rds"
)
obs_landings_by_species_file <- file.path(
  pipeline_obj,
  "obs_landings_by_species.rds"
)
vms_cumtime_leaseblock_vessel_file <- file.path(
  pipeline_obj,
  "vms_cumtime_leaseblock_vessel.rds"
)
mask_3rule_file <- file.path(pipeline_obj, "mask_3rule.rds")
generate_harbors_oi_file <- file.path(pipeline_obj, "generate_harbors_oi.rds")
pop_prop_ca_file <- file.path(pipeline_obj, "pop_prop_ca.rds")

required_inputs <- c(
  closure_areas_file,
  spatial_grid_path,
  loglike_validation_output_file,
  vmslike_validation_output_file,
  popstats_validation_file,
  obs_validation_metrics_file,
  obs_lease_fe_file,
  obs_effort_by_VesselId_file,
  obs_landings_by_VesselId_file,
  obs_landings_by_species_file,
  vms_cumtime_leaseblock_vessel_file,
  mask_3rule_file,
  generate_harbors_oi_file,
  pop_prop_ca_file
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

message(sprintf(
  "=== First-%d-year validation (tstep < %d; obs scaled x %.4f; replicates: %s) ===",
  n_years,
  tstep_cutoff,
  obs_scale,
  if (is.null(replicates)) "all" else paste(replicates, collapse = ", ")
))

# Helper: keep only the selected replicates (no-op when `replicates` is NULL).
# Validates that every requested replicate is actually present in the data.
filter_replicates <- function(df, what) {
  if (is.null(replicates)) {
    return(df)
  }
  present <- unique(df$simulation)
  missing <- setdiff(replicates, present)
  if (length(missing) > 0) {
    stop(sprintf(
      "Requested replicate(s) not present in %s: %s\n  Available: %s",
      what,
      paste(missing, collapse = ", "),
      paste(sort(present), collapse = ", ")
    ))
  }
  dplyr::filter(df, simulation %in% replicates)
}

# =============================================================================
# Load + time-filter (and replicate-filter) the heavy simulation inputs ONCE.
# =============================================================================
message(
  "Reading and filtering simulation outputs to first ",
  n_years,
  " year(s) ..."
)

vmslike_full <- readRDS(vmslike_validation_output_file)
stopifnot(
  "tstep" %in% names(vmslike_full),
  "simulation" %in% names(vmslike_full)
)
vmslike_validation <- vmslike_full |>
  dplyr::filter(tstep < tstep_cutoff) |>
  filter_replicates("vmslike_validation")
rm(vmslike_full)
invisible(gc())
message(sprintf(
  "  vmslike rows kept: %s  (replicates: %d)",
  format(nrow(vmslike_validation), big.mark = ","),
  dplyr::n_distinct(vmslike_validation$simulation)
))

loglike_full <- readRDS(loglike_validation_output_file)
stopifnot(
  "tstep_dep" %in% names(loglike_full),
  "simulation" %in% names(loglike_full)
)
loglike_validation <- loglike_full |>
  dplyr::filter(tstep_dep < tstep_cutoff) |>
  filter_replicates("loglike_validation")
rm(loglike_full)
invisible(gc())
message(sprintf(
  "  loglike trips kept: %s  (replicates: %d)",
  format(nrow(loglike_validation), big.mark = ","),
  dplyr::n_distinct(loglike_validation$simulation)
))

# A single replicate leaves n = 1 for the replicate-level CIs, so the +/-
# half-widths in the summary / lease-FE tables become NA. Warn, don't fail.
if (!is.null(replicates) && length(replicates) == 1L) {
  warning(
    "Only one replicate selected (",
    replicates,
    "): replicate-level ",
    "confidence intervals (the '+/-' terms) will be NA in the summary and ",
    "lease-FE tables.",
    call. = FALSE
  )
}

# =============================================================================
# Scale the OBSERVED inputs for the two functions that report raw period
# totals (no internal "/ 13"): scale absolute 13-year totals to N-year-
# equivalents. Percentages / ratios are period-invariant and left untouched.
# =============================================================================
obs_validation_metrics <- readRDS(obs_validation_metrics_file)
# These four are absolute totals over the 13-year period.
for (fld in c(
  "fishingtime",
  "total_catch",
  "numTrips",
  "timeatsea",
  "traveled_dist"
)) {
  if (!is.null(obs_validation_metrics[[fld]])) {
    obs_validation_metrics[[fld]] <- obs_validation_metrics[[fld]] * obs_scale
  }
}

obs_lease_fe <- readRDS(obs_lease_fe_file)
# obs_fe is absolute hours over 13 years; obs_fe_pct is a share (invariant).
if (!is.null(obs_lease_fe$lease_fe_obs$obs_fe)) {
  obs_lease_fe$lease_fe_obs$obs_fe <- obs_lease_fe$lease_fe_obs$obs_fe *
    obs_scale
}

# =============================================================================
# Build the validation objects (using the N-year overrides where relevant)
# =============================================================================

message("[1/6] tbl1_validation_summary ...")
tbl1_validation_summary <- generate_validation_summary_table(
  loglike_validation,
  vmslike_validation,
  obs_validation_metrics, # observed scaled to N years
  conf_level = 0.95,
  normality_alpha = 0.05,
  include_normality_p = FALSE
)

message("[2/6] tbl2_lease_fe_summary ...")
tbl2_lease_fe_summary <- assess_fe_within_closures(
  vmslike_validation,
  obs_lease_fe, # observed FE scaled to N years
  closure_areas_file
)

message("[3/6] fig1_fit_plots ...")
fig1_fit_plots <- generate_validation_fit_plots(
  # patched: sim side / n_years
  loglike_validation,
  vmslike_validation,
  readRDS(obs_effort_by_VesselId_file),
  readRDS(obs_landings_by_VesselId_file),
  readRDS(obs_landings_by_species_file),
  explicit_sp = c("sablefish", "dover", "thornyhead")
)

message("    building vmslike_validation_sf ...")
vmslike_validation_sf <- generate_vmslike_sf(
  vmslike_validation,
  spatial_grid_path
)

message("[4/6] fig2_spatial_validation ...")
fig2_spatial_validation <- generate_spatial_fe_validation(
  # patched: sim side / n_years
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
  # patched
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
# Truncate the year-indexed SSB simulation to the first n_years years.
# (popstats_validation is already aggregated across replicates, so the
# `replicates` selection does not apply here.)
popstats_validation <- readRDS(popstats_validation_file)
stopifnot("year" %in% names(popstats_validation))
keep_years <- sort(unique(popstats_validation$year))[seq_len(n_years)]
popstats_validation <- dplyr::filter(popstats_validation, year %in% keep_years)
ssb_fit_plot <- generate_ssb_fit_plot(
  stock_dir,
  popstats_validation,
  readRDS(pop_prop_ca_file)$pop_prop_ca
)

# =============================================================================
# Export figures and tables (same sizes / column selection as the full run)
# =============================================================================

message("Writing figures to ", out_figs, " ...")
export_plots(
  list(
    list(file = "fig-fit_plots.png", plot = fig1_fit_plots, w = 12, h = 4.5),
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
    list(file = "fig-ssb_fit_plot.png", plot = ssb_fit_plot, w = 6, h = 5)
  ),
  out_dir = out_figs
)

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

message(sprintf(
  "Done. First-%d-year validation figures and tables written under: %s",
  n_years,
  file.path(out_base, "{figures,tables}", tag)
))
