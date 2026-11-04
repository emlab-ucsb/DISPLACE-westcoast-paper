####
#### ENVIRONMENT ----
####
#
# Loads every package the pipeline-02 code path needs. Installation is
# managed by renv — see renv.lock. Run renv::restore() on a new machine.

required_version <- "4.6.1"
if (getRversion() < required_version) {
  stop(sprintf(
    "This project requires R %s or higher. You have %s.",
    required_version, getRversion()
  ))
}

suppressPackageStartupMessages({
  # Pipeline infrastructure
  library(targets)
  library(tarchetypes)
  library(here)
  library(glue)

  # Spatial
  library(sf)
  library(lwgeom)

  # Tidyverse + rlang (used directly)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(readr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(rlang)

  # Stats / models
  library(mgcv)
  library(broom)
  library(gratia)

  # Plotting
  library(cowplot)
  library(patchwork)
  library(scales)
  library(ggrepel)
  library(ggnewscale)
  library(paletteer)
  library(classInt)

  # Other
  library(data.table)
  library(maps)
})

####
#### DATA LOCATIONS ----
####

# The DISPLACE outputs are parsed by the analysis repo
# (DISPLACE-westcoast-analysis, targets_R/_targets_model_outputs.R) and live
# in Nextcloud, in DISPLACE_owf_westcoast/displace_processed_outputs/. This
# repo only reads them. As in the analysis repo's r/config.R, the path is the
# same on every machine: a link named "shared" in the repo root (gitignored),
# made once per machine, points to that machine's copy of
# DISPLACE_owf_westcoast:
#   sequoia: ln -s /home/emlab/projects/current-projects/mpa-outcomes-boem/data/DISPLACE/DISPLACE_owf_westcoast shared
#   Mac:     ln -s /Users/Shared/nextcloud/emlab/projects/current-projects/mpa-outcomes-boem/data/DISPLACE/DISPLACE_owf_westcoast shared
# The targets store records file paths, so relative paths keep it valid on
# every machine (the data must be the same copy). Run from the repo root.
# Without the link, DISPLACE_OWF_DATA_DIR (the path of DISPLACE_owf_westcoast/data,
# as in the analysis repo) still works, with absolute paths that make the
# store machine-specific.
nextcloud_data_dir <- if (dir.exists(file.path("shared", "data"))) {
  file.path("shared", "data")
} else if (nzchar(Sys.getenv("DISPLACE_OWF_DATA_DIR"))) {
  warning(
    "No 'shared' link in ", getwd(), ": using DISPLACE_OWF_DATA_DIR (absolute ",
    "paths; the targets store is then specific to this machine)",
    call. = FALSE
  )
  Sys.getenv("DISPLACE_OWF_DATA_DIR")
} else {
  stop(
    "No data folder: make the link 'shared' in the repo root to this machine's ",
    "DISPLACE_owf_westcoast folder (see r/config.R), and run from the repo root",
    call. = FALSE
  )
}
# The DISPLACE outputs parsed for the paper, one folder per run and scenario
# (<app>/<scenario>/), each with <type>_<suffix>.rds and manifest_<suffix>.csv
displace_processed_outputs_dir <- file.path(
  dirname(nextcloud_data_dir), "displace_processed_outputs"
)
# The DISPLACE inputs of every application (DISPLACE_raw_inputs/<app>/,
# DISPLACE_processed_inputs/DISPLACE_input_<app>/)
displace_inputs_dir <- file.path(dirname(nextcloud_data_dir), "displace_inputs")
# The large intermediate objects of pipeline 02 (effort grids, metier-level
# loglike tables, ...), saved as .rds by the targets that build them and read
# by the targets that use them, as the analysis repo does with its processed
# outputs: the targets store keeps only their paths, not the objects.
paper_processed_outputs_dir <- file.path(
  displace_processed_outputs_dir, "paper_processed_outputs"
)

# The machine and how pipeline 02 runs on it (workers, SLURM): r/machine.R
source(file.path("r", "machine.R"), local = TRUE)

####
#### GLOBAL OPTIONS ----
####

# Spherical geometry off: sf delegates st_make_valid() to lwgeom when s2
# is disabled, matching the source analysis project's behavior.
suppressPackageStartupMessages({
  sf::sf_use_s2(FALSE)
})
