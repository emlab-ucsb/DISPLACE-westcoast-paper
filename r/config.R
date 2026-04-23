####
#### ENVIRONMENT ----
####
#
# Loads every package the pipeline-02 code path needs. Installation is
# managed by renv — see renv.lock. Run renv::restore() on a new machine.

required_version <- "4.4.3"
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
#### GLOBAL OPTIONS ----
####

# Spherical geometry off: sf delegates st_make_valid() to lwgeom when s2
# is disabled, matching the source analysis project's behavior.
suppressPackageStartupMessages({
  sf::sf_use_s2(FALSE)
})
