# DISPLACE-california-paper

Reproducibility repository for the DISPLACE California offshore wind closure
paper. Contains the data, code, and pipelines needed to regenerate every
figure and table in the manuscript from the DISPLACE simulation outputs.

## Repository structure

```
DISPLACE-california-paper/
├── run.r                            # Entry point for the targets pipelines
├── _targets.yaml                    # Two-project targets configuration
├── targets_R/
│   ├── _targets_01_data_export.R    # Pipeline 1: extract data from private project
│   └── _targets_02_paper.R          # Pipeline 2: produce figures and tables
├── r/
│   ├── functions_paper.R            # All paper figure/table functions (verbatim from source)
│   └── config.R                     # Package loading and global options
├── data/
│   ├── pipeline_objects/            # .rds files exported from other analysis pipelines
│   ├── displace_outputs/            # DISPLACE simulation outputs (one .rds per run/scenario)
│   │   ├── loglike_validation.rds            # generate_loglike_validation_output()
│   │   ├── vmslike_validation.rds            # generate_vmslike_validation_output()
│   │   ├── popstats_validation.rds           # agg_pop_stats_year_sim only
│   │   ├── loglike_baseline.rds              # movement run, baseline scenario
│   │   ├── loglike_closure.rds               # movement run, closure scenario
│   │   ├── loglike_ncd_closure.rds           # no-closure-diffusion run, closure scenario
│   │   ├── vmslike_baseline.rds              # movement run, baseline scenario
│   │   ├── vmslike_closure.rds               # movement run, closure scenario
│   │   ├── vmslike_ncd_closure.rds           # no-closure-diffusion run, closure scenario
│   │   ├── popnodes_baseline.rds             # parsed popnodes_inc_simu*.dat (baseline)
│   │   ├── popnodes_closure.rds              # parsed popnodes_inc_simu*.dat (closure)
│   │   └── popnodes_ncd_closure.rds          # parsed popnodes_inc_simu*.dat (NCD closure)
│   ├── displace_raw_inputs/         # Harbour, metier, graph, and population CSVs
│   ├── stock_assessment/            # Processed stock assessment .Rds files
│   ├── shp/                         # Lease areas and spatial grid shapefiles
│   └── NE_10m_Land/                 # Natural Earth land shapefile
├── figures/                         # Generated PNGs
└── tables/                          # Generated CSVs
```

## Pipeline architecture

Two sequential targets projects defined in `_targets.yaml`:

### Pipeline 1 — `01_data_export` (private)

Extracts every input required by the paper pipeline from the private
`DISPLACE-california-analysis` project and serializes it to `data/`. It
reads from:

- The analysis project's targets stores (setup, pop, fisheries,
  data_processing) — exported as `.rds` files under `data/pipeline_objects/`.
- The DISPLACE run outputs on shared storage — **parsed** (not copied) by
  `generate_loglike_validation_output()`, `generate_vmslike_scenarios_outputs()`,
  `read_popnodes_outputs()`, etc. from `r/functions_paper.R`. One `.rds`
  file is written per (run, scenario) under `data/displace_outputs/`. No
  raw `.dat` files are kept in this repo.
- Harbour, metier, graph, and population raw input files — copied to
  `data/displace_raw_inputs/`.
- Processed stock assessment `.Rds` files — copied to `data/stock_assessment/`.
- Lease area and fishing block shapefiles — copied to `data/shp/`.

**This pipeline cannot be run by external readers** — it depends on the
private analysis project and shared storage paths. `data/` is gitignored;
the `.rds` files it produces are distributed to external reviewers
out-of-band so pipeline 02 can run independently.

### Pipeline 2 — `02_paper` (public)

Reads every input from `data/` and produces the paper's figures and tables.
This is the pipeline an external reader runs to reproduce the paper.

## Reproducing the paper

### Prerequisites

- R ≥ 4.4.3
- [Positron](https://positron.posit.co/) or RStudio (recommended)

### First-time setup

Package versions are pinned in `renv.lock`. Restore them with:

```r
renv::restore()
```

One package is GitHub-only (needed for the `"colorblindr::OkabeIto"`
palette resolved by `paletteer`):

```r
renv::install("clauswilke/colorblindr")
```

### Run

```r
source("run.r")
```

This runs pipeline 02. All figures are written to `figures/` and all
tables to `tables/`.

## Inspecting the pipeline

```r
Sys.setenv(TAR_PROJECT = "02_paper")
targets::tar_outdated()
targets::tar_visnetwork()
```
