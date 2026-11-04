# DISPLACE-westcoast-paper

Reproducibility repository for the DISPLACE US West Coast offshore wind
closure paper (Humboldt and Morro Bay lease areas). A `targets` pipeline
(`02_paper`) regenerates every figure and table of the manuscript from the
DISPLACE simulation outputs, which are run and parsed by the analysis
repository (DISPLACE-westcoast-analysis).

## Repository structure

```
DISPLACE-westcoast-paper/
├── run.r                          # Entry point: runs the pipeline through its runner
├── _targets.yaml                  # targets project 02_paper
├── targets_R/
│   ├── _targets_02_paper.R        # The pipeline: figures and tables
│   └── runners/run_paper.R        # Runs it on any machine (SLURM on sequoia)
├── r/
│   ├── config.R                   # Packages, data locations, global options
│   ├── machine.R                  # Machine detection, parallel workers, SLURM
│   ├── functions_paper.R          # Figure and table functions
│   └── functions_observed.R       # Observed data for the validation (VMS, fish tickets)
├── data/                          # Public inputs, tracked in git (see "Data")
├── figures/                       # Generated PNGs (movement_scenarios/: no-closure-diffusion run)
├── tables/                        # Generated CSVs (movement_scenarios/: no-closure-diffusion run)
└── shared -> (link, not in git)   # This machine's copy of the Nextcloud DISPLACE_owf_westcoast folder
```

## Data

The pipeline reads from two places.

**Public inputs, in `data/`** (copied from the analysis repo's `data/`, tracked
in git):

| Folder | Contents |
|---|---|
| `data/lease_areas/` | 2024 California lease areas; lease-area versions (2016-Trident, 2018, 2021-Final) |
| `data/boundaries/NE_10m_Land/` | Natural Earth land (clips the distance rings of the gradient analysis) |
| `data/populations/stock_assessment_parameters/` | Stock-assessment SSB series and female shares |
| `data/lookups/` | PacFIN gear classification |
| `data/BIA_II_WC/` | NOAA Biologically Important Areas, West Coast (BIA II) |

**Everything else, in Nextcloud** (`DISPLACE_owf_westcoast`, reached through
the `shared` link; confidential data never enter git):

| Nextcloud folder | Contents | Produced by |
|---|---|---|
| `displace_processed_outputs/<app>/<scenario>/` | DISPLACE outputs (loglike, vmslike, popstats, popnodes) of the validation run (2011-2023) and the scenario runs (2025-2034: baseline, closure, no-closure-diffusion closure), 50 replicates each, with manifests | analysis repo, model-outputs pipeline |
| `data/processed/data_processing/` | Rule-of-3 block mask, graph extent, harbours, port grouping, fishing within leases, filtered VMS pings and fish tickets, fishing time by OCS block | analysis repo, data-processing pipeline |
| `data/raw/boem_ocs_block_grid/` | BOEM OCS block grid | — |
| `displace_inputs/` | DISPLACE inputs of the applications: graph, harbour and metier names, starting abundances, habitat layers | analysis repo |
| `displace_processed_outputs/paper_processed_outputs/` | Large intermediate objects of this pipeline (effort grids, metier-level loglike tables, BIA trap effort) | this pipeline |

The targets store keeps only file paths and small objects: figure and table
targets write their PNG or CSV and return the path, and large intermediates are
saved as `.rds` in `paper_processed_outputs/`.

## Setup

Requires R 4.6.1. Package versions are pinned in `renv.lock`:

```r
renv::restore()
```

Make the `shared` link once per machine, in the repo root:

```sh
# sequoia
ln -s /home/emlab/projects/current-projects/mpa-outcomes-boem/data/DISPLACE/DISPLACE_owf_westcoast shared
# Mac
ln -s /Users/Shared/nextcloud/emlab/projects/current-projects/mpa-outcomes-boem/data/DISPLACE/DISPLACE_owf_westcoast shared
```

## Run

From the repo root, on any machine:

```sh
Rscript targets_R/runners/run_paper.R
```

or `source("run.r")` in R. The machine is detected automatically
(`r/machine.R`, as in the analysis repo):

- **sequoia**: the runner submits itself as one SLURM job (partition
  `emlab_nodes`, 8 CPUs, 256 GB) that runs 6 targets in parallel;
- **Mac**: runs here, one target at a time (a vmslike file is ~12 GB in memory);
- `DISPLACE_MACHINE` forces the machine, `PAPER_WORKERS` the number of workers.

Up-to-date targets are skipped. The log and per-target times go to
`_targets/02_paper_logs/`. A full run takes about 15 minutes on sequoia.

## Inspecting the pipeline

```r
Sys.setenv(TAR_PROJECT = "02_paper")
targets::tar_outdated()
targets::tar_visnetwork()
targets::tar_read(lease_revenue_reliance_paragraph)  # numbers for the text (confidential)
```
