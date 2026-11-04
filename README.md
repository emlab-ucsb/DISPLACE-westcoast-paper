# DISPLACE-westcoast-paper

Reproducibility repository for the DISPLACE US West Coast offshore wind
closure paper (Humboldt and Morro Bay lease areas). A `targets` pipeline
(`02_paper`) regenerates every figure and table of the manuscript from the
DISPLACE simulation outputs, which are run and parsed by the analysis
repository (DISPLACE-westcoast-analysis).

## Repository structure

```
DISPLACE-westcoast-paper/
├── main.tex                       # Manuscript source, compiled on Overleaf (see "Manuscript")
├── bibliography.bib               # BibTeX references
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
| `data/populations/stock_assessment_parameters/` | Stock-assessment parameters: SSB series and female shares, growth, natural mortality, length-weight, maturity, selectivity, numbers at length, stock-recruit |
| `data/populations/prices/` | Ex-vessel price of each stock used in the simulations (DISPLACE input `Stock_prices_data.csv`) |
| `data/lookups/` | PacFIN gear classification |
| `data/BIA_II_WC/` | NOAA Biologically Important Areas, West Coast (BIA II) |

**Everything else, in Nextcloud** (`DISPLACE_owf_westcoast`, reached through
the `shared` link; confidential data never enter git):

| Nextcloud folder | Contents | Produced by |
|---|---|---|
| `displace_processed_outputs/<app>/<scenario>/` | DISPLACE outputs (loglike, vmslike, popstats, popnodes) of the validation run (2011-2023) and the scenario runs (2025-2034: baseline, closure, no-closure-diffusion closure), 50 replicates each, with manifests | analysis repo, model-outputs pipeline |
| `data/processed/data_processing/` | Rule-of-3 block mask, graph extent, harbours, port grouping, fishing within leases, filtered VMS pings and fish tickets, full PacFIN fish tickets (DTS fleet figures), fishing time by OCS block | analysis repo, data-processing pipeline |
| `data/raw/boem_ocs_block_grid/` | BOEM OCS block grid | — |
| `displace_inputs/` | DISPLACE inputs of the applications: graph, harbour and metier names, starting abundances, habitat layers | analysis repo |
| `displace_processed_outputs/paper_processed_outputs/` | Large intermediate objects of this pipeline (effort grids, metier-level loglike tables, BIA trap effort) | this pipeline |

The targets store keeps only file paths and small objects: figure and table
targets write their PNG or CSV and return the path, and large intermediates are
saved as `.rds` in `paper_processed_outputs/`.

One figure is not made here: `figures/figS6-movement_ratios_check_1980_2010.png`
(the check of the diffusion parameters) is copied from the analysis repo, where
a standalone script makes it (`r/diffussion_params_scripts/calculate_diffusion_params.R`).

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

## Manuscript

`main.tex` is the manuscript. Overleaf compiles it through its GitHub sync: the
Overleaf project is linked to this repository and reads the files on `main`.
The manuscript reads the pipeline's outputs directly, figures from `figures/`
with `\includegraphics` and tables from the CSVs in `tables/` with the
`\csvtable` macro defined in `main.tex` (the `datatool` package). Re-running the
pipeline and syncing therefore updates the paper, with nothing copied by hand.

To sync, in Overleaf's menu, GitHub:

- **Pull GitHub changes into Overleaf** after pushing new figures or tables;
- **Push Overleaf changes to GitHub** after editing the text there. Overleaf
  commits to `main`, so run `git pull` locally before pushing.

Overleaf pulls everything that changed since its last sync, and a re-rendered
PNG is rewritten wholesale, so push pipeline outputs in modest batches. Figures
differ slightly between machines (fonts, GDAL/PROJ versions), so render the
synced figures on one machine.

## Inspecting the pipeline

```r
Sys.setenv(TAR_PROJECT = "02_paper")
targets::tar_outdated()
targets::tar_visnetwork()
targets::tar_read(lease_revenue_reliance_paragraph)  # numbers for the text (confidential)
```
