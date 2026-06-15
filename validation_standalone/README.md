# validation_standalone

A self-contained script that regenerates **only the validation figures and
tables** of the paper, independently of the targets pipeline.

It does not modify any existing project code — it *sources* `r/config.R` and
`r/functions_paper.R` as-is, reads the required inputs from `data/`, and writes
all outputs into this folder.

## Run

From the repository root:

```r
source("validation_standalone/run_validation.R")
```

## Outputs

| Output | File |
|---|---|
| Validation summary table | `tables/tbl-validation_summary_table.csv` |
| Lease fishing-effort summary | `tables/tbl-lease_fe_summary.csv` |
| Observed-vs-simulated fit plots | `figures/fig-fit_plots.png` |
| Spatial FE validation map | `figures/fig-spatial_validation.png` |
| Spatial FE difference map (supplementary) | `figures/fig-spatial_diff_validation.png` |
| SSB fit plot | `figures/fig-ssb_fit_plot.png` |

These mirror the `tbl1_validation_summary`, `tbl2_lease_fe_summary`,
`fig1_fit_plots`, `fig2_spatial_validation`, `figS1_spatial_diff_validation`,
and `ssb_fit_plot` targets in `targets_R/_targets_02_paper.R`.

## Prerequisites

Same as the main pipeline:

- `renv::restore()` (and `renv::install("clauswilke/colorblindr")`)
- The heavy `data/from_analysis/displace_outputs/*.rds` files placed locally
  (not shipped in git — see the repo README "Data policy").
