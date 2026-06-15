# validation_standalone_firstN

Companion to [`../validation_standalone`](../validation_standalone). It
regenerates the **same six validation outputs** but restricting the DISPLACE
simulation to its **first `n_years` years**, with `n_years` as an input.

Like the full-period version, it does not modify any existing project code: it
*sources* `r/config.R` and `r/functions_paper.R` as-is, reads inputs from
`data/`, and writes outputs into this folder.

## Run

From the repository root:

```r
n_years <- 5                                       # number of first years to keep
source("validation_standalone_firstN/run_validation_firstN.R")
```

`n_years` defaults to `5` if not set. Each run writes into a per-N subfolder so
multiple values can coexist:

```
validation_standalone_firstN/
├── figures/first_5yr/...
└── tables/first_5yr/...
```

## How "first N years" is defined

Each simulation tstep is ~1 hour, so one year ≈ **8760 tsteps** (verified: the
13-year validation run reaches tstep ≈ 113928 ≈ 13 × 8760). The script keeps:

- **vmslike** rows with `tstep < n_years × 8760`
- **loglike** trips with `tstep_dep < n_years × 8760` (trip departure)
- **SSB** simulation truncated to the first `n_years` calendar years (it is
  year-indexed, so no rescaling is needed)

## How the comparison stays apples-to-apples (per-year averages)

The paper functions express results as annual averages by dividing by the full
**13-year** period, and the observed metrics are fixed 13-year empirical totals
that cannot be subset in time. To compare **average annual rates**:

- **simulated side** → filtered N-year total ÷ `n_years`
- **observed side** → 13-year total ÷ 13 (its true annual average, unchanged)

This is done **without editing `r/functions_paper.R`**:

1. For the spatial/fit functions that already divide the simulated side by 13,
   the script sources patched copies in which **only** the simulated-side
   `/ 13` becomes `/ n_years` (the observed-side `/ 13` is left intact). The
   patch matches the exact source lines and aborts loudly if upstream changes.
2. For the two functions that report raw period totals with no internal `/ 13`
   (`generate_validation_summary_table`, `assess_fe_within_closures`), the
   **observed** absolute totals are instead scaled by `n_years / 13` so they
   describe the same N-year window as the (already N-year) filtered simulation.
   Percentages/shares are period-invariant and left untouched. These two
   functions run completely unchanged.

## Outputs

Same set and layout as the full run, under `figures/first_<N>yr/` and
`tables/first_<N>yr/`:

| Output | File |
|---|---|
| Validation summary table | `tables/first_<N>yr/tbl-validation_summary_table.csv` |
| Lease fishing-effort summary | `tables/first_<N>yr/tbl-lease_fe_summary.csv` |
| Observed-vs-simulated fit plots | `figures/first_<N>yr/fig-fit_plots.png` |
| Spatial FE validation map | `figures/first_<N>yr/fig-spatial_validation.png` |
| Spatial FE difference map (supp.) | `figures/first_<N>yr/fig-spatial_diff_validation.png` |
| SSB fit plot | `figures/first_<N>yr/fig-ssb_fit_plot.png` |

## Prerequisites

Same as the main pipeline: `renv::restore()` (and
`renv::install("clauswilke/colorblindr")`), plus the heavy
`data/from_analysis/displace_outputs/*.rds` files placed locally (not shipped
in git — see the repo README "Data policy").
