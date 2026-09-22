# figure_data_extracts

Self-contained extraction + redraw of the simplest plotted data behind five
paper figures. Nothing in the rest of the repo is modified; the figure
functions needed here were copied verbatim into `copied_functions.R`.

## Figures covered

| Figure | Plotted data extracted |
| ------ | ---------------------- |
| `fig-scenario_diff_map.png` | Per-grid-cell Δ fishing effort (closure − baseline), clipped to Q1–Q99; closure-area outlines; labelled ports |
| `fig-detail_spatial_diff_with_gradient.png` | Panel A: the same effort-difference grid (zoomed). Panel B: GAM effort response vs distance from each lease (fitted value, 95% CI, significance) |
| `fig-harbour_change_report_table_boxplot.png` | Per-simulation % change by port × metric, % change of means, significant-group flags |
| `fig-metier_change_report_table_boxplot.png` | Same, by métier |
| `figS-lease_area_adjustments.png` | Lease-area polygons for the three versions; DISPLACE graph mesh; study-area boundary; ports |
| `fig-actual_effort_OWF.png` / `fig-actual_effort_BAU.png` | Actual average annual fishing effort under each scenario (OWF = closure, BAU = baseline), drawn in the `fig-spatial_validation.png` panel-A map style on a **shared** teal→red pseudo-log colour scale |

## Scripts

1. **`01_extract_figure_data.R`** — reads the original inputs from `../data/`,
   runs the verbatim-copied figure functions (`copied_functions.R`) to compute
   the exact objects the published figures plot, and writes the simplest
   CSV/shapefile slice of each to `extracted_data/`.

2. **`02_plot_from_extracts.R`** — reads only the files in `extracted_data/`
   and redraws the five figures into `figures/`. It does not use any repo code,
   so the only thing that changed versus the paper is the starting-point data.

## Run

```sh
Rscript figure_data_extracts/01_extract_figure_data.R   # -> extracted_data/
Rscript figure_data_extracts/02_plot_from_extracts.R    # -> figures/
```

Both scripts resolve paths relative to their own location, so they can be run
from any working directory. Script 1 requires the inputs under `../data/`
(the same data the `02_paper` targets pipeline reads). Script 1 runs the GAM
gradient models, so it takes a few minutes; Script 2 is fast.

## Notes on fidelity

- The extracts are the *exact* values the published figures plot (e.g. the
  boxplots use the same per-simulation percent changes; the gradient uses the
  same GAM fitted/derivative values), so the redraws match the paper.
- Each redraw is saved at the **same width/height/DPI** as the published
  figure (300 DPI; 1800×1800, 3600×2400, 2400×3600, 2400×3600, 2100×2100
  respectively), and reproduces the figure annotations: the violin
  distribution inset and labelled ports on the spatial maps, the panel-A port
  callouts on the detail figure, the geographic/mean-based x-axis ordering,
  the bold Eureka¹ / Morro Bay² footnotes on the harbour boxplot, the
  significance asterisks, and the Version legend on the lease figure.
- They are *not* pixel-identical: this is a standalone re-draw, so text
  kerning, legend spacing, `ggrepel` placement and basemap rendering differ at
  the sub-pixel level. For byte-identical output, run the original
  `02_paper` targets pipeline instead.
- `copied_functions.R` is a verbatim copy of selected functions from
  `r/functions_paper.R`, with one addition: the change-report boxplot function
  also returns `$plot_data` (the three data frames it draws) so the extraction
  step can read them out. The source line ranges are noted at the top of that
  file.
- Shapefile field names are limited to 10 characters; short names (`base`,
  `clos`, `fe_diff_cl`) are used and mapped back to friendly names in
  `02_plot_from_extracts.R`. Per-figure x-axis ordering is stored in the
  `*__group_order.csv` files.
