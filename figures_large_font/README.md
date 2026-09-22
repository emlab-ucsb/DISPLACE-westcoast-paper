# figures_large_font/

Large-type copies of eight published figures, for slides and posters. Nothing
here touches `figures/` or the targets pipeline; the `movement_scenarios/`
subfolder mirrors the one under `figures/`.

| Figure | Built by |
| --- | --- |
| `figS-lease_area_adjustments.png` | `make_figS-lease_area_adjustments_large_font.R` |
| `fig-scenario_diff_map.png` | `make_other_figures_large_font.R` |
| `fig-detail_spatial_diff_with_gradient.png` | `make_other_figures_large_font.R` |
| `fig-harbour_change_report_table_boxplot.png` | `make_other_figures_large_font.R` |
| `fig-metier_change_report_table_boxplot.png` | `make_other_figures_large_font.R` |
| `fig-which_lease_change_report_table_boxplot.png` | `make_other_figures_large_font.R` |
| `movement_scenarios/fig-comparison_slope_scenario_vs_ncdscenario.png` | `make_other_figures_large_font.R` |
| `movement_scenarios/fig-detail_ncd_spatial_diff_with_gradient_humboldt.png` | `make_other_figures_large_font.R` |

```sh
Rscript figures_large_font/make_figS-lease_area_adjustments_large_font.R
Rscript figures_large_font/make_other_figures_large_font.R
```

Each figure keeps the published size (inches) and dpi, so the type is larger
relative to the page rather than the whole figure being scaled up.

## How the fonts are enlarged

`make_figS-lease_area_adjustments_large_font.R` is a copy of
`generate_lease_area_adjustments_figure()` (`r/functions_paper.R`) with its font
sizes collected into an `fs` list at the top. It reads the same local data files
the pipeline feeds that function.

`make_other_figures_large_font.R` reads the finished plot objects from the
`_targets/02_paper` store — the same store that produced the published PNGs —
and takes one of two routes:

* **Plain ggplot objects** (the three boxplots): their theme and layer text
  sizes are multiplied in place by `scale_fonts.R`. Composition is untouched.
* **cowplot compositions** (the two spatial figures): `cowplot::draw_plot()`
  turns each sub-plot into a gtable when the figure is assembled, freezing the
  cell sizes computed for the original fonts, so text cannot be enlarged after
  the fact. Instead the generating functions' source text is read from
  `r/functions_paper.R` and their font-size literals are multiplied before the
  functions are re-run. `r/functions_paper.R` therefore stays the single source
  of truth; each substitution asserts how many literals it expects, so an edit
  there fails loudly rather than silently leaving a font unscaled.

## Changing the scale

`FONT_SCALE` (default 1.5) can be overridden per run, as can the closure-outline
thickness (default 2x the published width, on the two spatial maps only):

```sh
LF_SCALE=1.3 Rscript figures_large_font/make_other_figures_large_font.R
LF_LEGEND_SCALE=2 Rscript figures_large_font/make_other_figures_large_font.R
LF_CLOSURE_LW_SCALE=3 Rscript figures_large_font/make_other_figures_large_font.R
LF_KEEP_INSET=1 Rscript figures_large_font/make_other_figures_large_font.R
LF_ONLY=harbour Rscript figures_large_font/make_other_figures_large_font.R
```

The boxplot legends take their own factor, `LF_LEGEND_SCALE` (default 1.8 of the
published 9 pt, against 1.5 for the rest of the type) — their text was the
smallest thing on those figures. The key boxes grow with it, capped at 1.5 so the
legend row stays inside the margins: it spans 82% of the 8 in canvas at 1.8, and
about 1.43x more than that would overrun.

Category labels the figure already sets in bold — Eureka and Morro Bay, the ports
closest to the lease areas — are pulled further out of the crowd: plain names
shrink to 11 pt (`LF_AXIS_LABEL_SCALE`) and the bold ones grow to 16 pt
(`LF_AXIS_HIGHLIGHT_SCALE`). Which labels those are is read from the plot's own
per-label `face` vector, not named in the script, so it follows the figure.

```sh
LF_AXIS_HIGHLIGHT_SCALE=1.5 Rscript figures_large_font/make_other_figures_large_font.R
```

The scenario map's floating violin inset ("Full distribution of Δ average annual
effort") is dropped; `LF_KEEP_INSET=1` brings it back, with the enlarged type and
the slightly larger inset box it needs. The colourbar's own Q1/Q99 end labels are
part of the legend and stay either way.

`LF_SCALE=1 LF_CLOSURE_LW_SCALE=1 LF_KEEP_INSET=1` reproduces the published
figures pixel-for-pixel — verified for all five — which is what makes "only the
type, the closure outlines and the dropped inset changed" checkable.

The full-area map does not set a linewidth on its closure layer, so there the
argument is inserted rather than multiplied, over a default of 0.25. That 0.25
was measured off the published PNG (blue-pixel count), because an explicit 1.0
renders 3.9x as much blue as the published default does.

## Where type could not simply be scaled

A few labels sit hard against a panel edge, so they are capped (each cap is
measured, and each collapses to 1 at `LF_SCALE=1`):

* Boxplot facet titles stop at 14 pt: `"Revenue from non-DTS species (%)"` is
  2.82 in at 12 pt against a 3.48 in panel.
* The slope comparison figure enlarges *only* its y-axis metric names; the
  legend, x-axis text and asterisks stay at published size. Its legend could not
  have grown anyway — the two guides sit side by side and already fill 72% of the
  canvas at 9 pt, ending 33 px from the edge. Two knock-on fixes: the y scale's
  padding drops from 1.5 categories at each end to 0.6 (ggplot2's own discrete
  default) so the x axis sits close to the data instead of floating below it, and
  the legend is centred on the plot rather than on the panel, since the wider
  y labels shift the panel right far enough to clip "Increase" off the canvas.
  Its colour-legend title is also reworded, "Change direction:" in the published
  figure to "Direction change:" here (`guide_titles` in the figure's spec, which
  renames the scale — a scale's own `name` beats anything `labs()` sets). Like
  the two fixes above it applies only above `LF_SCALE` 1.05, so the pixel-for-
  pixel reproduction at `LF_SCALE=1` is unaffected.
* The ncd Humboldt figure comes out of the same patched generator as
  `fig-detail_spatial_diff_with_gradient.png`, so it picks up the same thicker
  closure outline; `LF_CLOSURE_LW_SCALE=1` opts out.
* The harbour figure's bold port names stop at 16 pt, against 11 pt for the plain
  ones. The limit is collision, not the canvas: rotated 45 deg, adjacent labels
  are only about 62 px apart (87 px of tick spacing times sin 45), and at 18/13 pt
  "Morro Bay" ran into "Santa Barbara".
* Port labels on the detail maps stop at 1.25x: `"Crescent City"` already
  reaches the panel edge in the published figure.
* On the scenario map these apply only with `LF_KEEP_INSET=1`: the distribution
  inset's title takes 1.25x and the inset box grows from 0.40 x 0.17 to
  0.45 x 0.20 of the canvas (rightwards, over empty background) to fit the larger
  title and axis numbers, and the Q1/Q99 labels' `vjust` shrinks by the font
  factor so they stay inside the panel.
* On the lease-area figure, panel A's west margin grows from 1.0 deg to 1.9 deg
  (the lease-area labels would run off the panel), the insets shrink slightly
  after their graticule labels were dropped, and the legend box is widened.
