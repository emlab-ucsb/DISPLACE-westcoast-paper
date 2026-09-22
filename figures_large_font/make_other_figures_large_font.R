# make_other_figures_large_font.R
# ---------------------------------------------------------------------------
# Re-draws five published figures with every font enlarged by FONT_SCALE,
# leaving the composition alone. Nothing in figures/ or in the targets
# pipeline is touched; output goes to figures_large_font/.
#
#   fig-harbour_change_report_table_boxplot.png
#   fig-metier_change_report_table_boxplot.png
#   fig-which_lease_change_report_table_boxplot.png
#   fig-scenario_diff_map.png
#   fig-detail_spatial_diff_with_gradient.png
#
# Two different routes are needed, because of how the plots are built:
#
#   * The three boxplots are plain ggplot objects, so the finished target
#     objects are read from the 02_paper store and their fonts scaled in
#     place (see scale_fonts.R). Byte-identical composition guaranteed.
#
#   * The two spatial figures are cowplot compositions: cowplot::draw_plot()
#     converts each sub-plot to a gtable when the figure is assembled, which
#     freezes the row/column sizes computed for the ORIGINAL font sizes.
#     Enlarging text afterwards would just overflow those cells, so instead
#     the generating functions in r/functions_paper.R are re-run with their
#     font-size literals multiplied by FONT_SCALE. The functions are not
#     copied here: their source text is read from r/functions_paper.R and
#     patched, so functions_paper.R stays the single source of truth and any
#     future edit to it either flows through or fails loudly (each pattern
#     asserts how many literals it expects to find).
#
# Requires a built _targets/02_paper store (the same one that produced the
# published figures).
#
# Run:  Rscript figures_large_font/make_other_figures_large_font.R
# Env:  LF_SCALE (default 1.5), LF_OUT_DIR, LF_ONLY (substring filter)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here)
  library(targets)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(cowplot)
  library(scales)
  library(ggrepel)
  library(ggnewscale)
  library(patchwork)
  library(paletteer)
  library(classInt)
  library(ggallin)
})

sf::sf_use_s2(FALSE)
Sys.setenv(TAR_PROJECT = "02_paper")
source(here::here("figures_large_font", "scale_fonts.R"))

getenv_num <- function(nm, default) {
  v <- Sys.getenv(nm, unset = NA_character_)
  if (is.na(v) || !nzchar(v)) default else as.numeric(v)
}

FONT_SCALE <- getenv_num("LF_SCALE", 1.5)

# A few pieces of text sit hard against something and cannot take the full
# factor. Each cap is measured, not guessed, and each collapses to 1 when
# FONT_SCALE is 1 so the figures still reproduce the published ones exactly.
#
#   strip labels of the 8 in wide boxplots: "Revenue from non-DTS species (%)"
#     is 2.82 in at 12 pt against a 3.48 in panel, so 14 pt is the ceiling.
#   title of the distribution inset on the scenario map: grows with the inset
#     box, which is widened below only as far as the map allows.
#   repelled port labels on the detail maps: "Crescent City" already reaches
#     the panel edge, so it can take about a quarter more.
BOXPLOT_STRIP_SCALE <- min(FONT_SCALE, 14 / 12)

# The boxplot legends take a bigger bump than the rest of the type: their 9 pt
# text is the smallest thing on those figures. At FONT_SCALE = 1.5 the legend
# row already spans 68% of the 8 in canvas, so it can take about 1.43x more
# before it overruns; 1.8 (of the published 9 pt) leaves room for the key
# boxes, which grow too but are capped so the row stays inside the margins.
LEGEND_SCALE <- if (FONT_SCALE > 1.05) {
  getenv_num("LF_LEGEND_SCALE", 1.8)
} else {
  FONT_SCALE
}
LEGEND_KEY_SCALE <- min(LEGEND_SCALE, 1.5)

# Category labels that the figure already singles out in bold -- Eureka and
# Morro Bay, the ports closest to the lease areas, on the harbour figure -- are
# pulled further out of the crowd: the plain names shrink relative to the global
# factor and the bold ones grow past it. Multiples of the published 12 pt.
#
# The ceiling here is collision, not the canvas: the labels are rotated 45 deg,
# which leaves only about 62 px between adjacent ones (87 px of tick spacing
# times sin 45). 18 pt bold against 13 pt plain clears that; 22 pt ran "Morro
# Bay" into "Santa Barbara".
AXIS_LABEL_SCALE <- if (FONT_SCALE > 1.05) {
  getenv_num("LF_AXIS_LABEL_SCALE", 11 / 12)
} else {
  FONT_SCALE
}
AXIS_HIGHLIGHT_SCALE <- if (FONT_SCALE > 1.05) {
  getenv_num("LF_AXIS_HIGHLIGHT_SCALE", 16 / 12)
} else {
  FONT_SCALE
}
INSET_TITLE_SCALE <- min(FONT_SCALE, 1.25)
REPEL_LABEL_SCALE <- min(FONT_SCALE, 1.25)

# Thickness of the blue closure-area outlines on the two spatial maps,
# relative to the published 0.5. Independent of FONT_SCALE.
CLOSURE_LW_SCALE <- getenv_num("LF_CLOSURE_LW_SCALE", 2)

# The scenario map's floating "Full distribution of Δ average annual effort"
# violin inset is dropped by default; set LF_KEEP_INSET=1 to keep it. The
# colourbar's own Q1/Q99 end labels are part of the legend and stay either way.
KEEP_INSET <- nzchar(Sys.getenv("LF_KEEP_INSET"))
# The linewidth the full-area map's closure layer inherits from the geom
# default instead of setting it explicitly. Measured from the published PNG by
# blue-pixel count, not assumed: an explicit 1.0 renders 3.9x as much blue.
CLOSURE_LW_DEFAULT <- 0.25
out_dir <- Sys.getenv("LF_OUT_DIR", unset = here::here("figures_large_font"))
only <- Sys.getenv("LF_ONLY", unset = "")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

wanted <- function(file) !nzchar(only) || grepl(only, file, fixed = TRUE)

save_fig <- function(plot, file, w, h, subdir = NULL) {
  dir <- if (is.null(subdir)) out_dir else file.path(out_dir, subdir)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, file)
  ggplot2::ggsave(path, plot, width = w, height = h, dpi = 300, bg = "white")
  message("  wrote ", path)
}

message("Font scale: ", FONT_SCALE, " | output: ", out_dir)

# ===========================================================================
# Part 1 -- plain ggplot targets: scale the finished objects
# ===========================================================================
# `element` is the list element of the target that holds the plot.
plain_specs <- list(
  list(
    target = "harbour_change_report_table_boxplot", element = "change_plot",
    file = "fig-harbour_change_report_table_boxplot.png", w = 8, h = 12
  ),
  list(
    target = "metier_change_report_table_boxplot", element = "change_plot",
    file = "fig-metier_change_report_table_boxplot.png", w = 8, h = 12
  ),
  list(
    target = "which_lease_change_report_table_boxplot", element = "change_plot",
    file = "fig-which_lease_change_report_table_boxplot.png", w = 8, h = 12
  ),
  list(
    target = "scenario_summary_slope_plot", element = "slope_plot",
    file = "fig-comparison_slope_scenario_vs_ncdscenario.png", w = 8, h = 5,
    subdir = "movement_scenarios",
    # Only the y-axis metric names grow here; everything else stays at its
    # published size. (Its legend could not take an enlargement anyway: the two
    # guides sit side by side and already fill 72% of the canvas at 9 pt,
    # ending 33 px from the edge.)
    scale_only = "axis.text.y",
    # The y scale pads 1.5 categories at each end, which leaves the x axis
    # floating well below the last row; 0.6 is ggplot2's own discrete default.
    y_expand_add = 0.6,
    # Wider y labels push the panel right, and with it a legend that is centred
    # on the panel by default -- enough to clip "Increase" off the canvas.
    # Centring on the plot instead keeps the published look and fits.
    extra_theme = ggplot2::theme(legend.location = "plot"),
    # Legend title wording, for the slide copy only: the published figure's
    # "Change direction:" reads better as "Direction change:".
    guide_titles = c(colour = "Direction change:")
  )
)

for (spec in plain_specs) {
  if (!wanted(spec$file)) next
  message("\n[", spec$file, "] reading target ", spec$target, " ...")
  obj <- targets::tar_read_raw(spec$target)
  orig <- obj[[spec$element]]

  if (!is.null(spec$scale_only)) {
    # Enlarge just the named theme elements, leaving the rest of the figure --
    # legend, other axis text, layer text -- at its published size.
    elements <- lapply(spec$scale_only, function(nm) {
      ggplot2::element_text(size = orig$theme[[nm]]$size * FONT_SCALE)
    })
    names(elements) <- spec$scale_only
    p <- orig + do.call(ggplot2::theme, elements)
  } else {
    p <- scale_plot_fonts(
      orig,
      FONT_SCALE,
      element_scales = list(
        strip.text = BOXPLOT_STRIP_SCALE,
        legend.text = LEGEND_SCALE,
        legend.title = LEGEND_SCALE
      ),
      key_scale = LEGEND_KEY_SCALE
    )
  }

  # The figures that highlight a category carry a per-label `face` vector in
  # axis.text.x, so the emphasis is read from the plot rather than named here.
  # A vector `size` recycles over the labels in the same (break) order.
  faces <- trimws(orig$theme$axis.text.x$face)
  base_pt <- orig$theme$axis.text.x$size
  if (length(faces) > 1 && any(faces == "bold") && is.numeric(base_pt)) {
    p <- p + ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = base_pt * ifelse(
        faces == "bold", AXIS_HIGHLIGHT_SCALE, AXIS_LABEL_SCALE
      ))
    )
    message("  emphasised ", sum(faces == "bold"), " of ", length(faces),
            " axis labels")
  }

  # Layout tweaks that exist only in the large-type copy.
  if (FONT_SCALE > 1.05) {
    if (!is.null(spec$extra_theme)) p <- p + spec$extra_theme
    if (!is.null(spec$y_expand_add)) {
      y_scale <- p$scales$get_scales("y")
      if (!is.null(y_scale)) {
        y_scale$expand <- ggplot2::expansion(add = spec$y_expand_add)
      }
    }
    # Retitle a guide by renaming its scale: the scale's own `name` beats
    # anything labs() would set, so it has to be the thing that changes.
    for (aes_nm in names(spec$guide_titles)) {
      sc <- p$scales$get_scales(aes_nm)
      if (is.null(sc)) {
        stop("no ", aes_nm, " scale to retitle on ", spec$file)
      }
      message("  retitled ", aes_nm, " legend: ", sc$name, " -> ",
              spec$guide_titles[[aes_nm]])
      sc$name <- spec$guide_titles[[aes_nm]]
    }
  }

  save_fig(p, spec$file, spec$w, spec$h, spec$subdir)
  rm(obj, orig, p)
  gc(FALSE)
}

# ===========================================================================
# Part 2 -- cowplot-composed spatial figures: re-run the generators with
#           their font-size literals scaled
# ===========================================================================
need_base_maps <- wanted("fig-scenario_diff_map.png") ||
  wanted("fig-detail_spatial_diff_with_gradient.png")
need_ncd_maps <- wanted("fig-detail_ncd_spatial_diff_with_gradient_humboldt.png")

if (need_base_maps || need_ncd_maps) {
  message("\nLoading r/functions_paper.R ...")
  source(here::here("r", "functions_paper.R"))

  fn_lines <- readLines(here::here("r", "functions_paper.R"), warn = FALSE)

  # Source text of one top-level function, from its signature to the first
  # line that closes it in column 1.
  fn_source <- function(name) {
    start <- grep(paste0("^", name, " <- function\\("), fn_lines)
    if (length(start) != 1L) {
      stop("could not locate a unique definition of ", name)
    }
    closes <- grep("^\\}", fn_lines)
    end <- closes[closes > start][1]
    if (is.na(end)) stop("could not find the end of ", name)
    paste(fn_lines[start:end], collapse = "\n")
  }

  # Rewrite whatever `pattern` captures (one capture group): the captured
  # number multiplied by `f`, or replaced by the number `set`, or replaced by
  # the string `text`. Errors unless the pattern matches exactly `n_expected`
  # times, so a change in functions_paper.R can never silently leave a font
  # unscaled.
  rewrite_captured <- function(txt, pattern, n_expected, what,
                               f = NULL, set = NULL, text = NULL) {
    m <- gregexpr(pattern, txt, perl = TRUE)[[1]]
    n <- if (m[1] == -1L) 0L else length(m)
    if (n != n_expected) {
      stop(sprintf(
        "font patch '%s' matched %d literal(s), expected %d",
        what, n, n_expected
      ))
    }
    starts <- attr(m, "capture.start")[, 1]
    lens <- attr(m, "capture.length")[, 1]
    # Walk backwards so the offsets of earlier matches stay valid.
    for (i in rev(seq_len(n))) {
      captured <- substr(txt, starts[i], starts[i] + lens[i] - 1L)
      new <- if (!is.null(text)) {
        text
      } else if (!is.null(set)) {
        format(set, trim = TRUE)
      } else {
        format(as.numeric(captured) * f, trim = TRUE)
      }
      txt <- paste0(
        substr(txt, 1L, starts[i] - 1L),
        new,
        substr(txt, starts[i] + lens[i], nchar(txt))
      )
    }
    txt
  }

  patch_fn <- function(name, patches) {
    txt <- fn_source(name)
    for (pat in patches) {
      txt <- rewrite_captured(
        txt, pat$p, pat$n, pat$what,
        f = pat$f, set = pat$set, text = pat$text
      )
    }
    eval(parse(text = txt), envir = globalenv())
    message("  patched ", name)
  }

  # Font-size literals in generate_scenario_diff_maps(). Point and line sizes
  # (geom_sf(size = 1.5) port dots, geom_point(size = 2) markers,
  # segment.size) are deliberately NOT in this list -- scaling those would
  # change the composition rather than the type.
  sdm_patches <- list(
    # theme / guide text written as element_text(size = N, ...)
    list(p = "element_text\\(\\s*size = ([0-9.]+)", n = 9, f = FONT_SCALE,
         what = "element_text sizes"),
    # strip.text of the distribution inset, written with size last
    list(p = "face = \"bold\",\\s*size = ([0-9.]+)", n = 1,
         f = INSET_TITLE_SCALE, what = "distribution inset title"),
    # base size of the distribution inset (its axis numbers)
    list(p = "theme_bw\\(base_size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "theme_bw base_size"),
    # geom_sf_text() port labels on the full-area map
    list(p = "bg\\.r = 0\\.1,\\s*size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "port label size"),
    # annotate("text") Q1/Q99 markers on the distribution inset. vjust is in
    # multiples of the text height, so it has to shrink by the same factor or
    # the labels slide out of the panel and get clipped.
    list(p = "vjust = ([0-9.]+),\\s*size = [0-9.]+,\\s*color = \"red\"", n = 2,
         f = 1 / FONT_SCALE, what = "Q1/Q99 vjust"),
    list(p = "size = ([0-9.]+),\\s*color = \"red\"", n = 2, f = FONT_SCALE,
         what = "Q1/Q99 annotation sizes"),
    # ggrepel port labels on the detail maps
    list(p = "size = ([0-9.]+),\\s*segment\\.size", n = 1,
         f = REPEL_LABEL_SCALE, what = "repelled port label size")
  )

  # Drop the floating violin inset from the full-area map. The font patches
  # above still apply to the inset's own code, so LF_KEEP_INSET=1 brings it
  # back with the enlarged type.
  if (!KEEP_INSET) {
    sdm_patches <- c(sdm_patches, list(list(
      p = "(\\+\\s*cowplot::draw_plot\\(\\s*diff_distribution,[^()]*\\))",
      n = 1, text = "", what = "distribution inset removal"
    )))
  }

  # The distribution inset is placed at a fixed size on the canvas, so it also
  # needs a little more room for the enlarged title and axis numbers. Tuned at
  # FONT_SCALE = 1.5; it grows to the right, over empty background.
  if (KEEP_INSET && FONT_SCALE > 1.05) {
    sdm_patches <- c(sdm_patches, list(
      list(p = "diff_distribution,\\s*x = [0-9.]+,\\s*y = [0-9.]+,\\s*width = ([0-9.]+)",
           n = 1, set = 0.45, what = "inset width"),
      list(p = "diff_distribution,\\s*x = [0-9.]+,\\s*y = [0-9.]+,\\s*width = [0-9.]+,\\s*height = ([0-9.]+)",
           n = 1, set = 0.20, what = "inset height")
    ))
  }

  # Thicker blue closure-area outlines. The zoomed maps set linewidth
  # explicitly; the full-area map leaves it at the geom default, so there the
  # argument has to be inserted.
  if (CLOSURE_LW_SCALE > 1.05) {
    closure_lw <- format(CLOSURE_LW_DEFAULT * CLOSURE_LW_SCALE, trim = TRUE)
    sdm_patches <- c(sdm_patches, list(
      list(
        p = paste0(
          "data = closure_areas_sf,\\s*fill = \"white\",\\s*",
          "color = \"blue\",\\s*(alpha = 0\\.1)"
        ),
        n = 1,
        text = paste0("alpha = 0.1,\n      linewidth = ", closure_lw),
        what = "full-area closure outline width"
      ),
      list(
        p = paste0(
          "data = lease_geom,\\s*fill = NA,\\s*color = \"blue\",\\s*",
          "linewidth = ([0-9.]+)"
        ),
        n = 1, f = CLOSURE_LW_SCALE,
        what = "zoomed closure outline width"
      )
    ))
  }

  patch_fn("generate_scenario_diff_maps", sdm_patches)

  # Font-size literals in generate_detail_spatial_diff_with_gradient():
  # the rotated shared y-axis label and the A/B panel tags.
  patch_fn("generate_detail_spatial_diff_with_gradient", list(
    list(p = "angle = 90,\\s*size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "shared y-label size"),
    list(p = "label_size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "panel tag size")
  ))

  # The ncd (no-catch-driven-movement) figure's panel A comes from the same
  # generator run on the ncd effort layers, and its own composition function
  # carries the same two font literals as its sibling.
  patch_fn("generate_detail_spatial_diff_with_gradient_humboldt", list(
    list(p = "angle = 90,\\s*size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "shared y-label size"),
    list(p = "label_size = ([0-9.]+)", n = 1, f = FONT_SCALE,
         what = "panel tag size")
  ))

  # Same non-effort inputs for both the base and the ncd run.
  diff_map_args <- list(
    closure_areas_file = here::here(
      "data", "from_analysis", "shp", "ca_lease_areas_2024.shp"
    ),
    mask_3rule = readRDS(here::here(
      "data", "from_analysis", "pipeline_objects", "mask_3rule.rds"
    )),
    land_map_file = here::here(
      "data", "repo_native", "NE_10m_Land", "ne_10m_land.shp"
    ),
    harbors_oi = readRDS(here::here(
      "data", "from_analysis", "pipeline_objects", "generate_harbors_oi.rds"
    ))
  )
  build_diff_maps <- function(closure_target, baseline_target) {
    do.call(generate_scenario_diff_maps, c(
      list(
        vmslike_scenario_closure_sf = targets::tar_read_raw(closure_target),
        vmslike_scenario_baseline_sf = targets::tar_read_raw(baseline_target)
      ),
      diff_map_args,
      list(rule_3 = TRUE)
    ))
  }

  # Response curves are plain ggplots, so they are scaled in place before the
  # (patched) compositions run.
  scaled_gradient_plots <- function(target) {
    g <- targets::tar_read_raw(target)
    g$response_humboldt <- scale_plot_fonts(g$response_humboldt, FONT_SCALE)
    g$response_morrobay <- scale_plot_fonts(g$response_morrobay, FONT_SCALE)
    g
  }

  if (need_base_maps) {
    message("\nReading spatial inputs ...")
    scenario_diff_maps_lf <- build_diff_maps(
      "vmslike_scenario_closure_sf", "vmslike_scenario_baseline_sf"
    )
    gc(FALSE)
  }

  if (wanted("fig-scenario_diff_map.png")) {
    message("\n[fig-scenario_diff_map.png] ...")
    save_fig(
      scenario_diff_maps_lf$full_spatial_diff_figure,
      "fig-scenario_diff_map.png", 6, 6
    )
  }

  if (wanted("fig-detail_spatial_diff_with_gradient.png")) {
    message("\n[fig-detail_spatial_diff_with_gradient.png] ...")
    detail <- generate_detail_spatial_diff_with_gradient(
      scenario_diff_maps_lf,
      scaled_gradient_plots("gradient_fe_plots")
    )
    save_fig(detail, "fig-detail_spatial_diff_with_gradient.png", 12, 8)
    rm(detail)
    gc(FALSE)
  }

  if (need_ncd_maps) {
    message("\n[fig-detail_ncd_spatial_diff_with_gradient_humboldt.png] ...")
    if (exists("scenario_diff_maps_lf", inherits = FALSE)) {
      rm(scenario_diff_maps_lf)
      gc(FALSE)
    }
    ncd_diff_maps_lf <- build_diff_maps(
      "vmslike_ncdscenario_closure_sf", "vmslike_ncdscenario_baseline_sf"
    )
    gc(FALSE)
    detail_ncd <- generate_detail_spatial_diff_with_gradient_humboldt(
      ncd_diff_maps_lf,
      scaled_gradient_plots("ncd_gradient_fe_plots"),
      # Reference run: only its data is used, for the comparison curve.
      targets::tar_read_raw("gradient_fe_plots")
    )
    save_fig(
      detail_ncd, "fig-detail_ncd_spatial_diff_with_gradient_humboldt.png",
      10, 5, "movement_scenarios"
    )
  }
}

message("\nDone.")
