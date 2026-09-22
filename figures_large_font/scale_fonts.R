# scale_fonts.R
# ---------------------------------------------------------------------------
# Helpers to enlarge every font in an existing ggplot object by a constant
# factor, leaving the composition untouched.
#
# Two kinds of text have to be handled:
#   1. theme text  -- element_text(size = ...) entries in the plot's theme.
#      Absolute (pt) sizes are multiplied; rel() sizes are left alone, since
#      they already track the base size and would otherwise scale twice.
#   2. layer text  -- geom_text / geom_label / geom_*_repel / annotate("text")
#      sizes, which live in each layer's aes_params (or, when unset, in the
#      geom's default_aes). Layers that map size through aes() are skipped.
# ---------------------------------------------------------------------------

# Multiply the absolute font sizes of a theme's element_text entries.
# `element_scales` overrides the factor for named elements, e.g.
# list(strip.text = 1.17) for labels that are already close to their panel
# width and would clip at the global factor.
scale_theme_fonts <- function(th, f, element_scales = list()) {
  if (is.null(th)) {
    return(ggplot2::theme())
  }
  for (nm in names(th)) {
    el <- th[[nm]]
    if (!inherits(el, "element_text")) next
    sz <- el$size
    if (is.null(sz) || !is.numeric(sz) || inherits(sz, "rel")) next
    fi <- if (!is.null(element_scales[[nm]])) element_scales[[nm]] else f
    th[[nm]]$size <- sz * fi
  }
  th
}

# Multiply the text size of every text-drawing layer of a plot.
scale_layer_fonts <- function(p, f) {
  for (i in seq_along(p$layers)) {
    lyr <- p$layers[[i]]
    geom_name <- class(lyr$geom)[1]
    if (!grepl("Text|Label", geom_name)) next
    # Skip layers whose size is data-driven.
    mapped <- c(names(lyr$mapping), names(p$mapping))
    if ("size" %in% mapped) next
    sz <- lyr$aes_params$size
    if (is.null(sz)) sz <- lyr$geom$default_aes$size
    if (is.null(sz) || !is.numeric(sz)) next
    # ggproto layers are environments, so this updates the plot in place.
    lyr$aes_params$size <- as.numeric(sz) * f
  }
  invisible(p)
}

# Grow the legend key boxes, whose sizes are grid units rather than fonts, so
# the swatches keep up with enlarged legend text.
scale_legend_keys <- function(th, f) {
  if (is.null(f) || f == 1) {
    return(th)
  }
  for (nm in c("legend.key.size", "legend.key.width", "legend.key.height")) {
    u <- th[[nm]]
    if (inherits(u, "unit")) th[[nm]] <- u * f
  }
  th
}

# Enlarge all fonts of `p` by `f` (theme text) and `geom_f` (layer text), with
# optional per-theme-element factors (see scale_theme_fonts()) and an optional
# factor for the legend key boxes.
scale_plot_fonts <- function(p, f, geom_f = f, element_scales = list(),
                             key_scale = NULL) {
  th <- scale_theme_fonts(p$theme, f, element_scales)
  th <- scale_legend_keys(th, key_scale)
  # If the plot never added a complete theme, its base size comes from the
  # session default and would not have been scaled above.
  if (!isTRUE(attr(p$theme, "complete"))) {
    base_size <- ggplot2::theme_get()$text$size
    if (is.null(base_size)) base_size <- 11
    th <- th + ggplot2::theme(
      text = ggplot2::element_text(size = base_size * f)
    )
  }
  scale_layer_fonts(p, geom_f)
  p + th
}
