# Test script: single panel of make_loglog_bin_fit_plot with shared discrete fill scale.
# Uses the real inputs from data/{displace_outputs,pipeline_objects}.
# Caches the small derived data frames so repeated iteration on the legend
# does not pay the cost of reloading the ~600 MB raw RDS files each time.
#
# Run interactively. Once the legend looks right, port the relevant block
# (fill_breaks / fill_palette / scale_fill_stepsn) back into r/functions_paper.R.

library(ggplot2)

here_root <- here::here()

# ---- 0) Real-data prep (cached) -----------------------------------------
cache_path <- file.path(here_root, "data", "cache", "test_fit_plot_inputs.rds")

if (file.exists(cache_path)) {
  message("Loading cached inputs from ", cache_path)
  inputs <- readRDS(cache_path)
  combined_effort <- inputs$combined_effort
  combined_landings <- inputs$combined_landings
} else {
  message("Cache miss — computing combined_effort / combined_landings from RDS sources")

  loglike <- readRDS(file.path(
    here_root, "data", "displace_outputs", "loglike_validation.rds"
  ))
  vmslike <- readRDS(file.path(
    here_root, "data", "displace_outputs", "vmslike_validation.rds"
  ))
  obs_effort_by_VesselId <- readRDS(file.path(
    here_root, "data", "pipeline_objects", "obs_effort_by_VesselId.rds"
  ))
  obs_landings_by_VesselId <- readRDS(file.path(
    here_root, "data", "pipeline_objects", "obs_landings_by_VesselId.rds"
  ))

  # --- Effort: same logic as generate_validation_fit_plots ---
  sim_effort_vessel <- vmslike |>
    dplyr::filter(SI_STATE == 1) |>
    dplyr::mutate(tdiff_h = 1) |>
    dplyr::group_by(VE_REF, simulation) |>
    dplyr::summarise(fishingtime = sum(tdiff_h), .groups = "drop") |>
    dplyr::group_by(VE_REF) |>
    dplyr::summarise(fishingtime = mean(fishingtime), .groups = "drop") |>
    dplyr::rename(VesselId = VE_REF)

  combined_effort <- sim_effort_vessel |>
    dplyr::left_join(
      obs_effort_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      fishingtime_sim = fishingtime_sim / 13,
      fishingtime_obs = fishingtime_obs / 13
    )

  # --- Landings: same logic as generate_validation_fit_plots ---
  sim_landings_vessel <- loglike |>
    dplyr::mutate(
      total_catch = rowSums(
        dplyr::across(dplyr::starts_with("pop")),
        na.rm = TRUE
      )
    ) |>
    dplyr::group_by(VE_REF, simulation) |>
    dplyr::summarise(catch_kg = sum(total_catch, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(VE_REF) |>
    dplyr::summarise(catch_kg = mean(catch_kg, na.rm = TRUE), .groups = "drop") |>
    dplyr::rename(VesselId = VE_REF)

  combined_landings <- sim_landings_vessel |>
    dplyr::left_join(
      obs_landings_by_VesselId,
      by = "VesselId",
      suffix = c("_sim", "_obs")
    ) |>
    dplyr::mutate(
      tons_sim = (catch_kg_sim / 1000) / 13,
      tons_obs = (catch_kg_obs / 1000) / 13
    )

  dir.create(dirname(cache_path), showWarnings = FALSE, recursive = TRUE)
  saveRDS(
    list(combined_effort = combined_effort, combined_landings = combined_landings),
    cache_path
  )
  message("Cached small inputs to ", cache_path)
}

# ---- 1) Helpers (copies of what's in functions_paper.R) ------------------
get_log_breaks <- function(lims) {
  10^seq(floor(log10(lims[1])), ceiling(log10(lims[2])))
}

max_bin_count <- function(df, x_col, y_col, bins) {
  plot_df <- df |>
    dplyr::filter(
      is.finite(.data[[x_col]]),
      is.finite(.data[[y_col]]),
      .data[[x_col]] > 0,
      .data[[y_col]] > 0
    )
  p <- ggplot(
    plot_df,
    aes(x = .data[[x_col]], y = .data[[y_col]])
  ) +
    geom_bin2d(bins = bins) +
    scale_x_log10() +
    scale_y_log10()
  suppressWarnings(suppressMessages(
    max(ggplot_build(p)$data[[1]]$count, na.rm = TRUE)
  ))
}

# ---- 2) The plotting function (under test) ------------------------------
make_loglog_bin_fit_plot <- function(
  df,
  x_col,
  y_col,
  xlab,
  ylab,
  bins = 15,
  fill_limits = c(3, NA)
) {
  lm_model <- stats::lm(
    stats::as.formula(paste0(y_col, " ~ ", x_col)),
    data = df
  )
  r_squared <- summary(lm_model)$r.squared

  plot_df <- df |>
    dplyr::filter(
      is.finite(.data[[x_col]]),
      is.finite(.data[[y_col]])
    ) |>
    dplyr::filter(.data[[x_col]] > 0, .data[[y_col]] > 0)

  axis_limits <- range(plot_df[[x_col]], plot_df[[y_col]], na.rm = TRUE)
  axis_limits[1] <- max(axis_limits[1], 0.01)
  log_breaks <- get_log_breaks(axis_limits)

  # Dynamic discrete fill: exactly 5 evenly-spaced integer buckets. Extend the
  # upper limit to align with the last break so all 5 color blocks show in the
  # legend. Palette starts one shade darker than the default lightest blue.
  n_buckets <- 5
  step <- max(ceiling((fill_limits[2] - fill_limits[1]) / n_buckets), 1)
  fill_breaks <- seq(fill_limits[1], fill_limits[1] + n_buckets * step, by = step)
  scale_limits <- c(fill_limits[1], fill_breaks[length(fill_breaks)])
  fill_palette <- grDevices::colorRampPalette(
    RColorBrewer::brewer.pal(9, "Blues")[2:9]
  )(n_buckets)

  ggplot(plot_df, aes(x = .data[[x_col]], y = .data[[y_col]])) +
    geom_bin2d(
      bins = bins,
      aes(
        fill = after_stat(count),
        alpha = after_stat(ifelse(count < 3, 0, 1))
      )
    ) +
    scale_alpha_identity() +
    scale_fill_stepsn(
      colours = fill_palette,
      limits = scale_limits,
      na.value = "transparent",
      breaks = fill_breaks,
      name = "Count",
      guide = guide_coloursteps(
        direction = "horizontal",
        title.position = "top",
        title.hjust = 0.5,
        barwidth = grid::unit(2.2, "cm"),
        barheight = grid::unit(0.25, "cm")
      )
    ) +
    geom_smooth(
      method = "lm",
      linewidth = 0.5,
      color = "black",
      linetype = "solid",
      se = FALSE
    ) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey") +
    scale_x_log10(limits = axis_limits, breaks = log_breaks, labels = log_breaks) +
    scale_y_log10(limits = axis_limits, breaks = log_breaks, labels = log_breaks) +
    coord_fixed(ratio = 1, clip = "on") +
    labs(x = xlab, y = ylab) +
    annotate(
      "text",
      x = axis_limits[1],
      y = axis_limits[2],
      label = paste0("R² = ", round(r_squared, 2)),
      hjust = 0,
      size = 4
    ) +
    theme_minimal() +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black"),
      axis.ticks.length = grid::unit(0.25, "cm"),
      legend.position = c(0.98, 0.02),
      legend.justification = c(1, 0),
      legend.background = element_rect(fill = scales::alpha("white", 0.7), color = NA),
      legend.title = element_text(size = 8),
      legend.text = element_text(size = 7),
      legend.margin = margin(2, 4, 2, 4),
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 7),
      aspect.ratio = 1
    )
}

# ---- 3) Compute shared fill limits & render -----------------------------
shared_max <- max(
  max_bin_count(combined_effort, "fishingtime_obs", "fishingtime_sim", 15),
  max_bin_count(combined_landings, "tons_obs", "tons_sim", 20)
)
shared_fill_limits <- c(3, shared_max)

panel_a <- make_loglog_bin_fit_plot(
  df = combined_effort,
  x_col = "fishingtime_obs",
  y_col = "fishingtime_sim",
  xlab = "Observed average annual fishing effort (h)",
  ylab = "Simulated average annual fishing effort (h)",
  bins = 15,
  fill_limits = shared_fill_limits
)

panel_b <- make_loglog_bin_fit_plot(
  df = combined_landings,
  x_col = "tons_obs",
  y_col = "tons_sim",
  xlab = "Observed average annual landings (mt)",
  ylab = "Simulated average annual landings (mt)",
  bins = 20,
  fill_limits = shared_fill_limits
)

# ---- 4) Save side-by-side PNG so we can inspect the result --------------
out_path <- file.path(here_root, "figures", "test_fit_plot_legend.png")
dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)

side_by_side <- cowplot::plot_grid(
  panel_a,
  panel_b,
  labels = c("A", "B"),
  ncol = 2,
  align = "hv"
)

ggsave(
  filename = out_path,
  plot = side_by_side,
  width = 10,
  height = 5,
  dpi = 150,
  bg = "white"
)

message("Wrote ", out_path)
