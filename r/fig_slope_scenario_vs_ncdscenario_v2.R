# Standalone script: alternative styling of fig-comparison_slope_scenario_vs_ncdscenario.
# Mirrors the example.png aesthetic — light-shaded connecting line, darker-shaded
# point at the second-scenario endpoint — without modifying the function that
# generates the original figure.
#
# Run with the project's renv active and the targets pipeline already built:
#   source("r/fig_slope_scenario_vs_ncdscenario_v2.R")

library(ggplot2)
library(dplyr)

slope_data <- targets::tar_read(
  scenario_summary_slope_plot,
  store = here::here("_targets", "02_paper")
)
# Centralised direction colours/alphas (defined in _targets_02_paper.R).
direction_palette <- targets::tar_read(
  direction_palette,
  store = here::here("_targets", "02_paper")
)

point_df <- slope_data$point_df
segment_df <- slope_data$segment_df

run_labels <- if (is.factor(point_df$run_type)) {
  levels(point_df$run_type)
} else {
  unique(point_df$run_type)
}
first_run <- run_labels[1]
second_run <- run_labels[2]
point_df$run_type <- factor(point_df$run_type, levels = run_labels)

# Colours: keep the increase/decrease semantics, define a dark (point) and
# light (segment) shade per direction so the line "fades into" the dot.
# Base colours come from the `direction_palette` target (shared with the
# boxplots); the light shade for the segment is derived here by lightening
# the base colour. Edit the palette in _targets_02_paper.R to restyle.
.lighten <- function(hex, amount = 0.65) {
  rgb_mat <- grDevices::col2rgb(hex) / 255
  light <- rgb_mat + (1 - rgb_mat) * amount
  grDevices::rgb(light[1], light[2], light[3])
}
dir_palette <- list(
  positive = list(
    dark = direction_palette$positive$color,
    light = .lighten(direction_palette$positive$color)
  ),
  negative = list(
    dark = direction_palette$negative$color,
    light = .lighten(direction_palette$negative$color)
  )
)

segment_df <- segment_df |>
  mutate(
    seg_color = ifelse(
      .data$gap_direction == "positive",
      dir_palette$positive$light,
      dir_palette$negative$light
    )
  )

# Anchor point (first scenario) — hollow ring in the dark direction shade.
# Endpoint point (second scenario) — filled disc in the dark direction shade.
point_df <- point_df |>
  left_join(
    segment_df |> select(.data$metric_label, .data$gap_direction),
    by = "metric_label"
  ) |>
  mutate(
    is_endpoint = .data$run_type == second_run,
    pt_dark = ifelse(
      .data$gap_direction == "positive",
      dir_palette$positive$dark,
      dir_palette$negative$dark
    ),
    pt_light = ifelse(
      .data$gap_direction == "positive",
      dir_palette$positive$light,
      dir_palette$negative$light
    ),
    pt_fill = ifelse(.data$is_endpoint, .data$pt_dark, .data$pt_light)
  )

slope_plot_v2 <- ggplot() +
  geom_vline(
    xintercept = 0,
    linewidth = 0.3,
    color = "grey60",
    linetype = "dashed"
  ) +
  geom_segment(
    data = segment_df,
    aes(
      y = .data$metric_label,
      yend = .data$metric_label,
      x = .data$x_first,
      xend = .data$x_second,
      color = .data$gap_direction
    ),
    linewidth = 2.5,
    lineend = "round"
  ) +
  # Closure (anchor): filled disc in the light shade — matches the line colour
  geom_point(
    data = filter(point_df, !.data$is_endpoint),
    aes(
      y = .data$metric_label,
      x = .data$mean_pct
    ),
    colour = filter(point_df, !.data$is_endpoint)$pt_fill,
    shape = 19,
    size = 3.8
  ) +
  # No-exchange (endpoint): filled disc in the dark shade
  geom_point(
    data = filter(point_df, .data$is_endpoint),
    aes(
      y = .data$metric_label,
      x = .data$mean_pct
    ),
    colour = filter(point_df, .data$is_endpoint)$pt_fill,
    shape = 19,
    size = 4
  ) +
  geom_text(
    data = filter(point_df, .data$significant),
    aes(
      y = .data$metric_label,
      x = .data$mean_pct,
      label = "*"
    ),
    nudge_x = 0.1,
    nudge_y = 0.2,
    size = 5,
    fontface = "plain"
  ) +
  scale_color_manual(
    values = c(
      "positive" = dir_palette$positive$light,
      "negative" = dir_palette$negative$light
    ),
    labels = c("positive" = "Increase", "negative" = "Decrease"),
    name = "Change direction:"
  ) +
  scale_fill_identity() +
  scale_x_continuous(
    labels = function(x) {
      ifelse(abs(x) >= 1, sprintf("%.0f", x), sprintf("%.1f", x))
    },
    expand = expansion(mult = c(0.05, 0.08))
  ) +
  scale_y_discrete(expand = expansion(add = c(1.5, 1.5))) +
  labs(x = "Mean change relative to BAU (%)", y = NULL) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_line(color = "grey92", linewidth = 0.3),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.ticks.length.x = grid::unit(0, "pt"),
    axis.title.x = element_text(size = 12, face = "bold"),
    legend.position = "top",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.margin = margin(4, 8, 4, 4)
  )

# Scenario legend — two filled discs distinguished by shade (light = Closure,
# dark = No-exchange). Drawn off-canvas via geom_point with size 0 and revived
# by override.aes so it's purely a legend swatch.
scenario_legend_df <- data.frame(
  run_type = factor(run_labels, levels = run_labels)
)
scenario_swatch <- stats::setNames(c("grey75", "grey25"), run_labels)

slope_plot_v2 <- slope_plot_v2 +
  geom_point(
    data = scenario_legend_df,
    aes(x = 0, y = 1, alpha = .data$run_type),
    size = 0,
    inherit.aes = FALSE
  ) +
  scale_alpha_manual(
    values = stats::setNames(c(1, 1), run_labels),
    name = "Scenario:",
    guide = guide_legend(
      order = 1,
      override.aes = list(
        size = 3.4,
        shape = 21,
        color = NA,
        fill = scenario_swatch
      )
    )
  ) +
  guides(
    color = guide_legend(
      order = 2,
      override.aes = list(
        linewidth = 3,
        lineend = "round"
      )
    )
  )

out_path <- here::here(
  "figures",
  "movement_scenarios",
  "fig-comparison_slope_scenario_vs_ncdscenario_v2.png"
)

ggsave(
  filename = out_path,
  plot = slope_plot_v2,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

message("Wrote ", out_path)
