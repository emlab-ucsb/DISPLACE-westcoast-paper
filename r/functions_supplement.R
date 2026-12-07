# functions_supplement.R
#
# Supplementary figures and tables that come from the model inputs rather than
# the DISPLACE outputs. Ported 2026-11-04 from DISPLACE-westcoast-analysis
# (branch calib_autopilot), keeping its code unchanged except where noted:
#  - DTS species lookup and its helpers: r/config.R there;
#  - population parameters (Figs S5, S18-S20, S22-S24; Tables S13-S17):
#    calculate_bio_params_and_generate_figures() and plot_fig_s*() from
#    r/functions_pop.R;
#  - DTS fleet and landings (Figs S1-S4): the figure part of
#    generate_selection_oi() from r/functions_data_processing.R;
#  - stock prices (Table S4).

# ---- DTS species lookup (analysis repo r/config.R) ---------------------------

# DTS trips and vessels: a trip is a DTS trip if DTS species are >= this share
# of its landed pounds; a vessel is a DTS vessel if DTS trips are >= this share
# of its trips
dts_definition <- list(
  event_threshold = 0.5,
  vessel_threshold = 0.10
)

dts_species_code_lookup <- tibble::tribble(
  ~species_code , ~species_name           , ~keywords                        , ~dts_catch , ~role      ,
  "SAB"         , "Sablefish"             , list("sablefish")                , TRUE       , "explicit" ,
  "MIP"         , "Dover sole"            , list("dover", "sole")            , TRUE       , "explicit" ,
  "SJZ"         , "Longspine thornyhead"  , list("longspine", "thornyhead")  , TRUE       , "explicit" ,
  "SJU"         , "Shortspine thornyhead" , list("shortspine", "thornyhead") , TRUE       , "explicit" ,
  "THD"         , "Thornyheads"           , list("thornyhead")               , TRUE       , "other"
)

dts_species_row <- function(x, lookup = dts_species_code_lookup) {
  x_lc <- tolower(as.character(x))
  u <- unique(x_lc)
  out <- rep(NA_integer_, length(u))
  for (i in seq_len(nrow(lookup))) {
    kw <- lookup$keywords[[i]]
    hits <- Reduce(`&`, lapply(kw, function(k) grepl(k, u, fixed = FALSE)))
    out[hits & is.na(out)] <- i
  }
  out[match(x_lc, u)]
}

match_dts_species_code <- function(x, lookup = dts_species_code_lookup) {
  i <- dts_species_row(x, lookup)
  out <- lookup$species_code[i]
  out[is.na(i) | lookup$role[i] == "other"] <- "other"
  out
}

is_dts_catch <- function(x, lookup = dts_species_code_lookup) {
  i <- dts_species_row(x, lookup)
  !is.na(i) & lookup$dts_catch[i]
}

dts_explicit_codes <- function(lookup = dts_species_code_lookup) {
  lookup$species_code[lookup$role == "explicit"]
}

dts_name_from_code <- function(code, lookup = dts_species_code_lookup) {
  m <- lookup[lookup$role %in% c("explicit", "implicit"), ]
  m$species_name[match(as.character(code), m$species_code)]
}

# ---- Population parameters (analysis repo r/functions_pop.R) -----------------

calculate_bio_params_and_generate_figures <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  pop_prop_ca,
  dpi = 600
) {
  # fig_dir / table_dir can be temporary folders (rows other than validation)
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

  # Explicit stock code -> name (r/config.R lookup)
  spp_code_to_name <- setNames(
    dts_name_from_code(dts_explicit_codes()),
    dts_explicit_codes()
  )

  # Shared base theme for all figures
  base_theme <- theme(
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 8),
    legend.text = element_text(size = 7),
    legend.title = element_text(size = 8),
    strip.text = element_text(size = 7),
    plot.title = element_text(size = 8),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    legend.key = element_rect(fill = NA, color = NA),
    legend.background = element_rect(fill = alpha('blue', 0))
  )

  # Species display order: the explicit stocks in lookup order (r/config.R)
  spp_order <- dts_name_from_code(dts_explicit_codes())

  # Build scalar lookup from pop_prop_ca
  scalar_df <- pop_prop_ca %>%
    mutate(species = spp_code_to_name[spp]) %>%
    dplyr::select(species, scalar = prop_ca)

  # Generate each figure set
  message("Generating fleet selectivity figure...")
  plot_fig_s6(pop_data_dir, fig_dir, base_theme, spp_order, dpi)

  message("Generating growth curves figure...")
  growth_params <- plot_fig_s7(
    pop_data_dir,
    fig_dir,
    table_dir,
    base_theme,
    spp_order,
    dpi
  )

  message("Generating length-weight curves figure...")
  lw_params <- plot_fig_s8(
    pop_data_dir,
    fig_dir,
    table_dir,
    base_theme,
    spp_order,
    dpi
  )

  message("Generating maturity ogives figure...")
  mat_params <- plot_fig_s9(
    pop_data_dir,
    fig_dir,
    table_dir,
    base_theme,
    spp_order,
    dpi
  )

  message("Generating SSB time series figure...")
  ssb_2011 <- plot_fig_s11(
    pop_data_dir,
    fig_dir,
    table_dir,
    scalar_df,
    base_theme,
    spp_order,
    dpi
  )

  message("Generating number at length figure...")
  plot_fig_s12(pop_data_dir, fig_dir, scalar_df, base_theme, spp_order, dpi)

  message("Generating stock-recruit curves figure...")
  srr_params <- plot_fig_s13(
    pop_data_dir,
    fig_dir,
    table_dir,
    scalar_df,
    base_theme,
    spp_order,
    dpi
  )

  message("All supplementary figures generated successfully.")

  # Add species code to each table
  name_to_code <- setNames(names(spp_code_to_name), spp_code_to_name)
  growth_params <- growth_params %>%
    mutate(spp = name_to_code[as.character(species)])
  # Natural mortality (nmort) of each stock and sex, for
  # update_default_bio_params(); not added to the growth table written above.
  # ADDED 2026-09-29.
  growth_all <- readRDS(file.path(pop_data_dir, "DTS_growth_parameters.Rds"))
  growth_params$nmort <- growth_all$nmort[match(
    paste(growth_params$species, growth_params$sex),
    paste(growth_all$species, growth_all$sex)
  )]
  lw_params <- lw_params %>% mutate(spp = name_to_code[as.character(species)])
  mat_params <- mat_params %>% mutate(spp = name_to_code[as.character(species)])
  ssb_2011 <- ssb_2011 %>% mutate(spp = name_to_code[as.character(species)])
  srr_params <- srr_params %>% mutate(spp = name_to_code[as.character(species)])

  return(list(
    growth_params = growth_params,
    lw_params = lw_params,
    mat_params = mat_params,
    ssb_2011 = ssb_2011,
    srr_params = srr_params
  ))
}


# Fleet selectivity
################################################################################

plot_fig_s6 <- function(pop_data_dir, fig_dir, base_theme, spp_order, dpi) {
  # Non-fishery fleets (survey/index/discard) that are dropped from the
  # parametrization in generate_selectivity_table(). Exclude them here so the
  # figure only shows the fishery selectivities that feed the DISPLACE metiers.
  non_fleets <- c(
    "Hook_and_Line_Discard",
    "NWFSC_Slope",
    "Pot_Discard",
    "Recruitment_Index",
    "Trawl_Discard",
    "Triennial_Early",
    "Triennial_Late",
    "WCGBTS"
  )

  sels <- readRDS(
    file = file.path(pop_data_dir, "DTS_fleet_selectivity.Rds")
  ) %>%
    filter(!fleet %in% non_fleets) %>%
    mutate(species = factor(species, levels = spp_order))

  sels1 <- sels %>%
    filter(!is.na(keep)) %>%
    mutate(
      fleet = recode_factor(
        fleet,
        "Fishery" = "All fisheries",
        "CA" = "CA fisheries",
        "OR_WA" = "OR/WA fisheries",
        "Trawl" = "Trawl",
        "Trawl_S" = "CA trawl",
        "Trawl_N" = "OR/WA trawl",
        "Non-trawl" = "Non-trawl",
        "Fixed gear" = "Fixed gear",
        "Hook_and_Line" = "Hook & line",
        "Pot" = "Pot"
      )
    )

  g <- ggplot(
    sels1,
    aes(x = length_cm, y = keep, color = sex, group = paste0(sex, year))
  ) +
    facet_grid(
      species ~ fleet,
      scales = "free_x",
      labeller = label_wrap_gen(width = 12)
    ) +
    geom_line() +
    scale_x_continuous(lim = c(0, NA)) +
    labs(x = "Length (cm)", y = "Selectivity*Retention") +
    scale_color_manual(name = "Sex", values = c("grey40", "navy", "darkred")) +
    theme_bw() +
    base_theme +
    theme(
      legend.position = "top",
      legend.margin = margin(b = -4),
      axis.text = element_text(size = 6),
      axis.title = element_text(size = 7),
      legend.text = element_text(size = 6),
      legend.title = element_text(size = 7),
      strip.text = element_text(size = 6),
      plot.title = element_text(size = 7)
    )

  # Into fig_dir like the other figures (UPDATED 2026-10-30: was always the
  # repo's figures/other, whatever fig_dir)
  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_fleet_selectivity_length.png"),
    width = 6.5,
    height = 5.25,
    units = "in",
    dpi = dpi
  )

  invisible(g)
}


# Von Bertalanffy growth curves
################################################################################

plot_fig_s7 <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  base_theme,
  spp_order,
  dpi
) {
  vonbs <- readRDS(
    file = file.path(pop_data_dir, "DTS_growth_parameters.Rds")
  ) %>%
    mutate(species = factor(species, levels = spp_order))

  # Table: Growth parameters
  vonbs_out <- vonbs %>%
    dplyr::select(species:linf_cm, l_at_age_cv_old_use) %>%
    rename(linf_cv = l_at_age_cv_old_use) %>%
    mutate(sex = factor(sex, levels = c("Males", "Females", "Average"))) %>%
    arrange(species, sex)
  write.csv(
    vonbs_out,
    file = file.path(table_dir, "tbl-dts_growth_parameters.csv"),
    row.names = F
  )

  # Table: Natural mortality (M) and maximum age by species and sex, as in the
  # other parameter tables. ADDED 2026-09-29 (nat_M in Stock_biological_traits.csv
  # comes from the "Average" rows).
  nat_m_out <- vonbs %>%
    dplyr::select(species, sex, nmort, tmax_yr) %>%
    mutate(sex = factor(sex, levels = c("Males", "Females", "Average"))) %>%
    arrange(species, sex)
  write.csv(
    nat_m_out,
    file = file.path(table_dir, "tbl-dts_natural_mortality.csv"),
    row.names = F
  )

  # Simulate growth curves
  data_g <- purrr::map_df(1:nrow(vonbs), function(x) {
    spp <- vonbs$species[x]
    sex <- vonbs$sex[x]
    linf_cm <- vonbs$linf_cm[x]
    K <- vonbs$k[x]
    t0 <- vonbs$t0[x]
    tmax_yr <- vonbs$tmax_yr[x]

    ages_yr <- seq(0, tmax_yr, length.out = 300)
    lengths_cm <- linf_cm * (1 - exp(-K * (ages_yr - t0)))

    tibble(species = spp, sex = sex, age_yr = ages_yr, length_cm = lengths_cm)
  })

  g <- ggplot(
    data_g,
    aes(x = age_yr, y = length_cm, linetype = sex, color = species)
  ) +
    facet_wrap(~species, nrow = 1, scales = "free") +
    geom_line() +
    labs(x = "Age (yr)", y = "Length (cm)") +
    scale_linetype_discrete(name = "Sex") +
    scale_color_discrete(guide = "none") +
    theme_bw() +
    base_theme +
    theme(legend.position = "top")

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_growth_relationship.png"),
    width = 6.5,
    height = 2.75,
    units = "in",
    dpi = dpi
  )

  invisible(vonbs_out)
}


# Length-weight curves
################################################################################

plot_fig_s8 <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  base_theme,
  spp_order,
  dpi
) {
  vonbs <- readRDS(
    file = file.path(pop_data_dir, "DTS_growth_parameters.Rds")
  ) %>%
    mutate(species = factor(species, levels = spp_order))

  # Table: Length-weight parameters
  lw_out <- vonbs %>%
    dplyr::select(species, sex, lw_a, lw_b) %>%
    mutate(sex = factor(sex, levels = c("Males", "Females", "Average"))) %>%
    arrange(species, sex)
  write.csv(
    lw_out,
    file = file.path(table_dir, "tbl-dts_lw_parameters.csv"),
    row.names = F
  )

  # Simulate length-weight curves
  data_lw <- purrr::map_df(1:nrow(vonbs), function(x) {
    spp <- vonbs$species[x]
    sex <- vonbs$sex[x]
    a <- vonbs$lw_a[x]
    b <- vonbs$lw_b[x]
    lmax_cm <- vonbs$lmax_cm[x]

    lengths_cm <- seq(0, lmax_cm, length.out = 300)
    weights_kg <- a * lengths_cm^b
    weights_g <- a * 1000 * lengths_cm^b

    tibble(
      species = spp,
      sex = sex,
      length_cm = lengths_cm,
      weight_kg = weights_kg,
      weight_g = weights_g
    )
  })

  g <- ggplot(
    data_lw,
    aes(x = length_cm, y = weight_kg, linetype = sex, color = species)
  ) +
    facet_wrap(~species, nrow = 1, scales = "free") +
    geom_line() +
    labs(x = "Length (cm)", y = "Weight (kg)") +
    scale_linetype_discrete(name = "Sex") +
    scale_color_discrete(guide = "none") +
    theme_bw() +
    base_theme +
    theme(legend.position = "top")

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_length_weight_relationship.png"),
    width = 6.5,
    height = 2.75,
    units = "in",
    dpi = dpi
  )

  invisible(lw_out)
}


# Maturity ogives
################################################################################

plot_fig_s9 <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  base_theme,
  spp_order,
  dpi
) {
  vonbs <- readRDS(
    file = file.path(pop_data_dir, "DTS_growth_parameters.Rds")
  ) %>%
    mutate(species = factor(species, levels = spp_order))

  # Table: Maturity parameters
  mat_out <- vonbs %>%
    dplyr::select(species, l50_cm, mat_slope) %>%
    unique() %>%
    arrange(species)
  write.csv(
    mat_out,
    file = file.path(table_dir, "tbl-dts_maturity_parameters.csv"),
    row.names = F
  )

  # Simulate maturity ogives
  data_mat <- purrr::map_df(1:nrow(vonbs), function(x) {
    spp <- vonbs$species[x]
    sex <- vonbs$sex[x]
    lmax_cm <- vonbs$lmax_cm[x]
    l50_cm <- vonbs$l50_cm[x]
    mat_slope <- vonbs$mat_slope[x]

    lengths_cm <- seq(0, lmax_cm, length.out = 100)
    pmat <- 1 - (1 / (1 + exp(-mat_slope * (lengths_cm - l50_cm))))

    tibble(species = spp, sex = sex, length_cm = lengths_cm, pmat = pmat)
  }) %>%
    filter(sex == "Average")

  l50s <- vonbs %>% filter(sex == "Average")

  g <- ggplot(data_mat, aes(x = length_cm, y = pmat, color = species)) +
    facet_wrap(~species, nrow = 1, scales = "free") +
    geom_line() +
    geom_vline(
      data = l50s,
      mapping = aes(xintercept = l50_cm, color = species),
      linetype = "dotted"
    ) +
    labs(x = "Length (cm)", y = "P(mature)") +
    scale_linetype_discrete(name = "Sex") +
    scale_color_discrete(guide = "none") +
    theme_bw() +
    base_theme +
    theme(legend.position = "top")

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_maturity_ogives.png"),
    width = 6.5,
    height = 2,
    units = "in",
    dpi = dpi
  )

  invisible(mat_out)
}


# SSB time series (uses scalars)
################################################################################

plot_fig_s11 <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  scalar_df,
  base_theme,
  spp_order,
  dpi
) {
  ssbs <- readRDS(
    file = file.path(pop_data_dir, "DTS_spawning_stock_biomass.Rds")
  ) %>%
    mutate(species = factor(species, levels = spp_order))
  ssb_short <- readRDS(
    file = file.path(pop_data_dir, "shortspine_ssb_timeseries_in_mt.Rds")
  ) %>%
    mutate(species = "Shortspine thornyhead", era = "Historical")

  # Merge SSB data
  ssb_merge <- ssbs %>%
    filter(species != "Shortspine thornyhead") %>%
    bind_rows(ssb_short) %>%
    mutate(species = factor(species, levels = spp_order))

  # Unscaled SSB
  ssb_unscaled <- ssb_merge %>%
    filter(era == "Historical" & year >= 1960) %>%
    mutate(version = "Unscaled")

  # Scale SSB based on proportion in CA
  ssb_scaled <- ssb_unscaled %>%
    mutate(version = "Scaled") %>%
    left_join(scalar_df, by = "species") %>%
    mutate(
      ssb_mt = ssb_mt * scalar,
      ssb_mt_lo = ssb_mt_lo * scalar,
      ssb_mt_hi = ssb_mt_hi * scalar
    )

  # Merge
  ssb_merge1 <- bind_rows(ssb_unscaled, ssb_scaled) %>%
    mutate(
      version = factor(version, levels = c("Unscaled", "Scaled")),
      species = factor(species, levels = spp_order)
    )

  ssb_out1 <- ssb_merge1 %>% filter(year == 2011)

  # Plot only the unscaled SSB series
  ssb_plot <- ssb_merge1 %>% filter(version == "Unscaled")
  ssb_out_plot <- ssb_out1 %>% filter(version == "Unscaled")

  # Species colors matching the default hue palette used in the other figures
  spp_colors <- setNames(scales::hue_pal()(length(spp_order)), spp_order)

  g <- ggplot(ssb_plot, aes(x = year, y = ssb_mt / 1000)) +
    facet_wrap(~species, nrow = 1, scale = "free_y") +
    geom_ribbon(
      mapping = aes(
        ymin = ssb_mt_lo / 1000,
        ymax = ssb_mt_hi / 1000,
        fill = species
      ),
      color = NA,
      alpha = 0.3,
      # years without a confidence band are left out silently (the same
      # figure; UPDATED 2026-10-30: was a "Removed 62 rows" warning)
      na.rm = TRUE
    ) +
    geom_line(aes(color = species)) +
    geom_point(data = ssb_out_plot, aes(color = species)) +
    geom_text(
      data = ssb_out_plot,
      mapping = aes(label = round(ssb_mt / 1000, 3)),
      vjust = -1,
      size = 1.8
    ) +
    labs(x = "Year", y = "SSB (1000s mt)") +
    scale_x_continuous(breaks = seq(1960, 2020, 10)) +
    scale_color_manual(values = spp_colors, guide = "none") +
    scale_fill_manual(values = spp_colors, guide = "none") +
    theme_bw() +
    base_theme +
    theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_ssb_time_series.png"),
    width = 9,
    height = 2.75,
    units = "in",
    dpi = dpi
  )

  # REMOVED 2026-09-29: the table tables/other/tbl-dts_ssb_2011.csv. The 2011
  # SSB is still marked in the figure above and returned (ssb_out1) for
  # ssb_assessment in Stock_biological_traits.csv.

  invisible(ssb_out1)
}


# Number at length (uses scalars)
################################################################################

plot_fig_s12 <- function(
  pop_data_dir,
  fig_dir,
  scalar_df,
  base_theme,
  spp_order,
  dpi
) {
  natlen <- readRDS(
    file = file.path(pop_data_dir, "DTS_number_at_length.Rds")
  ) %>%
    mutate(species = factor(species, levels = spp_order))

  # Unscaled 2011 length composition
  natlen_unscaled <- natlen %>%
    filter(year == 2011) %>%
    mutate(version = "Unscaled")

  # Scale length composition based on proportion in CA
  natlen_scaled <- natlen %>%
    mutate(version = "Scaled") %>%
    left_join(scalar_df, by = "species") %>%
    mutate(n_total = n_total * scalar)

  # Merge
  natlen2 <- bind_rows(natlen_unscaled, natlen_scaled) %>%
    mutate(
      version = factor(version, levels = c("Unscaled", "Scaled")),
      species = factor(species, levels = spp_order)
    )

  # Plot only the unscaled length composition
  natlen_plot <- natlen2 %>% filter(version == "Unscaled")

  g <- ggplot(natlen_plot, aes(x = length_cm, y = n_total / 1e3, fill = species)) +
    facet_wrap(~species, nrow = 1, scales = "free_y") +
    geom_bar(stat = "identity") +
    labs(x = "Length (cm)", y = "Count (millions)") +
    theme_bw() +
    base_theme +
    theme(legend.position = "none")

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_number_at_length.png"),
    width = 9,
    height = 2.75,
    units = "in",
    dpi = dpi
  )

  invisible(g)
}


# Stock-recruit curves (uses scalars)
################################################################################

plot_fig_s13 <- function(
  pop_data_dir,
  fig_dir,
  table_dir,
  scalar_df,
  base_theme,
  spp_order,
  dpi
) {
  srrs <- readRDS(file.path(
    pop_data_dir,
    "DTS_stock_recruit_parameters.Rds"
  )) %>%
    mutate(species = factor(species, levels = spp_order))
  srrs_shortspine <- read.csv(file.path(
    pop_data_dir,
    "DTS_stock_recruit_parameters_shortspine.csv"
  ))
  srrs_sablefish <- read.csv(file.path(
    pop_data_dir,
    "DTS_stock_recruit_parameters_sablefish.csv"
  ))

  # Replace sablefish values (from the 2025 SS assessment, see Step3 script)
  srrs_out <- srrs
  srrs_out$ssb0[srrs_out$species == "Sablefish"] <- srrs_sablefish$ssb0
  srrs_out$bh_a[srrs_out$species == "Sablefish"] <- srrs_sablefish$a
  srrs_out$bh_b[srrs_out$species == "Sablefish"] <- srrs_sablefish$b

  # Replace shortspine values
  srrs_out$ssb0[
    srrs_out$species == "Shortspine thornyhead"
  ] <- srrs_shortspine$ssb0
  srrs_out$bh_a[
    srrs_out$species == "Shortspine thornyhead"
  ] <- srrs_shortspine$a
  srrs_out$bh_b[
    srrs_out$species == "Shortspine thornyhead"
  ] <- srrs_shortspine$b

  # UPDATED 2026-10-20 (branch ground_time_cap): Dover and longspine SSB0 on
  # DISPLACE's SSB definition (mature biomass of both sexes; their SS
  # SSB_Virgin is female), from DTS_ssb_definitions.csv
  # (r/pop_preprocessing/Step4_ssb_definitions.R), so that SSB / SSB0 in the
  # Beverton-Holt curve compares like with like (Step2 / Step3 already do this
  # for shortspine / sablefish).
  ssb_defs <- read.csv(file.path(pop_data_dir, "DTS_ssb_definitions.csv"))
  for (sp in c("Dover sole", "Longspine thornyhead")) {
    srrs_out$ssb0[srrs_out$species == sp] <- ssb_defs$ssb0_both_mt[ssb_defs$species == sp]
  }

  # Apply scalars and compute scaled BH parameters
  srrs_out1 <- srrs_out %>%
    left_join(scalar_df, by = "species") %>%
    mutate(ssb0_scaled = ssb0 * scalar, r0_scaled = r0 * scalar) %>%
    mutate(
      bh_a_scaled = (4 * h * r0_scaled) / (ssb0_scaled * (1 - h)),
      bh_b_scaled = (5 * h - 1) / (ssb0_scaled * (1 - h))
    ) %>%
    dplyr::select(
      species,
      scalar,
      ssb0,
      r0,
      ssb0_scaled,
      r0_scaled,
      h,
      bh_a,
      bh_b,
      bh_a_scaled,
      bh_b_scaled,
      cv_assumed,
      everything()
    )

  write.csv(
    srrs_out1,
    file = file.path(table_dir, "tbl-dts_stock_recruit_parameters.csv"),
    row.names = F
  )

  # Simulate SRR curves
  data_srr <- purrr::map_df(srrs_out$species, function(x) {
    # Unscaled
    a <- srrs_out1$bh_a[srrs_out1$species == x]
    b <- srrs_out1$bh_b[srrs_out1$species == x]
    ssb0_mt <- srrs_out1$ssb0[srrs_out1$species == x]

    ssb_mt <- seq(0, ssb0_mt, length.out = 1000)
    rec_1000s <- (a * ssb_mt) / (1 + b * ssb_mt)

    df1 <- tibble(
      version = "Unscaled",
      species = x,
      ssb_mt = ssb_mt,
      rec_1000s = rec_1000s
    )

    # Scaled
    a2 <- srrs_out1$bh_a_scaled[srrs_out1$species == x]
    b2 <- srrs_out1$bh_b_scaled[srrs_out1$species == x]
    ssb0_mt2 <- srrs_out1$ssb0_scaled[srrs_out1$species == x]

    ssb_mt2 <- seq(0, ssb0_mt2, length.out = 1000)
    rec_1000s2 <- (a2 * ssb_mt2) / (1 + b2 * ssb_mt2)

    df2 <- tibble(
      version = "Scaled",
      species = x,
      ssb_mt = ssb_mt2,
      rec_1000s = rec_1000s2
    )

    bind_rows(df1, df2)
  }) %>%
    mutate(version = factor(version, levels = c("Unscaled", "Scaled")))

  # Plot only the unscaled stock-recruit curves
  data_srr_plot <- data_srr %>%
    filter(version == "Unscaled") %>%
    mutate(species = factor(species, levels = spp_order))

  # Species colors matching the default hue palette used in the other figures
  spp_colors <- setNames(scales::hue_pal()(length(spp_order)), spp_order)

  g <- ggplot(
    data_srr_plot,
    aes(x = ssb_mt / 1000, y = rec_1000s / 1e3, color = species)
  ) +
    facet_wrap(~species, nrow = 1, scales = "free_x") +
    geom_line() +
    labs(x = "Spawning stock biomass (1000s mt)", y = "Recruits (millions)") +
    scale_color_manual(values = spp_colors, guide = "none") +
    theme_bw() +
    base_theme

  ggsave(
    g,
    filename = file.path(fig_dir, "fig-dts_stock_recruit_curves.png"),
    width = 6.5,
    height = 2.5,
    units = "in",
    dpi = dpi
  )

  invisible(srrs_out1)
}

# ---- DTS fleet and landings figures (analysis repo r/functions_data_processing.R)

# Figs S1-S4: the figure part of the analysis repo's generate_selection_oi(),
# unchanged, from the start of the function to the end of the S4 figure; the
# selection data it also returns there (vessels_oi, ticket and vessel-day
# metier mappings, other_catch) are not built here. Reads the full PacFIN
# tickets (fish_tickets_2011_2023.rds, Nextcloud); returns the four ggplots.
generate_dts_selection_figures <- function(
  raw_tix_data_2011_2023,
  dts_event_threshold,
  dts_vessel_threshold,
  dts_species_lookup,
  gear_classification_file
) {
  ## DTS events and DTS vessels figures ----

  # Base theme
  base_theme <- theme(
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    strip.text = element_text(size = 12),
    plot.tag = element_text(size = 12),
    plot.title = element_text(size = 12),
    # Gridlines
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    # Legend
    legend.key = element_rect(fill = NA, color = NA),
    legend.background = element_rect(fill = alpha('blue', 0))
  )

  # Collapse "NOM." (nominal) species variants into their canonical species
  # (e.g. "NOM. DOVER SOLE" -> "DOVER SOLE") so all downstream grouping,
  # filtering, factor levels, and faceting treat them as one species.
  raw_tix_data_2011_2023 <- raw_tix_data_2011_2023 %>%
    mutate(
      SpeciesName = sub(
        "^\\s*NOM\\.\\s*",
        "",
        SpeciesName,
        ignore.case = TRUE
      )
    )

  # Step 1. Identify DTS fishing events
  ################################################################################

  # DTS species: species that count as DTS catch in the DTS species lookup
  # (config.R), including mixed thornyheads.
  is_dts_species <- function(x) {
    is_dts_catch(x, dts_species_lookup)
  }

  # Build data
  data1 <- raw_tix_data_2011_2023 %>%
    mutate(year = year(LandingDate)) %>%
    # Reduce to data after 2011
    filter(year >= 2011 & year <= 2023)

  # Resolve the actual SpeciesName variants present in the data, in the order
  # of the lookup rows (then alphabetically), so downstream factor levels are
  # consistent across runs.
  dts_species <- unique(data1$SpeciesName[is_dts_species(data1$SpeciesName)])
  dts_species <- dts_species[order(
    dts_species_row(dts_species, dts_species_lookup),
    dts_species
  )]

  # Identify DTS fishing trips
  dts_trip_key <- data1 %>%
    # Calculate receipt-level total and DTS catch
    group_by(VesselNum, LandingReceiptNum) %>%
    summarize(
      landings_lbs_tot = sum(Pounds),
      landings_lbs_dts = sum(Pounds[is_dts_species(SpeciesName)])
    ) %>%
    ungroup() %>%
    # Calculate proportion DTS
    mutate(prop_dts = landings_lbs_dts / landings_lbs_tot) %>%
    # Mark DTS trips
    mutate(dts_trip_yn = ifelse(prop_dts >= dts_event_threshold, "yes", "no"))

  # Mark DTS trips in data
  data2 <- data1 %>%
    # Add trip type
    left_join(
      dts_trip_key %>% dplyr::select(VesselNum, LandingReceiptNum, dts_trip_yn)
    ) %>%
    # Fill missing trip types (happens when 1 species caught and catch is zero)
    mutate(dts_trip_yn = ifelse(is.na(dts_trip_yn), "no", dts_trip_yn))

  # Step 2. Identify DTS fishing vessels
  ################################################################################

  # Catch by vessels catching DTS
  vessel_key <- data2 %>%
    group_by(VesselNum) %>%
    summarize(
      ntrips = n_distinct(LandingReceiptNum),
      ntrips_dts = n_distinct(LandingReceiptNum[dts_trip_yn == "yes"]),
      landings_dts_lbs = sum(Pounds[is_dts_species(SpeciesName)], na.rm = T)
    ) %>%
    ungroup() %>%
    # Add proportion
    mutate(ptrips_dts = ntrips_dts / ntrips) %>%
    # Label
    mutate(vessel_type = ifelse(ptrips_dts == 1, "All DTS", "Partial DTS"))

  # % of catch by vessel inclusion criteria
  x <- 1
  dts_perc_key <- purrr::map_df(1:100 / 100, function(x) {
    landings_all <- sum(vessel_key$landings_dts_lbs)
    landings_target <- vessel_key %>%
      filter(ptrips_dts >= x) %>%
      pull(landings_dts_lbs) %>%
      sum()
    plandings <- landings_target / landings_all
    df <- tibble(ptrips_dts = x, plandings = plandings)
  })

  # Reference thresholds: fixed 0.5 and 0.25, plus the configurable
  # dts_vessel_threshold (deduplicated if it matches one of the fixed values).
  threshold_lines <- unique(c(0.5, 0.25, dts_vessel_threshold))

  # Points to highlight
  dts_perc_key_highlight <- dts_perc_key %>%
    filter(ptrips_dts %in% threshold_lines) %>%
    mutate(label = paste0(round(plandings * 100, 1), "%"))

  # UPDATED 2026-12-07: panels A and B (black points) plot blocks of 3 vessels
  # instead of single vessels (rule of three). Vessels are sorted by
  # specialization and grouped into consecutive, non-overlapping blocks of 3
  # (the 1-2 vessels left over join the block before). Blocks do not cross the
  # reference thresholds (threshold_lines), so each red point in B falls on a
  # block boundary and its value is unchanged. A: block mean specialization
  # ("All DTS" = every vessel in the block has only DTS trips). B: cumulative
  # share of DTS landings up to each block, so consecutive points differ by the
  # landings of >= 3 vessels.
  vessel_blocks <- vessel_key %>%
    filter(ptrips_dts > 0) %>%
    arrange(desc(ptrips_dts)) %>%
    mutate(
      # number of thresholds the vessel is at or above (contiguous once sorted)
      band = rowSums(outer(ptrips_dts, threshold_lines, ">="))
    ) %>%
    group_by(band) %>%
    mutate(block_in = pmin((row_number() - 1) %/% 3 + 1, max(n() %/% 3, 1))) %>%
    ungroup() %>%
    mutate(block = cumsum(paste(band, block_in) != dplyr::lag(paste(band, block_in), default = ""))) %>%
    group_by(block) %>%
    summarize(
      n_vessels = n(),
      ptrips_dts = mean(ptrips_dts),
      vessel_type = ifelse(all(vessel_type == "All DTS"), "All DTS", "Partial DTS"),
      landings_dts_lbs = sum(landings_dts_lbs),
      .groups = "drop"
    ) %>%
    mutate(plandings = cumsum(landings_dts_lbs) / sum(vessel_key$landings_dts_lbs))
  if (any(vessel_blocks$n_vessels < 3)) {
    stop("Fig S1: a block has fewer than 3 vessels (rule of three).", call. = FALSE)
  }

  # Plot DTS specialization
  g1 <- ggplot(
    vessel_blocks,
    mapping = aes(
      x = factor(block),
      y = ptrips_dts,
      color = vessel_type
    )
  ) +
    geom_hline(
      yintercept = threshold_lines,
      color = "grey80",
      linetype = "dotted"
    ) +
    geom_point(size = 0.6) +
    # Labels
    labs(
      x = "Fishing vessel\n",
      y = "Level of DTS specialization\n(% of trips that are DTS trips)",
      tag = "A"
    ) +
    scale_y_continuous(labels = scales::percent_format()) +
    # Legend
    scale_color_manual(name = "Vessel type", values = c("blue", "lightblue")) +
    # Theme
    theme_bw() +
    base_theme +
    theme(
      axis.text = element_text(size = 7),
      axis.text.x = element_text(color = "white"),
      legend.position = c(0.7, 0.8)
    )

  # Plot landings by level of DTS specialization
  g2 <- ggplot(vessel_blocks, aes(x = ptrips_dts, plandings)) +
    geom_vline(
      xintercept = threshold_lines,
      color = "grey80",
      linetype = "dotted"
    ) +
    geom_point(size = 0.6) +
    # Highlight points
    geom_point(data = dts_perc_key_highlight, color = "red", size = 1.2) +
    geom_text(
      data = dts_perc_key_highlight,
      aes(label = label),
      color = "red",
      hjust = -0.1,
      vjust = 1.5,
      size = 3,
      check_overlap = TRUE
    ) +
    # Labels
    labs(
      x = "Level of DTS specialization\n(% of trips that are DTS trips)",
      y = "Percent of DTS landings\n(from 2011-2023)",
      tag = "B"
    ) +
    # Axes
    scale_x_reverse(
      breaks = seq(0, 1, 0.1),
      labels = scales::percent_format()
    ) +
    scale_y_continuous(
      breaks = seq(0, 1, 0.1),
      labels = scales::percent_format()
    ) +
    # Theme
    theme_bw() +
    base_theme +
    theme(axis.text = element_text(size = 7))

  # Merge
  dts_events_and_vessels_figure <- g1 + g2


  # Step 3. Label DTS fishing vessels
  ################################################################################

  # Label DTS vessels (share of DTS trips per vessel from vessel_key, above)
  dts_vessel_ids <- vessel_key %>%
    filter(ptrips_dts >= dts_vessel_threshold) %>%
    pull(VesselNum)

  # Mark DTS vessels
  data2 <- data2 %>%
    # Mark DTS vessels
    mutate(dts_vessel_yn = ifelse(VesselNum %in% dts_vessel_ids, "yes", "no"))

  # Step 4. Summarize DTS landings by broad fishery type
  ################################################################################

  # Summarize DTS mortality
  stats1 <- data2 %>%
    # Reduce to catch of DTS species
    filter(is_dts_species(SpeciesName)) %>%
    # Mark mortality type
    mutate(
      mort_type = paste(dts_vessel_yn, dts_trip_yn, sep = "-"),
      mort_type = recode(
        mort_type,
        "yes-yes" = "Directed DTS",
        "yes-no" = "Non-directed DTS (by DTS vessels)",
        "no-no" = "Non-DTS vessels",
        "no-yes" = "Non-DTS vessels"
      ),
      # UPDATED 2026-09-28: fixed order (legend, stacking and colours); as text
      # it was sorted by the system locale, which swapped the last two on the Mac
      mort_type = factor(
        mort_type,
        levels = c("Directed DTS", "Non-DTS vessels", "Non-directed DTS (by DTS vessels)")
      )
    ) %>%
    # UPDATED 2026-12-07: mixed thornyheads left out of the figure (rule of
    # three: its yearly bars come from 1-2 vessels and dealers). Still DTS catch
    # everywhere else.
    filter(SpeciesName != "THORNYHEADS (MIXED)") %>%
    # Summarize by year and type
    group_by(year, SpeciesName, mort_type) %>%
    summarize(landings_lbs = sum(Pounds, na.rm = T)) %>%
    ungroup() %>%
    # Order species
    mutate(comm_name = factor(
      SpeciesName,
      setdiff(dts_species, "THORNYHEADS (MIXED)")
    ))

  # Plot DTS mortality type
  ################################################################################
  facet_labels <- c(
    "DOVER SOLE" = "Dover Sole",
    "SABLEFISH" = "Sablefish",
    "LONGSPINE THORNYHEAD" = "Longspine thornyhead",
    "SHORTSPINE THORNYHEAD" = "Shortspine thornyhead",
    "THORNYHEADS (MIXED)" = "Thornyheads"
  )
  # Plot
  dts_catch_by_trip_type <- ggplot(
    stats1,
    aes(x = year, y = landings_lbs / 1e6, fill = mort_type)
  ) +
    # 2 x 2 layout (four species), legend below the panels
    facet_wrap(
      ~comm_name,
      ncol = 2,
      labeller = labeller(comm_name = facet_labels)
    ) +
    geom_bar(
      stat = "identity",
      position = position_stack(reverse = TRUE),
      color = "grey30",
      size = 0.2
    ) +
    # Labels
    labs(x = "Year", y = "Landings (millions lbs)") +
    scale_x_continuous(breaks = seq(2012, 2022, 2)) +
    # Legend
    scale_fill_ordinal(name = "Trip type") +
    # Theme
    theme_bw() +
    base_theme +
    theme(
      legend.key.size = unit(0.5, "cm"),
      legend.position = "bottom",
      legend.text = element_text(size = 8.5),
      legend.title = element_text(size = 10),
      strip.text = element_text(size = 10)
    )


  # Define VESSELS Of Interst ----
  # DTS vessels: same share of DTS trips per vessel as in vessel_key (above),
  # with '>=' as in the figures (dts_vessel_ids) and the paper.
  vessels_oi <- vessel_key %>%
    filter(ptrips_dts >= dts_vessel_threshold) %>%
    pull(VesselNum)

  # Define METIERS Of Interst ----
  # A trip is a receipt of one vessel on one landing date. A few receipt ids
  # are reused by different vessels or on different dates, so trips are keyed
  # by (LandingReceiptNum, VesselNum, LandingDate).
  # UPDATED 2026-09-24: reused ids used to be recoded (id + date) before the DTS
  # test and the result joined back to the tickets by the original id, which
  # never matched, so those trips were always non-DTS (9 DTS trips in 2011-2023).
  trip_key <- c("LandingReceiptNum", "VesselNum", "LandingDate")
  data_dts_gear <- raw_tix_data_2011_2023 |>
    group_by(across(all_of(trip_key))) |>
    mutate(total_lbs = sum(Pounds, na.rm = TRUE)) |>
    ungroup() |>
    mutate(
      dts = is_dts_species(SpeciesName)
    ) |>
    group_by(across(all_of(trip_key)), dts, total_lbs) |>
    summarise(lbs = sum(Pounds, na.rm = TRUE), .groups = "drop") |>
    mutate(pct = lbs / total_lbs) |>
    filter(dts == TRUE) |>
    mutate(dts_event = pct >= dts_event_threshold) |> # DTS event: DTS species >= dts_event_threshold of the landed pounds
    dplyr::select(all_of(trip_key), dts_event) |>
    right_join(
      raw_tix_data_2011_2023,
      by = trip_key
    ) |>
    mutate(dts_trip = ifelse(is.na(dts_event), FALSE, dts_event)) |>
    filter(VesselNum %in% vessels_oi) |>
    dplyr::select(-dts_event)

  # # There are some receipts associated to more than one gear
  # data_dts_common_gear %>%
  #   group_by(LandingReceiptNum) %>%
  #   summarise(n_gears = n_distinct(GearName), .groups = "drop") %>%
  #   filter(n_gears > 1) |>
  #   arrange(desc(n_gears))

  # For those cases where some receipts are associated to more than one gear
  # Set the primary gear if this matches one of the other gears
  # Otherwise, set the most common gear
  data_dts_gear_resolved <- data_dts_gear |>
    group_by(across(all_of(trip_key))) |>
    add_count(GearName, name = "gear_count") |>
    mutate(
      n_gears = n_distinct(GearName),
      resolved_gear = case_when(
        n_gears == 1 ~ GearName[1], # defines the actual gear name when there is only one gear
        PrimaryGearName[1] %in% GearName ~ PrimaryGearName[1], # defines the primary gear when when this matches one of the GearName
        TRUE ~ GearName[which.max(gear_count)] # defines the most common gear otherwise
      )
    ) |>
    ungroup()

  gear_classification <- suppressMessages(read_csv(gear_classification_file))

  gear_class_lookup <- setNames(
    gear_classification$class,
    gear_classification$GEAR_NAMES
  )

  # Métier from DTS status and gear class (used for receipts and vessel-days)
  assign_metier <- function(dts_trip, gear_class) {
    case_when(
      # DTS trips
      dts_trip == TRUE & gear_class == "DTS-trawl" ~ "dts_trawl",
      dts_trip == TRUE & gear_class == "DTS-line" ~ "dts_line",
      dts_trip == TRUE & gear_class == "DTS-trap" ~ "dts_trap",
      dts_trip == TRUE ~ "dts_other",

      # Non-DTS trips
      dts_trip == FALSE & gear_class == "DTS-trawl" ~ "non_dts_trawl",
      dts_trip == FALSE & gear_class == "DTS-line" ~ "non_dts_line",
      dts_trip == FALSE & gear_class == "DTS-trap" ~ "non_dts_trap",
      dts_trip == FALSE ~ "non_dts_other",

      # anything left
      TRUE ~ "non_dts_other"
    )
  }

  data_dts_metier <- data_dts_gear_resolved |>
    mutate(metier = assign_metier(dts_trip, gear_class_lookup[resolved_gear]))

  tix_metier_mapping <- data_dts_metier |> distinct(LandingReceiptNum, metier)

  # Assesing results for ALL CATCH. Generate figures
  ## Assessing metiers over all catch
  # data_dts_metier %>%
  #   mutate(
  #     dts = is_dts_species(SpeciesName)
  #   ) |>
  #   group_by(metier) %>%
  #   summarise(
  #     nb_trips = n_distinct(LandingReceiptNum),
  #     total_lbs = sum(Pounds, na.rm = TRUE),
  #     .groups = "drop"
  #   ) %>%
  #   mutate(
  #     prop = total_lbs / sum(total_lbs)
  #   )

  ## Assessing metiers over all catch by year
  non_dts_other <- c(
    "dts_other",
    "non_dts_line",
    "non_dts_trap",
    "non_dts_other"
  )
  stats <- data_dts_metier %>%
    mutate(
      year = year(LandingDate),
      dts = is_dts_species(SpeciesName),
      metier = if_else(metier %in% non_dts_other, "non_dts_other", metier)
    ) %>%
    group_by(year, metier) %>%
    summarize(total_lbs = sum(Pounds, na.rm = T)) %>%
    ungroup() %>%
    group_by(year) %>%
    mutate(prop = total_lbs / sum(total_lbs)) %>%
    ungroup()

  metier_order <- c(
    "non_dts_trawl",
    # "non_dts_trap",
    "non_dts_other",
    # "non_dts_line",
    "dts_trawl",
    "dts_line",
    "dts_trap"
  )

  metier_colors <- c(
    rev(RColorBrewer::brewer.pal(3, "Reds"))[1:2],
    RColorBrewer::brewer.pal(3, "Blues") %>% rev()
  )

  pct_all_catch_by_metier <- ggplot(
    stats,
    aes(x = year, y = prop, fill = factor(metier, levels = metier_order))
  ) +
    geom_bar(stat = "identity", color = "grey30", size = 0.1) +
    labs(
      x = "Year",
      y = "Proportion of all annual landings\nfrom DTS vessels"
    ) +
    scale_x_continuous(breaks = seq(2012, 2022, 2)) + # as Figs S2, S4 (no 2010 label)
    scale_y_continuous(labels = scales::percent_format()) +
    scale_fill_manual(
      name = "Métier",
      values = metier_colors,
      labels = c(
        "dts_trawl" = "DTS trawl",
        "dts_line" = "DTS longline",
        "dts_trap" = "DTS trap",
        "non_dts_trawl" = "Non-DTS trawl",
        "non_dts_line" = "Non-DTS longline",
        "non_dts_trap" = "Non-DTS trap",
        "non_dts_other" = "Non-DTS other"
      )
    ) +
    theme_bw() +
    base_theme

  # Assesing results for DTS CATCH
  ## Assessing metiers over DTS catch
  # data_dts_metier %>%
  #   mutate(
  #     dts = is_dts_species(SpeciesName)
  #   ) |>
  #   filter(dts == TRUE) %>%
  #   group_by(metier) %>%
  #   summarise(
  #     nb_trips = n_distinct(LandingReceiptNum),
  #     total_lbs = sum(Pounds, na.rm = TRUE),
  #     .groups = "drop"
  #   ) %>%
  #   mutate(
  #     prop = total_lbs / sum(total_lbs)
  #   )

  ## Assessing metiers over DTS catch by year
  ### Number of trips for the dts metiers should match those from assessing all catch

  stats <- data_dts_metier %>%
    mutate(
      year = year(LandingDate),
      dts = is_dts_species(SpeciesName),
      metier = if_else(metier %in% non_dts_other, "non_dts_other", metier)
    ) %>%
    filter(dts == TRUE) |>
    group_by(year, metier) %>%
    summarize(total_lbs = sum(Pounds, na.rm = T)) %>%
    ungroup() %>%
    group_by(year) %>%
    mutate(prop = total_lbs / sum(total_lbs)) %>%
    ungroup()

  pct_dts_catch_by_metier <- ggplot(
    stats,
    aes(x = year, y = prop, fill = factor(metier, levels = metier_order))
  ) +
    geom_bar(stat = "identity", color = "grey30", size = 0.1) +
    labs(
      x = "Year",
      y = "Proportion of annual DTS landings\nfrom DTS vessels"
    ) +
    scale_x_continuous(breaks = seq(2012, 2022, 2)) + # as Figs S2, S4 (no 2010 label)
    scale_y_continuous(labels = scales::percent_format()) +
    scale_fill_manual(
      name = "Métier",
      values = metier_colors,
      labels = c(
        "dts_trawl" = "DTS trawl",
        "dts_line" = "DTS longline",
        "dts_trap" = "DTS trap",
        "non_dts_trawl" = "Non-DTS trawl",
        "non_dts_line" = "Non-DTS longline",
        "non_dts_trap" = "Non-DTS trap",
        "non_dts_other" = "Non-DTS other"
      )
    ) +
    theme_bw() +
    base_theme

  # Merge

  legend <- cowplot::get_legend(
    pct_dts_catch_by_metier +
      theme(
        legend.position = "right",
        legend.margin = margin(t = 0, r = 0, b = 0, l = -20),
        legend.box.margin = margin(0, 0, 0, -20)
      )
  )

  pct_all_catch_by_metier <- pct_all_catch_by_metier +
    theme(legend.position = "none")
  pct_dts_catch_by_metier <- pct_dts_catch_by_metier +
    theme(legend.position = "none")

  combined_plots <- cowplot::plot_grid(
    pct_all_catch_by_metier,
    pct_dts_catch_by_metier,
    labels = c("A", "B"),
    nrow = 1,
    align = "hv",
    axis = "tblr"
  )

  pct_catch_by_metier <- cowplot::plot_grid(
    combined_plots,
    legend,
    ncol = 2,
    rel_widths = c(4, 1) # Note: 'rel_widths' instead of 'widths'
  )


  # DTS species landings within DTS metiers figure
  stats3 <- data_dts_metier %>%
    mutate(year = year(LandingDate)) |>
    filter(
      metier %in% c("dts_trap", "dts_line", "dts_trawl"), # exclude dts_other
      is_dts_species(SpeciesName),
      # UPDATED 2026-12-07: mixed thornyheads left out (rule of three, as Fig S2)
      SpeciesName != "THORNYHEADS (MIXED)"
    ) %>%
    group_by(metier, SpeciesName, year) %>%
    summarize(landings_lbs = sum(Pounds, na.rm = T)) %>%
    ungroup() %>%
    mutate(
      metier = factor(
        metier,
        levels = c("dts_trawl", "dts_line", "dts_trap")
      ),
      SpeciesName = factor(
        SpeciesName,
        levels = setdiff(dts_species, "THORNYHEADS (MIXED)")
      )
    )

  dts_landings_by_dts_metier <- ggplot(
    stats3,
    aes(x = year, y = landings_lbs / 1e6, fill = metier)
  ) +
    # 2 x 2 layout (four species), legend below the panels
    facet_wrap(
      ~SpeciesName,
      ncol = 2,
      labeller = labeller(SpeciesName = facet_labels)
    ) +
    geom_bar(stat = "identity", color = "grey30", lwd = 0.2) +
    # Labels
    labs(x = "Year", y = "Landings (millions of lbs)") +
    scale_x_continuous(breaks = seq(2012, 2022, 2)) + # as Fig S2 (no 2010 label)
    # Legend
    scale_fill_manual(
      name = "Métier",
      values = RColorBrewer::brewer.pal(4, "Blues") %>% rev(),
      labels = c(
        "dts_trawl" = "DTS trawl",
        "dts_line" = "DTS longline",
        "dts_trap" = "DTS trap"
      )
    ) +
    # Theme
    theme_bw() +
    base_theme +
    theme(
      legend.key.size = unit(0.5, "cm"),
      legend.position = "bottom",
      legend.text = element_text(size = 10),
      legend.title = element_text(size = 13),
      strip.text = element_text(size = 10),
      axis.title = element_text(size = 10)
    )


  list(
    "dts_events_and_vessels_figure" = dts_events_and_vessels_figure,
    "dts_catch_by_trip_type" = dts_catch_by_trip_type,
    "pct_catch_by_metier" = pct_catch_by_metier,
    "dts_landings_by_dts_metier" = dts_landings_by_dts_metier
  )
}

# Sizes of the four figures, as in the analysis repo's
# save_dts_selection_figures() (inches)
dts_selection_figure_sizes <- list(
  dts_events_and_vessels_figure = c(w = 9, h = 4),
  dts_catch_by_trip_type = c(w = 9, h = 6),
  pct_catch_by_metier = c(w = 10.5, h = 4),
  dts_landings_by_dts_metier = c(w = 9, h = 6)
)

# ---- Stock prices (Table S4) ---------------------------------------------------

# Ex-vessel price of each stock used in the simulations (USD/kg), from the
# DISPLACE input Stock_prices_data.csv (one price per size group; they are
# equal, so the small-group price is reported)
generate_stock_price_table <- function(stock_prices_file) {
  prices <- readr::read_csv(stock_prices_file, show_col_types = FALSE)
  tibble::tibble(
    Stock = dplyr::case_when(
      prices$stock == "OTH" ~ "Other",
      TRUE ~ dplyr::coalesce(dts_name_from_code(prices$stock), prices$stock)
    ),
    `USD/kg` = round(prices$small, 2)
  )
}

# ---- Fleet-model calibration parameters (Table S5) ---------------------------

# The calibrated fleet parameters, from the analysis repo's
# inputs/run_parameters.csv (copied to data/model_settings). How each setting
# is applied (analysis repo r/functions_fisheries.R and
# targets_R/_targets_setup.R):
# - speed_q: quantile of each vessel's VMS speeds while fishing (fishing
#   speed) and above its fishing-speed threshold (steaming speed);
# - storage_q: quantile of each vessel's catch per trip (storage capacity);
# - duration_q: quantile of each vessel's trip durations (trip duration);
# - trip_time_cap "qNN": DISPLACE stops fishing when time at sea plus steaming
#   back reaches that quantile of the vessel's observed trip durations;
# - cpueq_<stock>: catch rate of each vessel-metier-port row = that quantile
#   of the catch per fishing hour of the row's trips that landed the stock;
#   the "other" stock keeps the row's mean catch rate.
# All runs (validation, scenario, no-exchange) must share these settings.
generate_calibration_parameters_table <- function(run_parameters_file) {
  rp <- readr::read_csv(run_parameters_file, show_col_types = FALSE,
                        col_types = readr::cols(.default = "c"))
  cpue_cols <- paste0("cpueq_", c("SAB", "MIP", "SJZ", "SJU"))
  cols <- c("speed_q", "storage_q", "duration_q", "trip_time_cap", cpue_cols)
  stopifnot(all(cols %in% names(rp)))
  same <- vapply(cols, function(cl) length(unique(rp[[cl]])) == 1, logical(1))
  if (!all(same)) {
    stop("Calibration settings differ between runs: ",
         paste(cols[!same], collapse = ", "))
  }
  p <- rp[1, cols]
  pct <- function(q) {
    n <- round(as.numeric(q) * 100)
    if (n == 50) return("50th percentile (median)")
    suffix <- if (n %% 100 %in% 11:13) "th" else
      switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
    paste0(n, suffix, " percentile")
  }
  cap <- p$trip_time_cap
  stopifnot(grepl("^q[0-9]+$", cap))
  stocks <- sub("^cpueq_", "", cpue_cols)
  tibble::tibble(
    Parameter = c(
      "Vessel fishing speed",
      "Vessel steaming speed",
      "Vessel storage capacity",
      "Vessel trip duration",
      "Maximum trip duration",
      paste(dts_name_from_code(stocks), "catch rate"),
      "Other species catch rate"
    ),
    Adjustment = c(
      paste(pct(p$speed_q), "of the vessel's observed fishing speeds"),
      paste(pct(p$speed_q), "of the vessel's observed steaming speeds"),
      paste(pct(p$storage_q), "of the vessel's observed catch per trip"),
      paste(pct(p$duration_q), "of the vessel's observed trip durations"),
      paste(pct(as.numeric(sub("^q", "", cap)) / 100),
            "of the vessel's observed trip durations"),
      paste(vapply(unlist(p[cpue_cols]), pct, character(1)),
            "of the observed catch per fishing hour"),
      "Mean observed catch per fishing hour"
    )
  )
}

# ---- Fleet selectivity of each metier (Table S12) -------------------------------

# Which stock-assessment fleet's selectivity each DTS metier uses, following
# the analysis repo's generate_selectivity_table() (r/functions_fisheries.R):
# survey, index and discard fleets are dropped; each fishery fleet is a trawl,
# non-trawl or "all" gear type; fleets of the same gear type are averaged; trawl
# metiers take the trawl selectivity and the others (longline, pot, other) the
# non-trawl one, and an "all" fleet serves both. Fleet labels as in Fig S5.
generate_metier_selectivity_fleet_table <- function(selectivity_file) {
  non_fleets <- c(
    "Hook_and_Line_Discard", "NWFSC_Slope", "Pot_Discard", "Recruitment_Index",
    "Trawl_Discard", "Triennial_Early", "Triennial_Late", "WCGBTS"
  )
  fleet_labels <- c(
    "Fishery" = "All fisheries", "CA" = "CA fisheries",
    "OR_WA" = "OR/WA fisheries", "Trawl" = "Trawl", "Trawl_S" = "CA trawl",
    "Trawl_N" = "OR/WA trawl", "Non-trawl" = "Non-trawl",
    "Fixed gear" = "Fixed gear", "Hook_and_Line" = "Hook & line", "Pot" = "Pot"
  )
  fleets <- readRDS(selectivity_file) |>
    dplyr::filter(!.data$fleet %in% non_fleets, .data$sex == "Average") |>
    dplyr::distinct(.data$species, .data$fleet) |>
    dplyr::mutate(
      gear_type = dplyr::case_when(
        fleet %in% c("Trawl", "Trawl_S", "Trawl_N") ~ "trawl",
        fleet %in% c("Fixed gear", "Non-trawl", "Hook_and_Line", "Pot") ~ "non-trawl",
        TRUE ~ "all"
      ),
      label = dplyr::coalesce(unname(fleet_labels[fleet]), fleet)
    )
  # Several fleets of one gear type are averaged
  by_gear <- fleets |>
    dplyr::group_by(.data$species, .data$gear_type) |>
    dplyr::summarise(
      label = paste(sort(.data$label), collapse = " + "),
      averaged = dplyr::n() > 1,
      .groups = "drop"
    ) |>
    dplyr::mutate(label = ifelse(.data$averaged, paste0(.data$label, " (averaged)"), .data$label))
  pick <- function(sp, gear) {
    x <- by_gear$label[by_gear$species == sp & by_gear$gear_type == gear]
    if (length(x) == 0) x <- by_gear$label[by_gear$species == sp & by_gear$gear_type == "all"]
    if (length(x) == 0) NA_character_ else x
  }
  species <- sort(unique(by_gear$species))
  tibble::tibble(
    Species = species,
    Trawl = vapply(species, pick, character(1), gear = "trawl"),
    Longline = vapply(species, pick, character(1), gear = "non-trawl"),
    Pot = vapply(species, pick, character(1), gear = "non-trawl"),
    Other = vapply(species, pick, character(1), gear = "non-trawl")
  )
}

# ---- Numbers quoted in the text, from the PacFIN fish tickets ---------------------
# Ported 2026-11-04 from the analysis repo's fisheries pipeline
# (r/functions_fisheries.R; targets dts_other_metier_summary,
# dts_paragraph_numbers, groundfish_revenue_shares), unchanged:
#  - summarize_dts_other_metier(), compute_dts_paragraph_numbers(): shares of
#    DTS catch by directed / non-directed / non-DTS-vessel fishing (Section
#    2.2) and the minor-metier numbers (S3);
#  - generate_groundfish_revenue_shares(): revenue share of the DTS species in
#    groundfish (abstract, introduction).

summarize_dts_other_metier <- function(
  raw_tix_data_2011_2023,
  dts_event_threshold = 0.5,
  dts_vessel_threshold = 0.25,
  gear_classification_path = "data/lookups/pacfin_gears_classification.csv"
) {
  # Collapse "NOM." (nominal) species variants into their canonical species
  # (e.g. "NOM. DOVER SOLE" -> "DOVER SOLE"), matching generate_selection_oi so
  # the same SpeciesName treatment is applied upstream and here.
  raw_tix_data_2011_2023 <- raw_tix_data_2011_2023 %>%
    mutate(
      SpeciesName = sub(
        "^\\s*NOM\\.\\s*",
        "",
        SpeciesName,
        ignore.case = TRUE
      )
    )

  # Identify DTS vessels
  vessels_oi <- raw_tix_data_2011_2023 %>%
    group_by(LandingReceiptNum, VesselID) %>%
    mutate(total_lbs = sum(Pounds, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(
      dts = grepl("sablefish|dover|thornyhead", SpeciesName, ignore.case = TRUE)
    ) %>%
    group_by(LandingReceiptNum, VesselID, dts, total_lbs) %>%
    summarise(lbs = sum(Pounds, na.rm = TRUE), .groups = "drop") %>%
    group_by(LandingReceiptNum, VesselID, dts) %>%
    mutate(pct = lbs / total_lbs) %>%
    ungroup() %>%
    filter(dts == TRUE) %>%
    mutate(dts_event = pct >= dts_event_threshold) %>%
    dplyr::select(LandingReceiptNum, VesselID, dts_event) %>%
    right_join(
      raw_tix_data_2011_2023,
      by = c("LandingReceiptNum", "VesselID")
    ) %>%
    mutate(dts_trip_yn = ifelse(is.na(dts_event), FALSE, dts_event)) %>%
    group_by(VesselID, dts_trip_yn) %>%
    summarise(nb_trips = n_distinct(LandingReceiptNum), .groups = "drop") %>%
    group_by(VesselID) %>%
    mutate(
      total_trips = sum(nb_trips, na.rm = TRUE),
      pct = nb_trips / total_trips,
      pct_dts = sum(pct * (dts_trip_yn == TRUE))
    ) %>%
    ungroup() %>%
    filter(pct_dts > dts_vessel_threshold) %>%
    distinct(VesselID) %>%
    pull()

  # Handle repeated receipt IDs
  repeat_receipts <- raw_tix_data_2011_2023 %>%
    dplyr::select(LandingReceiptNum, VesselID, LandingDate) %>%
    distinct() %>%
    count(LandingReceiptNum, name = "n_vessels") %>%
    filter(n_vessels > 1) |>
    pull(LandingReceiptNum)

  data_dts_gear <- raw_tix_data_2011_2023 |>
    mutate(
      newdate_clean = gsub("[^0-9]", "", LandingDate),
      LandingReceiptNum = ifelse(
        LandingReceiptNum %in% repeat_receipts,
        paste0(LandingReceiptNum, "_", newdate_clean),
        LandingReceiptNum
      )
    ) %>%
    dplyr::select(-newdate_clean) |>
    ungroup() |>
    group_by(LandingReceiptNum, VesselID) |>
    mutate(total_lbs = sum(Pounds, na.rm = TRUE)) |>
    ungroup() |>
    mutate(
      dts = grepl("sablefish|dover|thornyhead", SpeciesName, ignore.case = TRUE)
    ) |>
    group_by(LandingReceiptNum, VesselID, dts, total_lbs) |>
    summarise(lbs = sum(Pounds, na.rm = TRUE), .groups = "drop") |>
    group_by(LandingReceiptNum, VesselID, dts) |>
    mutate(pct = lbs / total_lbs) |>
    ungroup() |>
    filter(dts == TRUE) |>
    mutate(dts_event = pct >= dts_event_threshold) |>
    dplyr::select(LandingReceiptNum, VesselID, dts_event) |>
    right_join(
      raw_tix_data_2011_2023,
      by = c("LandingReceiptNum", "VesselID")
    ) |>
    mutate(dts_trip = ifelse(is.na(dts_event), FALSE, dts_event)) |>
    filter(VesselID %in% vessels_oi) |>
    dplyr::select(-dts_event)

  # Resolve gear per receipt
  data_dts_gear_resolved <- data_dts_gear |>
    group_by(LandingReceiptNum) |>
    add_count(GearName, name = "gear_count") |>
    mutate(
      n_gears = n_distinct(GearName),
      resolved_gear = case_when(
        n_gears == 1 ~ GearName[1],
        PrimaryGearName[1] %in% GearName ~ PrimaryGearName[1],
        TRUE ~ GearName[which.max(gear_count)]
      )
    ) |>
    ungroup()

  # Classify gear with the same criteria as the rest of the pipeline
  # (generate_selection_oi): a lookup from data/lookups/pacfin_gears_classification.csv
  # mapping each gear name to DTS-trawl / DTS-line / DTS-trap / Non-DTS. The
  # previous hardcoded gear-name vectors matched almost none of the actual
  # GearName strings (e.g. "TRAWL, FOOTROPE ...", "LONG LINE, SET", "FISH POT",
  # "bottom trawl - roller gear"), so most trawl/line/trap fell through to
  # dts_other, inflating it ~60x. "longline" metier names are retained here so
  # downstream consumers (compute_dts_paragraph_numbers) keep working.
  gear_classification <- suppressMessages(readr::read_csv(gear_classification_path))
  gear_class_lookup <- setNames(
    gear_classification$class,
    gear_classification$GEAR_NAMES
  )

  data_dts_metier <- data_dts_gear_resolved |>
    mutate(
      gear_class = gear_class_lookup[resolved_gear],
      metier = case_when(
        dts_trip == TRUE & gear_class == "DTS-trawl" ~ "dts_trawl",
        dts_trip == TRUE & gear_class == "DTS-line" ~ "dts_longline",
        dts_trip == TRUE & gear_class == "DTS-trap" ~ "dts_trap",
        dts_trip == TRUE ~ "dts_other",
        dts_trip == FALSE & gear_class == "DTS-trawl" ~ "non_dts_trawl",
        dts_trip == FALSE & gear_class == "DTS-line" ~ "non_dts_longline",
        dts_trip == FALSE & gear_class == "DTS-trap" ~ "non_dts_trap",
        dts_trip == FALSE ~ "non_dts_other",
        TRUE ~ "non_dts_other"
      )
    ) |>
    dplyr::select(-gear_class)

  # Number of trips classified as dts_other
  n_trips_dts_other <- data_dts_metier |>
    filter(metier == "dts_other") |>
    distinct(LandingReceiptNum) |>
    nrow()

  # Percent catch by metier
  pct_catch_by_metier <- data_dts_metier |>
    group_by(metier) |>
    summarize(total_lbs = sum(Pounds, na.rm = TRUE)) |>
    ungroup() |>
    mutate(pct = total_lbs / sum(total_lbs) * 100)

  # Total catch (absolute and relative) of DTS vs non-DTS species
  catch_dts_vs_non_dts <- data_dts_metier |>
    mutate(
      dts_species = grepl(
        "sablefish|dover|thornyhead",
        SpeciesName,
        ignore.case = TRUE
      )
    ) |>
    filter(dts_species == TRUE) |>
    group_by(metier) |>
    summarize(total_lbs = sum(Pounds, na.rm = TRUE)) |>
    ungroup() |>
    mutate(pct = total_lbs / sum(total_lbs) * 100)

  return(list(
    n_trips_dts_other = n_trips_dts_other,
    pct_catch_by_metier = pct_catch_by_metier,
    catch_dts_vs_non_dts = catch_dts_vs_non_dts
  ))
}

compute_dts_paragraph_numbers <- function(
  dts_other_metier_summary,
  selection_oi_from_tix_2011_2023,
  raw_tix_data_2011_2023
) {
  # Collapse "NOM." (nominal) species variants into their canonical species
  # (e.g. "NOM. DOVER SOLE" -> "DOVER SOLE"), matching generate_selection_oi so
  # the same SpeciesName treatment is applied upstream and here.
  raw_tix_data_2011_2023 <- raw_tix_data_2011_2023 %>%
    mutate(
      SpeciesName = sub(
        "^\\s*NOM\\.\\s*",
        "",
        SpeciesName,
        ignore.case = TRUE
      )
    )

  # DTS species: match any SpeciesName containing one of these keywords
  # (case-insensitive). Same treatment as generate_selection_oi so all
  # main_text categories partition the same set of DTS-species pounds. The
  # previous exact-string match against capitalized literals matched none of
  # the uppercase SpeciesName values (e.g. "DOVER SOLE", "NOM. DOVER SOLE"),
  # which is why this category returned 0.
  dts_species_keywords <- c("sablefish", "dover", "thornyhead")
  dts_species_pattern <- paste(dts_species_keywords, collapse = "|")
  is_dts_species <- function(x) {
    grepl(dts_species_pattern, x, ignore.case = TRUE)
  }

  s <- dts_other_metier_summary
  cm <- s$catch_dts_vs_non_dts
  pm <- s$pct_catch_by_metier

  lbs_directed <- sum(cm$total_lbs[grepl("^dts_", cm$metier)])
  lbs_non_directed <- sum(cm$total_lbs[grepl("^non_dts_", cm$metier)])

  # selection_oi_from_tix_2011_2023$vessels_oi is built (in generate_selection_oi)
  # by pulling VesselNum, so the non-DTS-vessel test must compare against
  # VesselNum here too. Comparing against VesselID matched nothing, so this
  # category previously captured the entire dataset's DTS catch.
  lbs_non_dts_vsl <- raw_tix_data_2011_2023 |>
    dplyr::filter(
      !VesselNum %in% selection_oi_from_tix_2011_2023$vessels_oi,
      is_dts_species(SpeciesName)
    ) |>
    dplyr::summarise(lbs = sum(Pounds, na.rm = TRUE)) |>
    dplyr::pull(lbs)

  total_lbs <- lbs_directed + lbs_non_directed + lbs_non_dts_vsl

  main_text_table <- tibble::tibble(
    category = c(
      "Directed DTS fishing by DTS vessels",
      "Non-directed DTS fishing by DTS vessels",
      "DTS catch by non-DTS vessels"
    ),
    total_lbs = c(lbs_directed, lbs_non_directed, lbs_non_dts_vsl),
    pct_of_dts_catch = 100 * total_lbs / total_lbs |> sum()
  )

  supp_table <- tibble::tibble(
    metric = c(
      "n_trips_dts_other",
      "pct_total_catch_dts_other",
      "pct_dts_catch_non_dts_trawl",
      "pct_dts_catch_other_non_dts_metiers"
    ),
    value = c(
      s$n_trips_dts_other,
      pm |> dplyr::filter(metier == "dts_other") |> dplyr::pull(pct),
      cm |> dplyr::filter(metier == "non_dts_trawl") |> dplyr::pull(pct),
      cm |>
        dplyr::filter(
          metier %in%
            c(
              "non_dts_longline",
              "non_dts_trap",
              "non_dts_other"
            )
        ) |>
        dplyr::summarise(pct = sum(pct)) |>
        dplyr::pull(pct)
    ),
    unit = c("trips", "% of total catch", "% of DTS catch", "% of DTS catch")
  )

  list(
    main_text = main_text_table,
    supplement = supp_table
  )
}

generate_groundfish_revenue_shares <- function(
  raw_tix_data_2011_2023,
  groundfish_species = c(
    # --- Original list from DISPLACE-california-paper (Wang et al. 2024,
    #     available in CDFW_process4match.R), kept verbatim ---
    "leopard shark",
    "sanddabs",
    "flounder starry",
    "flounder unspecified",
    "turbot",
    "sole bigmouth",
    "sole rock",
    "sole fantail",
    "sole sand",
    "sole english",
    "sole butter",
    "sole tongue",
    "halibut california",
    "cabezon",
    "scorpionfish",
    "staghorn sculpin",
    "yellowchin sculpin",
    "lingcod",
    "sole petrale",
    "halibut pacific",
    "north pacific hake",
    "flounder arrowtooth",
    "rockfish",
    "sablefish",
    "spiny dogfish",
    "sole dover",
    "sole rex",
    "thornyhead",
    # --- Added for this dataset's PacFIN SpeciesName values (entries above
    #     missed them due to naming differences; nothing removed) ---
    # data has singular "PACIFIC/LONGFIN/SPECKLED SANDDAB" (above "sanddabs"
    # only matched the plural "UNSP. SANDDABS"):
    "sanddab",
    # data labels Pacific hake as "PACIFIC WHITING" (above "north pacific hake"
    # matched nothing):
    "pacific whiting"
  ), # Groundfish list based on Wang et al. (2024) (available in CDFW_process4match.R)
  focal_species = c("sablefish", "sole dover", "thornyhead")
) {
  make_pattern <- function(entries) {
    parts <- vapply(
      strsplit(entries, "\\s+"),
      function(words) {
        paste0("(?:", paste0("(?=.*", words, ")", collapse = ""), ".+)")
      },
      character(1)
    )
    paste(parts, collapse = "|")
  }

  pattern_all <- make_pattern(groundfish_species)
  pattern_focal <- make_pattern(focal_species)

  # Match the patterns on the distinct species names only, then select rows by
  # name. UPDATED 2026-09-30: the regex ran on every ticket row (~3 min).
  species_names <- dplyr::distinct(raw_tix_data_2011_2023, SpeciesName)
  groundfish_names <- species_names$SpeciesName[grepl(
    pattern_all,
    species_names$SpeciesName,
    ignore.case = TRUE,
    perl = TRUE
  )]
  focal_names <- species_names$SpeciesName[grepl(
    pattern_focal,
    species_names$SpeciesName,
    ignore.case = TRUE,
    perl = TRUE
  )]

  matched_groundfish_species <- species_names |>
    dplyr::filter(SpeciesName %in% groundfish_names) |>
    dplyr::arrange(SpeciesName)

  matched_focal_species <- species_names |>
    dplyr::filter(SpeciesName %in% focal_names) |>
    dplyr::arrange(SpeciesName)

  summary <- raw_tix_data_2011_2023 |>
    dplyr::summarise(
      total_rev = sum(TotalPrice, na.rm = TRUE),
      groundfish_rev = sum(
        TotalPrice[SpeciesName %in% groundfish_names],
        na.rm = TRUE
      ),
      focal_rev = sum(
        TotalPrice[SpeciesName %in% focal_names],
        na.rm = TRUE
      ),
      pct_of_total = 100 * focal_rev / total_rev,
      pct_of_groundfish = 100 * focal_rev / groundfish_rev
    )

  list(
    matched_groundfish_species = matched_groundfish_species,
    matched_focal_species = matched_focal_species,
    summary = summary
  )
}
