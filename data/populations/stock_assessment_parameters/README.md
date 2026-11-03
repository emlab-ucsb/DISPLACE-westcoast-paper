# Stock-assessment parameters

Population parameters of the four DTS stocks (sablefish, Dover sole, shortspine
and longspine thornyhead), extracted from their Stock Synthesis (SS3) assessment
models. The pop pipeline (and setup, fisheries and report) read them from here.

These files are derived from **public** US West Coast groundfish stock
assessments (NOAA NWFSC, reviewed by the PFMC), so they are kept in git as an
exception to the `data/**/*.rds` rule in `.gitignore`. The SS3 model files they
come from are large and stay in Nextcloud `raw/stock_assessments/` (see the
README there for their original names and provenance).

## How they are made

Not by a targets pipeline: by the three scripts in `r/pop_preprocessing/`, run
by hand from the repo root, in order, with the project's R (4.6.1) and renv.
They need **r4ss 1.54.0 from GitHub**: CRAN's r4ss 1.44.0 (2022) cannot read
these SS3 versions (3.30.21-3.30.23). It is in the project's `renv.lock`
(since 2026-09-29, with tidyverse, which the scripts also use), so
`renv::restore()` installs it. They read the SS3 models with
`r4ss::SS_output()` and write here. Set `POP_PREPROCESSING_OUTDIR` to write
elsewhere, for example to compare a rerun with these files.

**Lengths in `DTS_number_at_length.Rds`.** `length_cm` is the label Stock
Synthesis gives each population length bin, which is the bin's **lower edge**
(e.g. 49 = fish of 49-50 cm), not the fish length. `length_mid_cm` is the bin's
midpoint (lower edge + half the bin width: +0.5 cm, +1 cm for shortspine
thornyhead's 2 cm bins), as SS reports it (`Len_mid`, `CompReport.sso`).
ADDED 2026-09-29; the rest of the file is unchanged.

| Script | Model(s) read | Writes |
|---|---|---|
| `Step1_extract_assessment_output.R` | all four | `DTS_number_at_length.Rds`, `DTS_spawning_stock_biomass.Rds`, `DTS_stock_recruit_parameters.Rds`, `DTS_growth_parameters.Rds`, `DTS_fleet_selectivity.Rds`, `DTS_fleet_selectivity_age.Rds` |
| `Step2_shortspine_ssb_and_recruitment.R` | shortspine thornyhead 2023 | `shortspine_ssb_timeseries_in_mt.Rds`, `DTS_stock_recruit_parameters_shortspine.csv` (Beverton-Holt a and b against SSB in tonnes) |
| `Step3_sablefish_ssb_and_recruitment.R` | sablefish 2025 | `sablefish_ssb_timeseries_in_mt.Rds`, `DTS_stock_recruit_parameters_sablefish.csv` (same, for sablefish) |

The pop pipeline replaces the sablefish and shortspine stock-recruit values of
`DTS_stock_recruit_parameters.Rds` with the two csv files.

## How they reach DISPLACE: Stock_biological_traits.csv

The population parameters DISPLACE reads come from `Stock_biological_traits.csv`
(one row per stock). The pop pipeline starts from the template
`inputs/project_base_inputs/POPULATIONS/Stock_biological_traits.csv` and
overwrites some of its columns with values from these files; the other
columns keep the values entered by hand in the template. Routine 04 then
copies the columns DISPLACE uses into the processed inputs
(`popsspe_<application>/Stock_biological_traits.csv`).

**Set by code from these files (14 columns).** Per stock, from the "Average"
(both sexes) rows:

| Columns | Source | Written by (r/functions_pop.R) |
|---|---|---|
| `Linf`, `CV_Linf`, `K`, `t0`, `nat_M` | `DTS_growth_parameters.Rds` | `update_default_bio_params()` |
| `a` (x 1000, cm to g), `b` | `DTS_growth_parameters.Rds` (length-weight) | `update_default_bio_params()` |
| `L50`, `mat_B` | maturity ogive (Step 1) | `update_default_bio_params()` |
| `alpha`, `beta`, `CV_recru` | `DTS_stock_recruit_parameters.Rds`, with the sablefish and shortspine csv files | `update_default_bio_params()` |
| `ssb_assessment` | SSB in 2011 (`DTS_spawning_stock_biomass.Rds`, shortspine from `shortspine_ssb_timeseries_in_mt.Rds`) | `update_default_bio_params()` |
| `sz_bin_cm` | derived from `Linf` (Linf / 13) | `generate_abundances_at_szgroup()` |

The same values are written as tables in `tables/other/` (`tbl-dts_growth_parameters.csv`,
`tbl-dts_lw_parameters.csv`, `tbl-dts_maturity_parameters.csv`,
`tbl-dts_natural_mortality.csv`, `tbl-dts_stock_recruit_parameters.csv`); the
2011 SSB (`ssb_assessment`) is shown in `figures/other/fig-dts_ssb_time_series.png`
(it has no table since 2026-09-29; it is not used by the baseline scenarios,
which have no TAC or harvest-control rule). `nat_M` has come from these files since 2026-09-29;
before, the template value was used (sablefish 0.0652, from an earlier
assessment; the 2025 assessment has 0.0878).

**Entered by hand in the template (28 columns); not updated by code.** They
must be updated by hand if an assessment changes:

- management and fishing mortality: `r_age`, `tac_tons`, `fbar_age_min`,
  `fbar_age_max`, `F_target`, `F_percent`, `TAC_percent`, `FMSYlower`,
  `FMSYupper`, `FMSY`, `fbar_assessment`, `mls_cat`, `mls`;
- movement and diffusion: `mov_km_yr`, `diff_nbhours`, `diff_tolerance`,
  `diff_iterations`;
- `unit_sizebin` (1 for all stocks);
- empty (NA for every stock; routine 04 writes them as 0): `Winf`, `k`,
  `B_trigger`, `mat`, `mat_cat`, `etha_m`, `kappa`, `q`, `n`, `fzeroest`.

**Labels (6 columns):** `UseIt`, `stock`, `species`, `common_name`,
`Source_Biology`, `Source_Stock`.

The implicit population OTH gets a copy of the sablefish row as updated above,
with its own code (`include_implicit_sp_inputs()`).

## History

First produced on 2026-05-20 by C. Free (original scripts and outputs in
Dropbox `displace-westcoast/data/pop_data/`).

The files here were regenerated on 2026-09-28 by running the repo scripts
(R 4.6.1, r4ss 1.54.0, the release current in May 2026). Against the May
files: 4 identical, 6 differ only in the last floating-point digit (max
relative difference 1.7e-15), same structure and missing values. R 4.5.0 and
R 4.6.1 give identical files. A from-scratch setup and pop run with these files
gave DISPLACE inputs identical to a run with the May files (all 461 application
files); the only change was one digit in the 15th significant figure of the
shortspine Beverton-Holt b in `tables/other/tbl-dts_stock_recruit_parameters.csv`.
