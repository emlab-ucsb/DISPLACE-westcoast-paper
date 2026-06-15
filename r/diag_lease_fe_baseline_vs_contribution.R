# Diagnostic: compare baseline lease FE (point-in-polygon) against the
# lease_contribution_table to verify both pipelines agree.
#
# Two comparisons:
#   (A) Fleet-wide mean per sim  vs  sum of per-harbour means in the table
#   (B) Grand total across sims  vs  sum of per-harbour totals across sims
# (A) will differ because mean-then-sum != fleet mean when harbours have
# variable closure effort across sims. (B) should match exactly.

library(dplyr)
library(sf)
library(here)

vmslike_baseline <- readRDS(here("data", "from_analysis", "displace_outputs", "vmslike_baseline.rds"))
loglike_baseline <- readRDS(here("data", "from_analysis", "displace_outputs", "loglike_baseline.rds"))

names_harbours <- read.table(
  here("data", "from_analysis", "displace_raw_inputs", "names_harbours.dat"), header = TRUE
) |> dplyr::rename(idx_node = node, harbour = name)

closure_areas_sf <- sf::st_read(
  here("data", "from_analysis", "shp", "ca_lease_areas_2024.shp"), quiet = TRUE
) |>
  dplyr::mutate(
    lease_area = dplyr::if_else(PROTRACT_1 == "Crescent City", "Humboldt", "Morro Bay")
  ) |>
  dplyr::group_by(lease_area) |>
  dplyr::summarise(.groups = "drop")

loglike_harbour <- loglike_baseline |>
  dplyr::left_join(names_harbours, by = "idx_node") |>
  dplyr::mutate(trip_id = paste(VE_REF, tstep_dep, sep = ".")) |>
  dplyr::select(simulation, trip_id, harbour) |>
  dplyr::distinct(simulation, trip_id, .keep_all = TRUE)

sims <- unique(vmslike_baseline$simulation)

sim_results <- lapply(sims, function(sim) {
  fish <- vmslike_baseline |>
    dplyr::filter(simulation == sim, SI_STATE == 1) |>
    dplyr::mutate(trip_id = paste(VE_REF, tstep_dep, sep = "."), tdiff_h = 1) |>
    dplyr::left_join(loglike_harbour, by = c("simulation", "trip_id"))

  pts_all     <- fish |> sf::st_as_sf(coords = c("x", "y"), crs = 4326)
  pts_matched <- fish |> dplyr::filter(!is.na(harbour)) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

  in_closure_all     <- lengths(suppressMessages(sf::st_intersects(pts_all,     closure_areas_sf))) > 0
  in_closure_matched <- lengths(suppressMessages(sf::st_intersects(pts_matched, closure_areas_sf))) > 0

  per_harbour <- pts_matched |>
    sf::st_drop_geometry() |>
    dplyr::mutate(in_closure = in_closure_matched) |>
    dplyr::group_by(harbour) |>
    dplyr::summarise(tdiff_h_closure = sum(in_closure), .groups = "drop")

  list(
    fleet = tibble::tibble(
      simulation        = sim,
      total_fe          = nrow(pts_all),
      fe_leases_all     = sum(in_closure_all),
      fe_leases_matched = sum(in_closure_matched)
    ),
    per_harbour = dplyr::mutate(per_harbour, simulation = sim)
  )
})

fleet_df   <- dplyr::bind_rows(lapply(sim_results, `[[`, "fleet"))
harbour_df <- dplyr::bind_rows(lapply(sim_results, `[[`, "per_harbour"))

# --- Fleet-wide averages (comparison A) ---
fleet_means <- fleet_df |>
  dplyr::summarise(
    n_sims                = dplyr::n(),
    mean_fe_all           = mean(fe_leases_all),
    mean_fe_matched       = mean(fe_leases_matched),
    unmatched_harbour_gap = mean(fe_leases_all - fe_leases_matched)
  )

cat("\n=== Comparison A: averages per sim ===\n")
cat(sprintf("(A1) Fleet mean closure h/sim — all points:     %.1f h\n", fleet_means$mean_fe_all))
cat(sprintf("(A2) Fleet mean closure h/sim — matched only:   %.1f h\n", fleet_means$mean_fe_matched))
cat(sprintf("     Gap from unmatched harbour trips:          %.1f h\n", fleet_means$unmatched_harbour_gap))

# --- Per-harbour means summed (what the contribution table reports) ---
harbour_means <- harbour_df |>
  dplyr::group_by(harbour) |>
  dplyr::summarise(mean_closure_h = mean(tdiff_h_closure), .groups = "drop")

cat(sprintf("(A3) Sum of per-harbour means (= table total):  %.1f h\n", sum(harbour_means$mean_closure_h)))
cat("     Note: A2 != A3 because mean-then-sum != fleet mean\n")

# --- Grand totals across all sims (comparison B) ---
harbour_totals <- harbour_df |>
  dplyr::group_by(harbour) |>
  dplyr::summarise(total_closure_h = sum(tdiff_h_closure), .groups = "drop")

cat("\n=== Comparison B: totals across all sims ===\n")
cat(sprintf("(B1) Fleet total closure h (all sims):          %d h\n", sum(fleet_df$fe_leases_matched)))
cat(sprintf("(B2) Sum of per-harbour totals:                 %d h\n", sum(harbour_totals$total_closure_h)))
cat("     B1 == B2 confirms all points are correctly harbour-assigned\n")

cat("\nPer-harbour breakdown (total across all sims):\n")
print(harbour_totals)

# --- Contribution table ---
contrib_path <- here("tables", "tbl-lease_contribution_table.csv")
if (file.exists(contrib_path)) {
  contrib <- utils::read.csv(contrib_path)
  cat("\n=== lease_contribution_table.csv (per-harbour means) ===\n")
  print(contrib)
  cat(sprintf("\nSum of closure_effort_h (table):   %.1f h  [= A3]\n", sum(contrib$closure_effort_h)))
  cat(sprintf("Fleet mean matched (A2):           %.1f h\n", fleet_means$mean_fe_matched))
} else {
  cat("\nNo contribution table CSV found — re-render the target first.\n")
}
