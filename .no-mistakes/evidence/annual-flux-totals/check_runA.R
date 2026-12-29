# Independent oracle: literal calendar month lengths, not lubridate.
args <- commandArgs(trailingOnly = TRUE); T <- args[1]
seasonal <- c(0.5, 0.6, 1.0, 1.5, 2.0, 2.5, 2.5, 2.0, 1.5, 1.0, 0.6, 0.2)
d365 <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
annual <- function(rate_scale, yf, days = d365) sum(rate_scale * yf * seasonal * days * 86400) * 1e4  # kg/ha/yr
old_dec <- function(rate_scale, yf) rate_scale * yf * seasonal[12] * 365.25 * 86400 * 1e4
exp <- data.frame(
  model_output = c("N2O_flux", "N2O_flux", "CH4_flux", "CH4_flux"), ensemble = c(1, 2, 1, 2),
  scale = c(1e-11, 1.5e-11, 1e-15, -2e-15))
exp$annual_2023 <- mapply(annual, exp$scale, 1.2)
exp$annual_2022 <- mapply(annual, exp$scale, 1.0)
exp$delta_oracle <- exp$annual_2023 - exp$annual_2022
exp$old_dec2023_rate_x_365.25 <- mapply(old_dec, exp$scale, 1.2)
exp$old_jun2024_rate_x_365.25 <- exp$scale * 1.3 * seasonal[6] * 365.25 * 86400 * 1e4

summ <- function(dir) {
  p <- readr::read_csv(file.path(dir, "downscale", "downscaled_preds.csv"), show_col_types = FALSE)
  p |> dplyr::filter(model_output %in% c("N2O_flux", "CH4_flux"), pft %in% c("annual crop", "woody perennial crop")) |>
    dplyr::summarise(n_fields = dplyr::n_distinct(site_id), min = min(density_per_ha), max = max(density_per_ha),
                     .by = c(model_output, ensemble))
}
new <- summ(file.path(T, "runA")); old <- summ(file.path(T, "runA_base"))
cmp <- exp |> dplyr::left_join(dplyr::rename(new, new_min = min, new_max = max), by = c("model_output", "ensemble")) |>
  dplyr::left_join(dplyr::select(old, model_output, ensemble, base_min = min, base_max = max), by = c("model_output", "ensemble"))
options(width = 250, pillar.sigfig = 6)
print(as.data.frame(cmp[, c("model_output", "ensemble", "n_fields", "annual_2023", "new_min", "new_max",
                            "old_jun2024_rate_x_365.25", "base_min", "base_max")]), digits = 7)
rel <- function(a, b) abs(a - b) / abs(b)
ok_new <- all(rel(cmp$new_min, cmp$annual_2023) < 1e-9 & rel(cmp$new_max, cmp$annual_2023) < 1e-9)
cat("\nNEW 040: every field's flux density equals the oracle 2023 calendar-year total:", ok_new, "\n")
cat("BASE 040: flux density equals last-month rate x 365.25 d (old bug):",
    all(rel(cmp$base_min, cmp$old_jun2024_rate_x_365.25) < 1e-9), "\n")
cat("CH4 sign kept (member 2 negative, member 1 positive, none zeroed):",
    all(cmp$new_max[cmp$model_output == "CH4_flux" & cmp$ensemble == 2] < 0) &&
    all(cmp$new_min[cmp$model_output == "CH4_flux" & cmp$ensemble == 1] > 0), "\n")

# deltas
dl <- readr::read_csv(file.path(T, "runA", "downscale", "downscaled_deltas.csv"), show_col_types = FALSE) |>
  dplyr::filter(model_output %in% c("N2O_flux", "CH4_flux")) |>
  dplyr::summarise(dmin = min(delta_density_per_ha), dmax = max(delta_density_per_ha), .by = c(model_output, ensemble))
dc <- exp |> dplyr::left_join(dl, by = c("model_output", "ensemble"))
print(as.data.frame(dc[, c("model_output", "ensemble", "delta_oracle", "dmin", "dmax")]), digits = 7)
cat("NEW 040: flux delta = 2023 total - 2022 total (oracle):",
    all(rel(dc$dmin, dc$delta_oracle) < 1e-9 & rel(dc$dmax, dc$delta_oracle) < 1e-9), "\n")

# pools unchanged: TotSoilCarb in Mg C/ha, end date is the last month (2024-06)
pp <- readr::read_csv(file.path(T, "runA", "downscale", "downscaled_preds.csv"), show_col_types = FALSE) |>
  dplyr::filter(model_output == "TotSoilCarb")
pb <- readr::read_csv(file.path(T, "runA_base", "downscale", "downscaled_preds.csv"), show_col_types = FALSE) |>
  dplyr::filter(model_output == "TotSoilCarb")
cat("TotSoilCarb rows new/base:", nrow(pp), nrow(pb), " density range new:", range(pp$density_per_ha),
    " base:", range(pb$density_per_ha), "\n")
md <- jsonlite::read_json(file.path(T, "runA", "downscale", "downscaled_preds_metadata.json"))
cat("metadata density_per_ha:", md$columns$density_per_ha, "\n")
cat("metadata start/end:", md$start_date, md$end_date, "\n")
