T <- commandArgs(trailingOnly = TRUE)[1]
seasonal <- c(0.5, 0.6, 1.0, 1.5, 2.0, 2.5, 2.5, 2.0, 1.5, 1.0, 0.6, 0.2)
d366 <- c(31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)  # 2024 is a leap year
d365 <- replace(d366, 2, 28)
exp <- data.frame(model_output = c("N2O_flux", "N2O_flux", "CH4_flux", "CH4_flux"), ensemble = c(1, 2, 1, 2),
                  scale = c(1e-11, 1.5e-11, 1e-15, -2e-15) * 1.3)
exp$oracle_2024_leap <- sapply(exp$scale, function(s) sum(s * seasonal * d366 * 86400) * 1e4)
exp$wrong_if_28_day_feb <- sapply(exp$scale, function(s) sum(s * seasonal * d365 * 86400) * 1e4)
p <- readr::read_csv(file.path(T, "runB", "downscale", "downscaled_preds.csv"), show_col_types = FALSE)
got <- p |> dplyr::filter(model_output %in% c("N2O_flux", "CH4_flux")) |>
  dplyr::summarise(n = dplyr::n(), min = min(density_per_ha), max = max(density_per_ha), .by = c(model_output, ensemble))
cmp <- dplyr::left_join(exp, got, by = c("model_output", "ensemble"))
print(as.data.frame(cmp[, -3]), digits = 9)
rel <- function(a, b) abs(a - b) / abs(b)
cat("single leap year: flux density equals 366-day oracle:",
    all(rel(cmp$min, cmp$oracle_2024_leap) < 1e-9 & rel(cmp$max, cmp$oracle_2024_leap) < 1e-9), "\n")
d <- readr::read_csv(file.path(T, "runB", "downscale", "downscaled_deltas.csv"), show_col_types = FALSE)
cat("delta rows by model_output:\n"); print(table(d$model_output))
cat("flux delta rows present (should be 0):", sum(d$model_output %in% c("N2O_flux", "CH4_flux")), "\n")
cat("TotSoilCarb delta rows present (should be > 0):", sum(d$model_output == "TotSoilCarb"), "\n")
