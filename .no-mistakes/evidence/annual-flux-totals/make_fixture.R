# Build a disposable 040 input set in the 030 / 009 / 010 layouts.
# usage: Rscript make_fixture.R <out_dir> <first_month> <last_month> [dup]
args <- commandArgs(trailingOnly = TRUE)
out <- args[1]; first <- args[2]; last <- args[3]; dup <- length(args) > 3 && args[4] == "dup"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (d in c("run", "data", "model_out", "downscale", "cache")) dir.create(file.path(out, d), showWarnings = FALSE)
set.seed(1)

# design points: 10 annual (row crop), 8 woody
dp <- data.frame(
  id = sprintf("dp%02d", 1:18),
  site.pft = c(rep("row", 10), rep("woody_perennial", 8)),
  lat = 36 + runif(18, 0, 3), lon = -121 + runif(18, 0, 2)
)
dp$pft <- ifelse(dp$site.pft == "row", "annual crop", "woody perennial crop")
fields <- data.frame(
  site_id = c(dp$id, sprintf("f%03d", 1:60)),
  pft = c(dp$pft, rep(c("annual crop", "woody perennial crop"), each = 30))
)
fields$cov1 <- runif(nrow(fields)); fields$cov2 <- runif(nrow(fields)); fields$cov3 <- runif(nrow(fields))
fields$climregion_id <- sample(1:3, nrow(fields), TRUE)
fields$area_ha <- round(runif(nrow(fields), 1, 50), 2)
fields$county <- sample(c("Yolo", "Fresno", "Kern"), nrow(fields), TRUE)

readr::write_csv(dp[, c("id", "lat", "lon", "site.pft")], file.path(out, "model_out", "site_info.csv"))
readr::write_csv(fields[, c("site_id", "cov1", "cov2", "cov3", "climregion_id")], file.path(out, "covariates.csv"))
readr::write_csv(data.frame(site_id = fields$site_id, dominant_pft = fields$pft), file.path(out, "field_attributes.csv"))
pts <- sf::st_as_sf(data.frame(site_id = fields$site_id, county = fields$county, area_ha = fields$area_ha,
                               x = runif(nrow(fields), -121, -119), y = runif(nrow(fields), 36, 39)),
                    coords = c("x", "y"), crs = 4326)
sf::write_sf(sf::st_buffer(sf::st_transform(pts, 3310), 100), file.path(out, "ca_fields.gpkg"))

# monthly means in 030 layout
months <- seq(as.POSIXct(paste0(first, "-01"), tz = "UTC"), as.POSIXct(paste0(last, "-01"), tz = "UTC"), by = "month")
seasonal <- c(0.5, 0.6, 1.0, 1.5, 2.0, 2.5, 2.5, 2.0, 1.5, 1.0, 0.6, 0.2)  # December is low
year_fac <- c(`2022` = 1.0, `2023` = 1.2, `2024` = 1.3)
grid <- expand.grid(m = seq_along(months), s = seq_len(nrow(dp)), ens = 1:2)
mo <- as.integer(format(months[grid$m], "%m")); yr <- format(months[grid$m], "%Y")
cov1 <- fields$cov1[match(dp$id[grid$s], fields$site_id)]
base <- data.frame(scenario = "baseline", datetime = format(months[grid$m], "%Y-%m-%dT%H:%M:%SZ"),
                   site_id = dp$id[grid$s], lat = dp$lat[grid$s], lon = dp$lon[grid$s], pft = dp$pft[grid$s],
                   parameter = grid$ens)
ens_fac <- c(1, 1.5)[grid$ens]
n2o <- transform(base, variable = "N2O_flux", variable_type = "flux",
                 prediction = 1e-11 * seasonal[mo] * year_fac[yr] * ens_fac)
ch4 <- transform(base, variable = "CH4_flux", variable_type = "flux",
                 prediction = c(1e-15, -2e-15)[grid$ens] * seasonal[mo] * year_fac[yr])
soc <- transform(base, variable = "TotSoilCarb", variable_type = "pool",
                 prediction = 5 + 3 * cov1 + 0.01 * grid$m + 0.2 * (grid$ens - 1))
# one NA month: dp01, member 1, March of the first year (030 keeps NA when all sub-monthly values are NA)
na_row <- n2o$site_id == "dp01" & n2o$parameter == 1 & substr(n2o$datetime, 6, 7) == "03" &
  substr(n2o$datetime, 1, 4) == substr(first, 1, 4)
n2o$prediction[na_row] <- NA
ens <- rbind(soc, n2o, ch4)
if (dup) ens <- rbind(ens, n2o[1, ])
readr::write_csv(ens, file.path(out, "ensemble_output.csv"), na = "NA")
cat("rows:", nrow(ens), "months:", length(months), "NA rows:", sum(is.na(ens$prediction)), "\n")
