library(testthat)

# Monthly rows in the 030 layout for one site and member, 2019 to 2020
# (2020 is a leap year), with a rate that changes every month.
make_monthly <- function(variable, rate_fn, years = 2019:2020) {
  months <- seq(
    as.POSIXct(paste0(min(years), "-01-01"), tz = "UTC"),
    as.POSIXct(paste0(max(years), "-12-01"), tz = "UTC"),
    by = "month"
  )
  tibble::tibble(
    scenario = "baseline",
    datetime = months,
    site_id = "s1",
    lat = 38.5,
    lon = -121.7,
    pft = "annual crop",
    ensemble = 1,
    variable = variable,
    variable_type = "flux",
    prediction = rate_fn(seq_along(months))
  )
}

test_that("flux annual total is the sum of monthly means times month lengths", {
  monthly <- make_monthly("N2O_flux", function(i) i * 1e-10)
  out <- annualize_flux(monthly, flux_vars = c("N2O_flux", "CH4_flux"))

  # calendar month lengths; 2020 is a leap year with a 29 day February
  days19 <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
  days20 <- replace(days19, 2, 29)
  expected <- c(
    sum((1:12) * 1e-10 * days19 * 86400),
    sum((13:24) * 1e-10 * days20 * 86400)
  )

  expect_equal(nrow(out), 2)
  expect_equal(lubridate::year(out$datetime), c(2019, 2020))
  expect_equal(out$prediction, expected)
  # 2020 has 366 days; a single month times a 365.25 day year is not the total
  last_month_scaled <- monthly$prediction[24] * 365.25 * 86400
  expect_false(isTRUE(all.equal(out$prediction[2], last_month_scaled)))
})

test_that("constant rate integrates to rate times seconds in the year", {
  monthly <- make_monthly("CH4_flux", function(i) rep(2e-9, length(i)))
  out <- annualize_flux(monthly, flux_vars = "CH4_flux")
  expect_equal(out$prediction, 2e-9 * c(365, 366) * 86400)
})

test_that("pools pass through unchanged", {
  flux <- make_monthly("N2O_flux", function(i) i * 1e-10)
  pool <- make_monthly("TotSoilCarb", function(i) 5 + i / 100) |>
    dplyr::mutate(variable_type = "pool")
  out <- annualize_flux(dplyr::bind_rows(pool, flux), flux_vars = "N2O_flux")

  expect_equal(dplyr::filter(out, variable == "TotSoilCarb"), pool)
  expect_equal(names(out), names(pool))
  expect_s3_class(out$datetime, "POSIXct")
})

test_that("small CH4 values are kept, not zeroed or dropped", {
  monthly <- make_monthly("CH4_flux", function(i) rep(1e-14, length(i)))
  out <- annualize_flux(monthly, flux_vars = "CH4_flux")

  expect_equal(nrow(out), 2)
  expect_true(all(out$prediction > 0))
  expect_equal(out$prediction, 1e-14 * c(365, 366) * 86400)
  # about 3e-3 kg CH4-C per ha per yr after unit conversion
  kg_ha_yr <- convert_to_reporting_units(out$prediction, "CH4_flux",
                                         flux_vars = "CH4_flux")
  expect_equal(kg_ha_yr, 1e-14 * c(365, 366) * 86400 * 1e4)
})

test_that("an incomplete year is dropped and complete years kept", {
  monthly <- make_monthly("N2O_flux", function(i) i * 1e-10) |>
    dplyr::filter(!(lubridate::year(datetime) == 2020 &
                      lubridate::month(datetime) == 12))
  out <- annualize_flux(monthly, flux_vars = "N2O_flux")
  expect_equal(lubridate::year(out$datetime), 2019)
})

test_that("a missing month makes the annual total NA rather than smaller", {
  monthly <- make_monthly("N2O_flux", function(i) i * 1e-10)
  monthly$prediction[3] <- NA_real_
  out <- annualize_flux(monthly, flux_vars = "N2O_flux")
  expect_true(is.na(out$prediction[1]))
  expect_false(is.na(out$prediction[2]))
})

test_that("each site and member is integrated separately", {
  a <- make_monthly("N2O_flux", function(i) rep(1e-10, length(i)))
  b <- a |>
    dplyr::mutate(ensemble = 2, prediction = 3e-10)
  out <- annualize_flux(dplyr::bind_rows(a, b), flux_vars = "N2O_flux")

  expect_equal(nrow(out), 4)
  by_member <- out |>
    dplyr::filter(lubridate::year(datetime) == 2019) |>
    dplyr::arrange(ensemble)
  expect_equal(by_member$prediction, c(1e-10, 3e-10) * 365 * 86400)
})

test_that("duplicate monthly rows are an error", {
  monthly <- make_monthly("N2O_flux", function(i) i * 1e-10)
  expect_error(
    annualize_flux(dplyr::bind_rows(monthly, monthly[1, ]), flux_vars = "N2O_flux")
  )
})

test_that("a single complete flux year gives no delta, two years and pools do", {
  one_year <- make_monthly("N2O_flux", function(i) i * 1e-10, years = 2023)
  out_one <- annualize_flux(one_year, flux_vars = "N2O_flux")
  expect_equal(nrow(out_one), 1)
  expect_null(delta_start_date(out_one$datetime))

  two_years <- make_monthly("N2O_flux", function(i) i * 1e-10, years = 2022:2023)
  out_two <- annualize_flux(two_years, flux_vars = "N2O_flux")
  expect_equal(delta_start_date(out_two$datetime), as.Date("2022-01-01"))

  # pools keep their monthly rows, so one year still runs January to December
  pool <- make_monthly("TotSoilCarb", function(i) 5 + i / 100, years = 2023) |>
    dplyr::mutate(variable_type = "pool")
  out_pool <- annualize_flux(dplyr::bind_rows(pool, one_year), flux_vars = "N2O_flux")
  pool_rows <- dplyr::filter(out_pool, variable == "TotSoilCarb")
  expect_equal(delta_start_date(pool_rows$datetime), as.Date("2023-01-01"))
})

test_that("reporting units: pools to Mg/ha, annual fluxes to kg/ha/yr", {
  expect_equal(convert_to_reporting_units(1, "TotSoilCarb", flux_vars = "N2O_flux"), 10)
  expect_equal(convert_to_reporting_units(1, "N2O_flux", flux_vars = "N2O_flux"), 1e4)
  expect_equal(
    convert_to_reporting_units(c(1, 1), c("AGB", "N2O_flux"), flux_vars = "N2O_flux"),
    c(10, 1e4)
  )
})

test_that("PEcAn flux names include N2O_flux and CH4_flux but not pools", {
  skip_if_not_installed("PEcAn.utils")
  fv <- flux_variable_names()
  expect_true(all(c("N2O_flux", "CH4_flux") %in% fv))
  expect_false(any(c("TotSoilCarb", "AGB") %in% fv))
})
