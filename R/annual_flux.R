# Calendar-year flux totals and reporting units for downscaled outputs.
#
# 030 writes monthly means of SIPNET's instantaneous rates. For a flux
# (kg m-2 s-1) the monthly mean times the seconds in that month is the
# month's total, and the year's total is the sum over its twelve months.
# Downscaling trains on those annual totals rather than on one month's rate
# scaled up to a year (ccmmf/organization#285).
#
# Units stay in native element mass: N2O_flux is N2O-N (kg N) and CH4_flux
# is CH4-C (kg C), as in PEcAn's standard_vars. Converting to gas mass
# (x 44/28 for N2O, x 16/12 for CH4) is left to the reporting step.

#' Variable names PEcAn classes as fluxes
#'
#' @return character vector of variable names from PEcAn.utils::standard_vars
#'   whose Category mentions "flux".
flux_variable_names <- function() {
  std_vars <- PEcAn.utils::standard_vars
  std_vars$Variable.Name[grepl("flux", tolower(std_vars$Category))]
}

#' Integrate monthly mean flux rates into calendar-year totals
#'
#' Rows whose `variable` is a flux are replaced by one row per calendar year,
#' with `prediction` in kg m-2 yr-1 and `datetime` set to 1 January of that
#' year. Other rows (pools) are returned unchanged. A year needs all twelve
#' months to be summed; incomplete years are dropped with a warning that gives
#' the count. A month whose mean is NA makes that year's total NA, so a gap is
#' not read as zero. Small values are summed as they are, with no rounding or
#' floor.
#'
#' @param ensemble_data data frame in the 030 layout: `datetime` (first of the
#'   month, Date or POSIXct), `variable`, `prediction` (monthly mean rate), and
#'   any identifying columns (site, ensemble, scenario, pft, ...).
#' @param flux_vars character vector of flux variable names.
#' @return `ensemble_data` with flux rows replaced by annual totals. Column
#'   order and the class of `datetime` are kept.
annualize_flux <- function(ensemble_data, flux_vars = flux_variable_names()) {
  is_flux <- ensemble_data$variable %in% flux_vars
  if (!any(is_flux)) {
    return(ensemble_data)
  }

  pools <- ensemble_data[!is_flux, , drop = FALSE]
  fluxes <- ensemble_data[is_flux, , drop = FALSE]

  id_cols <- setdiff(names(ensemble_data), c("datetime", "prediction"))
  seconds_per_day <- 86400

  monthly <- fluxes |>
    dplyr::mutate(
      .year = lubridate::year(.data$datetime),
      .month = lubridate::month(.data$datetime),
      .month_total = .data$prediction *
        lubridate::days_in_month(.data$datetime) * seconds_per_day
    )

  dup <- monthly |>
    dplyr::count(dplyr::across(dplyr::all_of(c(id_cols, ".year", ".month")))) |>
    dplyr::filter(.data$n > 1)
  if (nrow(dup) > 0) {
    PEcAn.logger::logger.severe(
      "annualize_flux: ", nrow(dup), " site/member/month groups have more ",
      "than one monthly row; expected one monthly mean per month."
    )
  }

  annual <- monthly |>
    dplyr::summarise(
      datetime = lubridate::floor_date(min(.data$datetime), unit = "year"),
      n_months = dplyr::n(),
      prediction = sum(.data$.month_total),
      .by = dplyr::all_of(c(id_cols, ".year"))
    )

  incomplete <- annual$n_months < 12
  if (any(incomplete)) {
    PEcAn.logger::logger.warn(
      "annualize_flux: dropped ", sum(incomplete), " of ", nrow(annual),
      " flux site-years with fewer than 12 months (years: ",
      paste(sort(unique(annual$.year[incomplete])), collapse = ", "), ")."
    )
  }

  annual <- annual[!incomplete, , drop = FALSE] |>
    dplyr::select(dplyr::all_of(names(ensemble_data)))

  dplyr::bind_rows(pools, annual)
}

#' Start date for a delta (end minus start) over one training slice
#'
#' A delta needs two different dates. Flux rows from `annualize_flux()` are
#' dated 1 January, so a slice with one complete year has a single date, and
#' fitting it at "start" and "end" would only measure the difference between
#' two random forests trained on the same rows.
#'
#' @param datetime dates (Date or POSIXct) of the slice's rows.
#' @return the first date as a Date, or NULL when all rows share one date.
delta_start_date <- function(datetime) {
  dates <- as.Date(datetime)
  start <- min(dates)
  if (start == max(dates)) NULL else start
}

#' Convert downscaled predictions from model units to reporting units
#'
#' Pools: kg C m-2 to Mg C ha-1. Fluxes, which `annualize_flux()` has already
#' turned into calendar-year totals: kg m-2 yr-1 to kg ha-1 yr-1, still in
#' native element mass (kg N2O-N or kg CH4-C).
#'
#' @param prediction numeric vector in model units.
#' @param model_output variable name, length one or the length of `prediction`.
#' @param flux_vars character vector of flux variable names.
#' @return numeric vector in reporting units.
convert_to_reporting_units <- function(prediction, model_output,
                                       flux_vars = flux_variable_names()) {
  m2_per_ha <- 1e4
  kg_m2_to_mg_ha <- 10 # 1 kg m-2 = 10 Mg ha-1
  is_flux <- rep_len(model_output %in% flux_vars, length(prediction))
  ifelse(is_flux, prediction * m2_per_ha, prediction * kg_m2_to_mg_ha)
}
