# Read SIPNET ensemble output for every management scenario, glue the
# scenarios together, and write a long-format CSV (time, site, ensemble,
# variable) that follows the Ecological Forecasting Initiative (EFI)
# standard.
#
# Helpers in R/efi_long_to_arrays.R turn this CSV into:
#   1. a 4-D array (time, site, ensemble, variable)
#   2. a NetCDF file (time, site, ensemble, variable)
#
# TODO: write out EML metadata so we are fully EFI compliant

library(optparse)
args <- parse_args(OptionParser(option_list = list(
  make_option("--run_dir", type = "character",
    help = "Path to the run directory (required)"),
  make_option("--mode", type = "character", default = "production",
    help = "Run mode: production, dev, demo [default: %default]"),
  make_option("--outputs_to_extract", type = "character",
    default = "TotSoilCarb,AGB,N2O_flux,CH4_flux",
    help = "Comma-separated variables to extract [default: %default]"),
  make_option("--management_scenarios", type = "character",
    default = "baseline,compost,reduced_till,zero_till,reduced_irrig_drip,stacked",
    help = "Comma-separated management scenarios [default: %default]"),
  make_option("--n_cores", type = "integer", default = NULL,
    help = "Number of parallel workers (default: availableCores()-1)"),
  make_option("--output_prefix", type = "character", default = "output_",
    help = "Prefix on each scenario's output directory [default: %default]"),
  make_option("--exclude_sites", type = "character", default = "",
    help = paste("Comma-separated site_ids to drop before extraction, for runs known",
                 "to be unusable. Sites not listed here must be complete [default: none]")),
  make_option("--model_outdir", type = "character",
    help = "Path to PEcAn/SIPNET ensemble output directory (required)"),
  make_option("--ensemble_output_csv", type = "character",
    help = "Output path for the extracted ensemble output CSV (required)")
)))
if (is.null(args$run_dir)) PEcAn.logger::logger.severe("--run_dir is required")
if (!args$mode %in% c("production", "dev", "demo")) PEcAn.logger::logger.severe("--mode must be one of: production, dev, demo")

run_dir              <- args$run_dir
pecan_outdir         <- args$model_outdir
PRODUCTION           <- args$mode == "production"
DEMO                 <- args$mode == "demo"
outputs_to_extract   <- strsplit(args$outputs_to_extract, ",")[[1]]
management_scenarios <- strsplit(args$management_scenarios, ",")[[1]]
exclude_sites <- if (nzchar(args$exclude_sites)) {
    trimws(strsplit(args$exclude_sites, ",")[[1]])
} else {
    character(0)
}

no_cores <- if (!is.null(args$n_cores)) args$n_cores else max(future::availableCores() - 1, 1)
future::plan(future::multicore, workers = no_cores)
options(tibble.width = Inf, readr.show_col_types = FALSE)
PEcAn.logger::logger.info("***Starting SIPNET output extraction***")

source(file.path(here::here(), "R", "standardize_cadwr_crops.R"))

# site.pft is the run's vegetation PFT; collapsed to the downscaling pair below.
# id is read as character to match the ids parsed out of the run directory names:
# parcel ids would otherwise be guessed numeric, hash ids character.
site_info <- readr::read_csv(
    file.path(pecan_outdir, "site_info.csv"),
    col_types = readr::cols(id = readr::col_character())
)

variables <- outputs_to_extract

# Tag variables as pool (state) or flux (rate) from PEcAn's standard_vars
# table. Done once up front so every scenario reuses the same lookup.
std_vars <- PEcAn.utils::standard_vars

pool_vars <- std_vars |>
    dplyr::filter(stringr::str_detect(tolower(Category), "pool")) |>
    dplyr::pull(Variable.Name)

flux_vars <- std_vars |>
    dplyr::filter(stringr::str_detect(tolower(Category), "flux")) |>
    dplyr::pull(Variable.Name)

all_scenario_results <- list()

for (scenario in management_scenarios) {
    PEcAn.logger::logger.info("Processing scenario: ", scenario)

    scenario_outdir <- file.path(pecan_outdir, paste0(args$output_prefix, scenario))
    scenario_model_outdir <- file.path(scenario_outdir, "out")

    # Pull the run window straight from the scenario's CONFIGS file
    settings <- PEcAn.settings::read.settings(
        file.path(scenario_outdir, "pecan.CONFIGS.xml")
    )
    first_run <- settings$run[[1]]
    start_year <- lubridate::year(first_run$start.date)
    end_year <- lubridate::year(first_run$end.date)

    # runs.txt holds the full <prefix>-<ens>-<site_id> directory list
    # (e.g. ENS-00001-8773c58306e8d9a0)
    runs_file <- file.path(scenario_outdir, "run", "runs.txt")
    ens_dirs <- tibble::tibble(
        dir = readr::read_lines(runs_file)
    ) |>
        tidyr::separate(
            col = "dir",
            into = c("prefix", "ens", "site_id"),
            sep = "-",
            remove = FALSE
        ) |>
        dplyr::select(-prefix)

    # Drop declared sites before the completeness checks below, so an excluded
    # run cannot trip them and an undeclared one still does.
    if (length(exclude_sites) > 0) {
        absent <- setdiff(exclude_sites, ens_dirs$site_id)
        if (length(absent) > 0) {
            PEcAn.logger::logger.severe(
                "--exclude_sites lists site_ids not in ", scenario, ": ",
                paste(absent, collapse = ", ")
            )
        }
        ens_dirs <- ens_dirs |> dplyr::filter(!site_id %in% exclude_sites)
        PEcAn.logger::logger.warn(
            "Excluded ", length(exclude_sites), " sites from ", scenario, ": ",
            paste(exclude_sites, collapse = ", ")
        )
    }

    ensemble_size <- dplyr::n_distinct(ens_dirs$ens)

    # Attach lat/lon to each site_id
    site_meta <- ens_dirs |>
        dplyr::distinct(site_id) |>
        dplyr::left_join(
            site_info |> dplyr::select(id, lat, lon, site.pft),
            by = c("site_id" = "id")
        ) |>
        dplyr::mutate(pft = collapse_veg_pft(site.pft)) |>
        dplyr::select(-site.pft)

    site_ids <- unique(site_meta$site_id)
    ens_ids <- 1:ensemble_size

    if (!PRODUCTION && !DEMO) {
        # Dev mode: trim to a small slice so iterations stay quick
        site_ids <- site_ids[1:10]
        ens_ids <- ens_ids[1:10]
        start_year <- end_year - 1
    }
    if (DEMO) {
        # Demo: one ensemble member, all sites, single year
        ens_ids    <- 1L
        start_year <- end_year
    }

    ens_dirs_subset <- ens_dirs |>
        dplyr::filter(
            site_id %in% site_ids,
            as.numeric(ens) %in% ens_ids
        ) |>
        dplyr::mutate(dir = file.path(scenario_model_outdir, dir))

    # Catch half-finished runs: only flag dirs we actually plan to read
    actual_ens_dirs <- dir(scenario_model_outdir)
    missing <- setdiff(basename(ens_dirs_subset$dir), actual_ens_dirs)
    if (length(missing) > 0) {
        PEcAn.logger::logger.severe(
            "Missing ensemble directories in ", scenario_model_outdir, ": ",
            paste(head(missing, 10), collapse = ", "),
            if (length(missing) > 10) " ..." else ""
        )
    }

    # A run whose restart chain broke leaves its directory behind with no
    # output, so the check above passes. Require the years we are about to read.
    expected_years <- as.character(start_year:end_year)
    empty <- ens_dirs_subset$dir[
        !vapply(
            ens_dirs_subset$dir,
            function(d) all(file.exists(file.path(d, paste0(expected_years, ".nc")))),
            logical(1)
        )
    ]
    if (length(empty) > 0) {
        PEcAn.logger::logger.severe(
            length(empty), " of ", nrow(ens_dirs_subset),
            " ensemble directories are missing output for ",
            start_year, "-", end_year, ": ",
            paste(head(basename(empty), 10), collapse = ", "),
            if (length(empty) > 10) " ..." else ""
        )
    }

    # PEcAn.utils::read.output prints one log line per file. Mute the
    # logger for the duration of the read, then restore it.
    logger_level <- PEcAn.logger::logger.setLevel("OFF")
    ens_results_raw <- furrr::future_pmap_dfr(
        ens_dirs_subset,
        function(dir, ens, site_id) {
            PEcAn.utils::read.output(
                runid = paste(ens, site_id, sep = "-"),
                outdir = dir,
                start.year = start_year,
                end.year = end_year,
                variables = variables,
                dataframe = TRUE,
                verbose = FALSE
            ) |>
                dplyr::mutate(
                    site_id = .env$site_id,
                    parameter = as.numeric(.env$ens)
                ) |>
                dplyr::rename(time = posix)
        },
        .options = furrr::furrr_options(seed = TRUE)
    )
    PEcAn.logger::logger.setLevel(logger_level)

    ens_results <- ens_results_raw |>
        dplyr::arrange(parameter, site_id, year) |>
        tidyr::pivot_longer(
            cols = tidyr::all_of(variables),
            names_to = "variable",
            values_to = "prediction"
        ) |>
        dplyr::rename(datetime = time) |>
        dplyr::left_join(site_meta, by = "site_id") |>
        dplyr::mutate(scenario = .env$scenario)
    rm(ens_results_raw)

    # Roll up to monthly inside the loop; holding raw sub-monthly data
    # for every scenario blows the memory budget.
    n_raw <- nrow(ens_results)
    ens_results <- ens_results |>
        dplyr::mutate(
            datetime = lubridate::floor_date(datetime, unit = "month"),
            variable_type = dplyr::case_when(
                variable %in% pool_vars ~ "pool",
                variable %in% flux_vars ~ "flux",
                TRUE ~ "unknown"
            )
        ) |>
        dplyr::summarise(
            prediction = mean(prediction, na.rm = TRUE),
            .by = c("scenario", "datetime", "site_id", "lat", "lon", "pft",
                    "parameter", "variable", "variable_type")
        ) |>
        dplyr::select(scenario, datetime, site_id, lat, lon, pft,
                      parameter, variable, variable_type, prediction)

    all_scenario_results[[scenario]] <- ens_results
    PEcAn.logger::logger.info(
        "Scenario '", scenario, "' done: ",
        n_raw, " raw rows -> ", nrow(ens_results), " monthly rows"
    )
}

ens_results <- dplyr::bind_rows(all_scenario_results)
rm(all_scenario_results)

# Note: monthly means of instantaneous flux rates (kg m-2 s-1) are valid
# mean rates. 040 sums them into calendar-year totals (annualize_flux in
# R/annual_flux.R) and converts those to kg ha-1 yr-1.
if (any(ens_results$variable_type == "flux")) {
    PEcAn.logger::logger.info(
        "Flux variables present; downstream scripts handle the ",
        "rate -> reporting-unit conversion."
    )
}

ensemble_output_csv <- args$ensemble_output_csv
readr::write_csv(ens_results, ensemble_output_csv)
PEcAn.logger::logger.info(
    "Extraction complete. ",
    length(management_scenarios), " scenarios, ",
    nrow(ens_results), " total rows. ",
    "Saved to ", ensemble_output_csv
)
