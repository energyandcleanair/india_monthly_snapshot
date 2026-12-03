log_threshold(DEBUG)

#' Build the snapshot of one month (YYYY-MM) or half-year (YYYY-Hn).
#' H2 focus period covers the full calendar year.
#'
#' @param focus_period defaults to last month
#' @param output_dir the edition is written to <output_dir>/<focus_period>
#' @param update_latest point <output_dir>/latest.json at this edition; by default only
#'   for the scheduled run (no focus_period), so rerunning a past month leaves it alone
#' @export
build_snapshot <- function(
  focus_period = NULL,
  output_dir = "data",
  update_latest = is.null(focus_period)
) {
  force(update_latest)
  log_info("Installing fonts")
  sysfonts::font_add_google("Source Sans 3", "source_sans_3")
  showtext::showtext_auto()

  log_info("Initialising arguments")
  focus_period <- local({
    if (!is.null(focus_period)) {
      log_info("Using focus_period from argument")
      if (!grepl("^\\d{4}-\\d{2}$", focus_period) & (!grepl("^\\d{4}-H(1|2)$", focus_period))) {
        stop("focus_period must be in YYYY-MM or YYYY-Hn format")
      }
      return(focus_period)
    } else {
      log_info("Using focus_period from today")
      today <- lubridate::today()
      start_of_this_month <- lubridate::floor_date(today, "month")
      start_of_last_month <- lubridate::floor_date(
        start_of_this_month - lubridate::days(1),
        "month"
      )

      return(start_of_last_month %>% format("%Y-%m"))
    }
  })

  focus_period_mode <- if (focus_period %>% grepl("^\\d{4}-H(1|2)$", .)) {
    "half_year"
  } else {
    "month"
  }

  log_info("Focus period is {focus_period}")

  init_dirs(
    output_dir = output_dir,
    subdir = focus_period
  )

  if (focus_period_mode == "half_year") {
    focus_half_year <- focus_period %>%
      gsub("^\\d{4}-H(1|2)$", "\\1", .) %>%
      as.integer()

    focus_year <- focus_period %>%
      gsub("^(\\d{4})-H(1|2)$", "\\1", .) %>%
      as.integer()

    if (focus_half_year == 2) {
      focus_period_start <- lubridate::ymd(paste0(focus_year, "-01-01"))
      focus_period_end <- lubridate::ymd(paste0(focus_year, "-12-31"))
    } else {
      focus_period_start <- lubridate::ymd(paste0(focus_year, "-01-01"))
      focus_period_end <- lubridate::ymd(paste0(focus_year, "-06-30"))
    }
  } else {
    focus_period_start <- lubridate::ymd(paste0(focus_period, "-01"))
    focus_period_end <- lubridate::ceiling_date(focus_period_start, "month") - lubridate::days(1)
  }

  focus_year <- lubridate::year(focus_period_start)

  # only for stations comparison
  station_comparison_month <- lubridate::floor_date(focus_period_start - lubridate::day(1), "month")
  log_debug(
    paste(
      "Arguments initialised: ",
      "focus_period_start = {focus_period_start},",
      "focus_period_end = {focus_period_end},",
      "station_comparison_month = {station_comparison_month}"
    )
  )

  # Get the data
  log_info("Fetching data")
  log_debug("Fetching cities")
  cities <- fetch_cities_for_india() %>% select(id, longitude, latitude)

  log_debug("Fetching measurements data")
  city_measurements_raw <- fetch_city_measurements_for_india(
    start_date = focus_period_start,
    end_date = focus_period_end
  )

  log_debug("Fetching station measurements data")
  station_measurements <- fetch_station_measurements_for_india(
    start_date = focus_period_start,
    end_date = focus_period_end
  ) %>%
    select(
      date,
      process_id,
      location_id,
      value,
      unit,
      city_id,
      city_name,
      gadm1_id,
      gadm1_name
    )

  log_debug("Fetching location presets data")
  location_presets <- fetch_location_presets_for_india() %>%
    select(
      name,
      location_id
    )

  log_debug("Fetching overshooting dates")
  overshooting_data <- fetch_overshooting_for_india(
    start_date = paste0(focus_year, "-01-01"),
    cities = cities$id
  )

  write.csv(
    overshooting_data,
    file.path(get_dir("output"), "overshooting.csv"),
    row.names = FALSE
  )

  write.csv(
    bind_rows(
      snapshot_input("City PM2.5 (CPCB)", city_measurements_raw$date),
      snapshot_input("Station PM2.5 (CPCB)", station_measurements$date),
      snapshot_input("Days above annual standards", overshooting_data$date)
    ),
    file.path(get_dir("month"), "data_summary.csv"),
    row.names = FALSE
  )

  # Check the data
  log_info("Checking data")
  days_in_analysis <- as.integer(focus_period_end - focus_period_start + 1)
  day_threshold <- day_threshold_percent * days_in_analysis

  station_statuses <- local({
    clean_stations <- function(stations) {
      # remove possessive 's from infos, avoid JSON parsing error
      stations$infos <- gsub("(?<=[a-z])'s", "s", stations$infos, perl = TRUE)

      stations %>%
        unnest_json_columns("infos") %>%
        select(id, name, city_id, city_name, latest_data, status)
    }

    log_debug("Fetching current stations data")
    stations <- fetch_current_stations_for_india() %>%
      clean_stations()

    log_debug("Fetching previous stations data")
    stations_previous <- fetch_previous_stations_for_india(
      year_month = format(station_comparison_month, "%Y-%m")
    ) %>%
      clean_stations()

    log_debug("Calculating station statuses")
    station_status <- get_statuses_of_stations(
      old_stations = stations_previous,
      new_stations = stations,
      history = station_measurements,
      days_in_analysis = days_in_analysis
    )

    if (nrow(stations) != nrow(station_status)) {
      stop(
        glue(
          "Mismatch in number of stations: {nrow(stations)} != {nrow(station_status)}"
        )
      )
    }

    log_debug("Fetching station measurements of the previous period")
    previous_period_start <- seq(
      focus_period_start,
      by = if (focus_period_mode == "half_year" && focus_half_year == 2) {
        "-12 months"
      } else if (focus_period_mode == "half_year") {
        "-6 months"
      } else {
        "-1 month"
      },
      length.out = 2
    )[2]
    previous_period_end <- focus_period_start - lubridate::days(1)
    previous_station_measurements <- fetch_station_measurements_for_india(
      start_date = previous_period_start,
      end_date = previous_period_end,
      cache_name = "measurements_stations_previous.csv"
    )

    get_coverage_changes(
      statuses = station_status,
      previous_station_ids = stations_previous$id,
      previous_history = previous_station_measurements,
      previous_days = as.integer(previous_period_end - previous_period_start + 1)
    )
  })

  # You can add warnings to the warnings tibble to be written to the CSV at the end
  warnings <- Warnings$new()


  check_data(
    warnings = warnings,
    city_measurements = city_measurements_raw,
    station_measurements = station_measurements,
    location_presets = location_presets,
    day_threshold = day_threshold
  )

  valid_cities <- city_measurements_raw %>%
    group_by(city_id) %>%
    summarise(days_with_data = n_distinct(date)) %>%
    filter(days_with_data >= day_threshold) %>%
    pull(city_id)

  city_measurements <- city_measurements_raw %>%
    filter(city_id %in% valid_cities)

  city_measurements_previous_years <- lapply((focus_year - 8):(focus_year - 1), function(year) {
    log_info(paste("Fetching data for year", year))
    city_measurements_previous_year_raw <- fetch_city_measurements_for_india(
      start_date = focus_period_start %>%
        lubridate::`year<-`(year),
      end_date = focus_period_end %>%
        lubridate::`year<-`(year) %>%
        lubridate::`day<-`(lubridate::days_in_month(.))
    )

    valid_cities_previous_year <- city_measurements_previous_year_raw %>%
      group_by(city_id) %>%
      summarise(days_with_data = n_distinct(date)) %>%
      filter(days_with_data >= day_threshold) %>%
      pull(city_id)

    city_measurements_previous_year_raw %>%
      filter(city_id %in% valid_cities_previous_year)
  }) %>%
    bind_rows()

  # Generate the charts and CSVs
  log_info("Generating charts and CSVs")

  summarise_station_and_city_statuses(
    station_statuses = station_statuses,
    location_presets = location_presets,
    warnings = warnings
  ) %>%
    writeLines(file.path(get_dir("output"), "statuses_summary.md"))

  write.csv(
    station_statuses,
    file.path(get_dir("output"), "statuses.csv"),
    row.names = FALSE
  )

  chart_date_subtitle <- if (focus_period_mode == "half_year") {
    paste0(
      format(focus_period_start, "%B"),
      " to ",
      format(focus_period_end, "%B %Y")
    )
  } else {
    paste0(
      format(focus_period_start, "%B %Y")
    )
  }

  analysis(
    cities = cities,
    city_measurements = city_measurements,
    city_measurements_previous_years = city_measurements_previous_years,
    station_measurements = station_measurements,
    location_presets = location_presets,
    chart_date_subtitle = chart_date_subtitle,
    focus_year = focus_year,
    focus_period_mode = focus_period_mode,
    focus_period_start = focus_period_start,
    days_in_analysis = days_in_analysis,
    warnings = warnings
  )

  # Write the warnings to a CSV
  log_info("Writing warnings to CSV")
  write.csv(
    warnings$get_warnings(),
    file.path(get_dir("output"), "warnings.csv"),
    row.names = FALSE
  )

  build_snapshot_site(
    output_dir = output_dir,
    period = focus_period,
    update_latest = update_latest
  )

  log_info("Create a zip of the output directory")
  # Create a zip file of the output directory
  zip_file <- file.path(get_dir("month"), "results.zip")
  if (file.exists(zip_file)) {
    file.remove(zip_file)
  }
  zip::zipr(
    zip_file,
    files = get_dir("month"),
    recurse = TRUE
  )
  log_info("Zip file created at {zip_file}")

}
