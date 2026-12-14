# Creates the two example datasets of the package (this script is not part
# of the built package):
#
# - data/wisp_example_data.rda: one day, WISPstation012 (Lake Trasimeno,
#   Italy), 2024-09-14, 09:00-14:00 UTC;
# - data/wisp_example_multi_data.rda: three days, WISPstation012,
#   2024-09-11 to 2024-09-13, 09:00-14:00 UTC each day.
#
# Both contain the reflectance computed by Water Insight (nm_ columns) and the
# irradiance and radiances measured by the WISPstation (ed_, lu_, ld_
# columns), i.e. the output of the download functions with
# include_radiometry = TRUE.
#
# Run this script from the root folder of the package.
#
# Step 1 (needs a WISPcloud account, already done): download the data and
# save them as CSV files in data-raw/. The credentials are read from the
# .Renviron file (WISP_IREA_USERID and WISP_IREA_PSW). Set
# `download <- TRUE` to download the data again.
#
# Step 2 (no account needed): read the CSV files of data-raw/ and save them,
# with the column types and units of the download functions, in data/.

download <- FALSE

# Step 1: download --------------------------------------------------------------
if (download) {
  pkgload::load_all(".")
  userid <- Sys.getenv("WISP_IREA_USERID")
  pwd    <- Sys.getenv("WISP_IREA_PSW")

  wisp_get_reflectance_data(
    time_from          = "2024-09-14T09:00",
    time_to            = "2024-09-14T14:00",
    station            = "WISPstation012",
    userid             = userid,
    pwd                = pwd,
    include_radiometry = TRUE,
    save_csv           = TRUE,
    out_dir            = "data-raw"
  ) # -> data-raw/reflectance_data_20240914.csv

  wisp_get_reflectance_multi_data(
    time_from          = "2024-09-11T09:00",
    time_to            = "2024-09-13T14:00",
    station            = "WISPstation012",
    userid             = userid,
    pwd                = pwd,
    include_radiometry = TRUE,
    save_csv           = TRUE,
    out_dir            = "data-raw"
  ) # -> data-raw/reflectance_data_20240911_20240913.csv
}

# Step 2: CSV -> R data ---------------------------------------------------------

# reads a CSV file written by the download functions and gives back the same
# column types and units as their output
read_wisp_csv <- function(file) {
  raw <- utils::read.csv(file, check.names = FALSE, colClasses = "character")
  to_num <- function(x) as.numeric(ifelse(x %in% c("", "None", "NA"), NA, x))
  spectral_units <- c(nm = "1/sr", ed = "W/m2/nm", lu = "W/m2/nm/sr", ld = "W/m2/nm/sr")

  out <- tibble::as_tibble(raw) |>
    dplyr::mutate(
      measurement.date = lubridate::as_datetime(measurement.date),
      measurement.latitude = units::set_units(to_num(measurement.latitude), "degree"),
      measurement.longitude = units::set_units(to_num(measurement.longitude), "degree"),
      waterquality.tsm = units::set_units(to_num(waterquality.tsm), "g/m3"),
      waterquality.chla = units::set_units(to_num(waterquality.chla), "mg/m3"),
      waterquality.kd = units::set_units(to_num(waterquality.kd), "1/m"),
      waterquality.cpc = units::set_units(to_num(waterquality.cpc), "mg/m3")
    )
  for (prefix in names(spectral_units)) {
    cols <- grep(paste0("^", prefix, "_\\d+$"), names(out), value = TRUE)
    out[cols] <- lapply(out[cols], function(x) {
      units::set_units(to_num(x), spectral_units[[prefix]], mode = "standard")
    })
  }
  out
}

wisp_example_data <- read_wisp_csv("data-raw/reflectance_data_20240914.csv")
wisp_example_multi_data <- read_wisp_csv("data-raw/reflectance_data_20240911_20240913.csv")

save(wisp_example_data, file = "data/wisp_example_data.rda", compress = "xz")
save(wisp_example_multi_data, file = "data/wisp_example_multi_data.rda", compress = "xz")
