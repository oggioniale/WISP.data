# Creates data/wisp_example_data.rda, the example dataset used in the
# examples of the package (it is not part of the built package).
#
# The data are the 23 spectral signatures acquired by WISPstation012
# (Lake Trasimeno, Italy) on 2024-09-14 between 09:00 and 14:30 UTC, as
# returned by wisp_get_reflectance_data(). They are read from the CSV file
# used by the tests and get the same column types and units as the output of
# wisp_get_reflectance_data().
#
# Run this script from the root folder of the package.

raw <- utils::read.csv(
  "tests/testthat/reflectance_data_20240914.csv",
  check.names = FALSE,
  colClasses = "character"
)

to_num <- function(x) as.numeric(ifelse(x %in% c("", "None", "NA"), NA, x))

wisp_example_data <- tibble::as_tibble(raw) |>
  dplyr::mutate(
    measurement.date = lubridate::as_datetime(measurement.date),
    measurement.latitude = units::set_units(to_num(measurement.latitude), "degree"),
    measurement.longitude = units::set_units(to_num(measurement.longitude), "degree"),
    waterquality.tsm = units::set_units(to_num(waterquality.tsm), "g/m3"),
    waterquality.chla = units::set_units(to_num(waterquality.chla), "mg/m3"),
    waterquality.kd = units::set_units(to_num(waterquality.kd), "1/m"),
    waterquality.cpc = units::set_units(to_num(waterquality.cpc), "mg/m3"),
    dplyr::across(dplyr::starts_with("nm_"), ~ units::set_units(to_num(.x), "1/sr"))
  )

save(wisp_example_data, file = "data/wisp_example_data.rda", compress = "xz")
