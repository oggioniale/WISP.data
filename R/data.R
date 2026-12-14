#' Example of WISPstation data for one day
#'
#' @description `r lifecycle::badge("stable")`
#' The 21 measurements of WISPstation012 (Lake Trasimeno, Italy) of
#' 14 September 2024, between 09:00 and 14:00 UTC (one every 15 minutes). It
#' is the output of [wisp_get_reflectance_data()] with
#' `include_radiometry = TRUE`: besides the reflectance computed by Water
#' Insight it contains the irradiance and radiances measured by the
#' WISPstation. It can be used to try the other functions of the package
#' without credentials or an internet connection. Some measurements are empty
#' or flagged by the instrument (as in the real data), so that the effect of
#' the Quality Control can be seen.
#'
#' @format A `tibble` with 21 rows and 2217 columns:
#' \describe{
#'   \item{measurement.id}{Identifier of the measurement (`character`).}
#'   \item{measurement.date}{Date and time of the measurement (UTC, `POSIXct`).}
#'   \item{instrument.name}{Name of the WISPstation.}
#'   \item{measurement.latitude, measurement.longitude}{Position of the
#'     WISPstation (degrees).}
#'   \item{level2.quality}{Quality flag of the instrument (`"okay"`,
#'     `"suspect"`, `"None"`, ...).}
#'   \item{ed.selected, lu.selected, ld.selected}{Sensors selected for the
#'     irradiance and the radiances.}
#'   \item{waterquality.tsm, waterquality.chla, waterquality.kd, waterquality.cpc}{Water
#'     quality parameters computed by the WISPstation: TSM (g/m3), Chla
#'     (mg/m3), Kd (1/m) and cpc (mg/m3).}
#'   \item{nm_350, ..., nm_900}{Remote sensing reflectance (Rrs, 1/sr)
#'     computed by Water Insight, from 350 to 900 nm, 1 nm step.}
#'   \item{ed_350, ..., ed_900}{Downwelling irradiance \eqn{E_s} (W/m2/nm).}
#'   \item{lu_350, ..., lu_900}{Upwelling radiance \eqn{L_u} (W/m2/nm/sr).}
#'   \item{ld_350, ..., ld_900}{Sky radiance \eqn{L_{sky}} (W/m2/nm/sr).}
#' }
#' @source Downloaded with [wisp_get_reflectance_data()] from the WISPcloud
#'   API of Water Insight B.V. (the WISPstation data service). The script is
#'   `data-raw/wisp_example_data.R` of the package source, with the data as CSV.
#' @seealso [wisp_example_multi_data] for several days.
#' @examples
#' wisp_example_data
#'
#' # Quality Control and Sky-glint Removal of the example data
#' qc <- wisp_qc_reflectance_data(wisp_example_data)
#' sr <- wisp_sr_reflectance_data(qc)
"wisp_example_data"

#' Example of WISPstation data for several days
#'
#' @description `r lifecycle::badge("stable")`
#' The 60 measurements of WISPstation012 (Lake Trasimeno, Italy) from
#' 11 to 13 September 2024, between 09:00 and 14:00 UTC each day (one every
#' 15 minutes). It is the output of [wisp_get_reflectance_multi_data()] with
#' `include_radiometry = TRUE` and has the same columns as
#' [wisp_example_data]. It can be used to try the functions on several days,
#' e.g. [wisp_trend_plot()]. Many measurements are empty (`level2.quality`
#' `"None"`), as in the real data: on 11 September only two spectra are
#' available and both are removed by the Quality Control.
#'
#' @format A `tibble` with 60 rows and 2217 columns, the same as
#'   [wisp_example_data].
#' @source Downloaded with [wisp_get_reflectance_multi_data()] from the
#'   WISPcloud API of Water Insight B.V. (the WISPstation data service). The
#'   script is `data-raw/wisp_example_data.R` of the package source, with the
#'   data as CSV.
#' @seealso [wisp_example_data] for one day.
#' @examples
#' wisp_example_multi_data
#'
#' # Quality Control and daily mean of the water quality parameters
#' qc <- wisp_qc_reflectance_data(wisp_example_multi_data)
#' wisp_trend_plot(qc, params = c("TSM", "Chla"), aggregate = "daily_mean")
"wisp_example_multi_data"
