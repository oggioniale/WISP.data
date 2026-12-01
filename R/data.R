#' Example of WISPstation reflectance data
#'
#' @description
#' A small dataset with the 23 spectral signatures acquired by WISPstation012
#' (Lake Trasimeno, Italy) on 14 September 2024, between 09:00 and 14:30 UTC
#' (one every 15 minutes). It has the same structure as the output of
#' [wisp_get_reflectance_data()], so it can be used to try the other functions
#' of the package without credentials or an internet connection. Some
#' spectral signatures are empty or flagged by the instrument (as in the real
#' data), so that the effect of the Quality Control can be seen.
#'
#' @format A `tibble` with 23 rows and 564 columns:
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
#'   \item{nm_350, ..., nm_900}{Remote sensing reflectance (Rrs, 1/sr) from 350
#'     to 900 nm, 1 nm step.}
#' }
#' @source Downloaded with [wisp_get_reflectance_data()] from the WISPcloud
#'   API of Water Insight B.V. (the WISPstation data service).
#' @examples
#' wisp_example_data
#'
#' # Quality Control and Sky-glint Removal of the example data
#' qc <- wisp_qc_reflectance_data(wisp_example_data)
#' sr <- wisp_sr_reflectance_data(qc)
"wisp_example_data"
