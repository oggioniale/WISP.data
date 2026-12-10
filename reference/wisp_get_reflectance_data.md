# Get data of reflectance (level2) from WISPstation for a specific date

**\[stable\]** This function represents the main entry point for data
acquisition within the WISP.data package. It connects to the official
Water Insight APIs to download spectral reflectance measurements for a
user-defined time interval. The function handles authentication queries
the remote server and returns the retrieved data in a structured tibble
format. In addition to hyperspectral reflectance data (350-900 nm), the
function also retrieves the water quality parameters natively computed
by the WISPstation, including: TSM (Van Der Woerd & Pasterkamp, 2008),
Chla (Gons et al., 2005), Kd (Gons et al., 1998), and cpc (Simis, 2006).

## Usage

``` r
wisp_get_reflectance_data(
  version = "1.0",
  time_from,
  time_to,
  station,
  userid,
  pwd,
  save_csv = FALSE,
  out_dir = NULL,
  include_radiometry = FALSE
)
```

## Arguments

- version:

  A `character`. It is the version of the API data. Default is "1.0".

- time_from:

  A `character`. It is the date and time (UTC) from which the data is
  requested, in the format `"YYYY-MM-DDTHH:MM"`.

- time_to:

  A `character`. It is the date and time (UTC) to which the data is
  requested, in the format `"YYYY-MM-DDTHH:MM"`.

- station:

  A `character` vector with the name of the station, e.g.
  `"WISPstation012"`. Several stations can be requested at once, e.g.
  `c("WISPstation012", "WISPstation013")` when the ID of a WISPstation
  changed over time: the data of all the stations are combined in a
  single result (the column `instrument.name` identifies the station).

- userid:

  A `character`. It is the userid to access to the data service.

- pwd:

  A `character`. It is the password to access to the data service.

- save_csv:

  A `logical`. If `TRUE`, the function saves the reflectance data in a
  CSV file named `<prefix>_YYYYMMDD.csv` (or
  `<prefix>_YYYYMMDD_YYYYMMDD.csv` when the data cover more than one
  day). No file is written if there are no data.

- out_dir:

  A `character`. The directory where the CSV file will be saved. Default
  is `NULL`, which saves to a temporary directory
  ([`tempdir()`](https://rdrr.io/r/base/tempfile.html)) if
  `save_csv = TRUE`.

- include_radiometry:

  A `logical`. If `TRUE`, the function also downloads the radiometric
  measurements of the WISPstation used by Water Insight to compute the
  reflectance: the downwelling irradiance (\\E_s\\, columns `ed_350` ...
  `ed_900`, W/m2/nm), the upwelling radiance (\\L_u\\, columns `lu_350`
  ... `lu_900`, W/m2/nm/sr) and the sky radiance (\\L\_{sky}\\, columns
  `ld_350` ... `ld_900`, W/m2/nm/sr). They are given for information
  only: the reflectance (`nm_` columns) is always the one computed by
  Water Insight, and the other functions of the package use only the
  reflectance. Default is `FALSE` (only the reflectance is downloaded).

## Value

A `tibble` with measurement id, measurement date, instrument name,
level2_quality, set of sensor (irradiance and radiances), water quality
values of TSM, Chla, Kd, and cpc as provided by instrument by default,
all the reflectance values from 350 to 900 nm (columns `nm_350` ...
`nm_900`) and, if `include_radiometry = TRUE`, the irradiance and
radiances (columns `ed_`, `lu_` and `ld_`).

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

Nicola Ghirardi, phD <nicola.ghirardi@cnr.it>

## Examples

``` r
if (FALSE) { # \dontrun{
# These examples use the public demo account of WISPcloud (userid "demo",
# password "demo"), which gives access to the data of WISPstation001 on
# 11 July 2018. With your own account, replace "demo" with your
# credentials (or store them in the .Renviron file and read them with
# Sys.getenv()). To try the other functions without an internet
# connection, use the example dataset `wisp_example_data`.
userid <- "demo"
pwd    <- "demo"

# with data (20 spectral signatures)
reflect_data <- wisp_get_reflectance_data(
  time_from = "2018-07-11T09:00",
  time_to   = "2018-07-11T14:00",
  station   = "WISPstation001",
  userid    = userid,
  pwd       = pwd,
  save_csv  = FALSE
)

# no data for the station selected: the message suggests the stations
# with data on the same date (here WISPstation001)
reflect_data <- wisp_get_reflectance_data(
  time_from = "2018-07-11T09:00",
  time_to   = "2018-07-11T14:00",
  station   = "WISPstation003",
  userid    = userid,
  pwd       = pwd,
  save_csv  = FALSE
)

# no data on this date (NULL is returned)
reflect_data <- wisp_get_reflectance_data(
  time_from = "2024-08-01T09:00",
  time_to   = "2024-08-01T14:00",
  station   = "WISPstation012",
  userid    = userid,
  pwd       = pwd,
  save_csv  = FALSE
)

# The two dates are not consistent: use wisp_get_reflectance_multi_data()
reflect_data <- wisp_get_reflectance_data(
  time_from = "2018-07-11T09:00",
  time_to   = "2018-07-12T14:00",
  station   = "WISPstation001",
  userid    = userid,
  pwd       = pwd,
  save_csv  = FALSE
)

# reflectance together with the irradiance and radiances of the WISPstation
reflect_data <- wisp_get_reflectance_data(
  time_from          = "2018-07-11T09:00",
  time_to            = "2018-07-11T14:00",
  station            = "WISPstation001",
  userid             = userid,
  pwd                = pwd,
  include_radiometry = TRUE
)
} # }
```
