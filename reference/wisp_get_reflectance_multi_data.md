# Get data of reflectance (level2) from WISPstation for multiple dates

**\[stable\]** This function acts as an iterative wrapper around
[`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md).
It is specifically designed to download extended time series that exceed
the limits of a single API request. The function automatically splits
the user-defined time interval into daily blocks, performs sequential
downloads, and aggregates all retrieved data into a single, coherent
tibble.

## Usage

``` r
wisp_get_reflectance_multi_data(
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

  A `character`. It is the version of the API data. Default is "1.0"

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

  A `logical`. If `TRUE`, the irradiance and the radiances of the
  WISPstation are downloaded too (columns `ed_`, `lu_` and `ld_`): see
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md).
  Default is `FALSE`.

## Value

A `tibble` with measurement id, measurement date, instrument name,
level2_quality, set of sensor (irradiance and radiances), water quality
values of TSM (Van Der Woerd & Pasterkamp, 2008), Chla (Gons et al.,
2005), Kd (Gons et al., 1998), and cpc (Simis, 2006) as provided by
instrument by default, all the reflectance values from 350 to 900 nm
and, if `include_radiometry = TRUE`, the irradiance and radiances.

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

Nicola Ghirardi, phD <nicola.ghirardi@cnr.it>

## Examples

``` r
if (FALSE) { # \dontrun{
# These examples use the public demo account of WISPcloud (userid "demo",
# password "demo"), which gives access to the data of WISPstation001 in
# July 2018. With your own account, replace "demo" with your credentials
# (or store them in the .Renviron file and read them with Sys.getenv()).
# To try the other functions without an internet connection, use the
# example dataset `wisp_example_data`.
userid <- "demo"
pwd    <- "demo"

# three days, from 09:00 to 14:00 UTC each day: the days without data are
# skipped (a message reports them)
reflect_data <- wisp_get_reflectance_multi_data(
  time_from = "2018-07-10T09:00",
  time_to   = "2018-07-12T14:00",
  station   = "WISPstation001",
  userid    = userid,
  pwd       = pwd,
  save_csv  = FALSE
)

# two stations (e.g. a WISPstation that changed its ID) in one request:
# the data are combined and `instrument.name` identifies the station
# (this example needs an account with access to these stations)
reflect_data <- wisp_get_reflectance_multi_data(
  time_from = "2024-04-08T09:00",
  time_to   = "2024-10-10T14:00",
  station   = c("WISPstation012", "WISPstation013"),
  userid    = "your_userid",
  pwd       = "your_password",
  save_csv  = FALSE
)
} # }
```
