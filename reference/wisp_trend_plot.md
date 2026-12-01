# Create a temporal trend plot of one or more parameters

**\[stable\]** This function generates interactive temporal plots for
one or more parameters. It is designed to handle both high-frequency
measurements within a single day and long-term time series spanning
multiple months. The function can aggregate data (daily mean or median)
and allows comparison of multiple parameters in the same plot if they
share the same unit of measurement.

## Usage

``` r
wisp_trend_plot(
  data,
  params = c("TSM", "Chla"),
  datetime_col = "measurement.date",
  instrument_col = "instrument.name",
  aggregate = c("none", "daily_mean", "daily_median"),
  merge_plot = FALSE,
  na.rm = TRUE,
  colors = NULL,
  title = NULL,
  return_long_df = FALSE
)
```

## Arguments

- data:

  A `tibble` containing water quality parameters and spectral
  signatures.

- params:

  A character vector specifying which parameters to plot. Default is
  `c("TSM", "Chla")`.

- datetime_col:

  A `character`. Name of the column with datetime values. Default is
  `"measurement.date"`.

- instrument_col:

  A `character`. Name of the column with instrument identifiers. Default
  is `"instrument.name"`.

- aggregate:

  A `character` specifying whether to aggregate data. Options are:

  - `"none"`: Plots all available values (requires data for only one
    day).

  - `"daily_mean"`: Calculates and plots the daily average, including a
    ribbon for the Standard Deviation (SD) (requires data for multiple
    days).

  - `"daily_median"`: Calculates and plots the daily median (requires
    data for multiple days).

  Default is `"none"`.

- merge_plot:

  A `logical`. If `TRUE`, parameters that share the same unit of
  measurement will be merged into a single plot. The function will throw
  an error if no common units are found among the requested `params`.
  Default is `FALSE`.

- na.rm:

  A `logical`. If `TRUE`, NA values are ignored during aggregation.
  Default is `TRUE`.

- colors:

  A `character` vector of colors for each parameter. Default uses
  `viridis` palette.

- title:

  A `character`. Optional title for the plot. Default is `NULL`.

- return_long_df:

  A `logical`. If `TRUE`, the function returns the long format dataframe
  used for plotting instead of the `plotly` object. Default is `FALSE`.

## Value

An interactive `plotly` object showing the temporal trend of the
selected parameters, with optional ribbons for standard deviation. If
`return_long_df = TRUE`, returns a `tibble` in long format.

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

Nicola Ghirardi, phD <nicola.ghirardi@cnr.it>

## Examples

``` r
# Example data (one day) after QC and SR
reflect_data_sr <- wisp_sr_reflectance_data(
  wisp_qc_reflectance_data(wisp_example_data)
)
#> 
#> ----
#> 19 spectral signatures were removed during QC:
#> - 8 spectral signatures were removed thanks to QA
#> - 1 spectral signatures were removed thanks to QC4
#> - 10 spectral signatures were removed thanks to QC6
#> 
#> The spectral signature of 2024-09-14 09:00:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 09:15:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 09:30:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 09:45:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 10:00:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 10:15:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 10:30:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 10:45:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 11:00:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 11:15:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 11:30:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 11:45:05 has been removed thanks to: QC4
#> The spectral signature of 2024-09-14 12:45:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 13:00:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 13:30:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 13:45:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 14:00:05 has been removed thanks to: QC6
#> The spectral signature of 2024-09-14 14:30:05 has been removed thanks to: QA
#> The spectral signature of 2024-09-14 14:45:05 has been removed thanks to: QC6
#> 
#> QC4 remove spectral signatures with outliers in the Blue domain
#> QC6 remove 'invalid' and 'None' spectral signatures according to level2.quality
#> QA remove spectral signatures with low quality based on Wei et al. (2016)
#> ----

# Standard plot with facets for each parameter
fig_trend <- wisp_trend_plot(
  data       = reflect_data_sr,
  params     = c("TSM", "Chla"),
  aggregate  = "none",
  merge_plot = FALSE
)
#> 
#> ----------------------------------------------------------------------
#> Parameters available (`params`): TSM, Chla, Kd, cpc, scatt, ratio, Novoa_SPM, Novoa_TUR, Jiang_TSS, Gons_CHL, Gons740_CHL, NDCI, Mishra_CHL, Hue_Angle, Dom_Wave
#> 
#> Aggregation methods (`aggregate`):
#>  - 'none': Plot all available values (requires only one day in `wisp_get_reflectance_data()`).
#>  - 'daily_mean': Plot the daily average and standard deviation (requires multiple days in `wisp_get_reflectance_data()`).
#>  - 'daily_median': Plot the daily median (requires multiple days in `wisp_get_reflectance_data()`)
#> ----------------------------------------------------------------------
if (interactive()) print(fig_trend)

# Merged plot for parameters with common units
fig_merged <- wisp_trend_plot(
  data       = reflect_data_sr,
  params     = c("TSM", "Novoa_SPM"),
  aggregate  = "none",
  merge_plot = TRUE
)
#> 
#> ----------------------------------------------------------------------
#> Parameters available (`params`): TSM, Chla, Kd, cpc, scatt, ratio, Novoa_SPM, Novoa_TUR, Jiang_TSS, Gons_CHL, Gons740_CHL, NDCI, Mishra_CHL, Hue_Angle, Dom_Wave
#> 
#> Aggregation methods (`aggregate`):
#>  - 'none': Plot all available values (requires only one day in `wisp_get_reflectance_data()`).
#>  - 'daily_mean': Plot the daily average and standard deviation (requires multiple days in `wisp_get_reflectance_data()`).
#>  - 'daily_median': Plot the daily median (requires multiple days in `wisp_get_reflectance_data()`)
#> ----------------------------------------------------------------------
if (interactive()) print(fig_merged)

# With the data of more days (e.g. from wisp_get_reflectance_multi_data())
# use aggregate = "daily_mean" or "daily_median"
```
