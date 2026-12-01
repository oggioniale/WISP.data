# Comparison plot of Raw vs QC vs SR reflectance data

**\[stable\]** This function creates an interactive side-by-side visual
comparison of the different WISPstation data processing levels. Using
plotly submodules, it enables the visualization of up to three aligned
plots within a single interactive window: native data downloaded
directly from WISPstation, processed data after QC, processed data after
SR. This provides a powerful tool for visually assessing how filtering
and correction algorithms modify spectral signatures, remove artifacts,
and improve data quality.

## Usage

``` r
wisp_plot_comparison(
  raw_data = NULL,
  qc_data = NULL,
  sr_data = NULL,
  raw_args = NULL,
  qc_args = NULL,
  sr_args = NULL
)
```

## Arguments

- raw_data:

  A `tibble`. The original data obtained by
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md).
  Default is `NULL`. At least one of `raw_data`, `qc_data`, or `sr_data`
  must be provided.

- qc_data:

  A `tibble`. The data after
  [`wisp_qc_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_qc_reflectance_data.md)
  operations. Default is `NULL`.

- sr_data:

  A `tibble`. The data after
  [`wisp_sr_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_sr_reflectance_data.md)
  operations. Default is `NULL`.

- raw_args:

  A `list` of arguments to be passed to
  [`wisp_plot_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_reflectance_data.md)
  for the raw data plot (legend). Default is `NULL`.

- qc_args:

  A `list` of arguments to be passed to
  [`wisp_plot_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_reflectance_data.md)
  for the QC data plot (legend). Default is `NULL`.

- sr_args:

  A `list` of arguments to be passed to
  [`wisp_plot_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_reflectance_data.md)
  for the SR data plot (legend). Default is `NULL`.

## Value

A `plotly` object comparing the spectral signatures of whichever of
`raw_data`, `qc_data`, and `sr_data` were provided (1 to 3 panels,
always ordered WISPstation native, then QC, then SR). The plot title
reflects exactly which of them are shown, e.g. `"Reflectance: QC"` for a
single dataset, or `"Reflectance comparison: WISPstation vs SR"` for
two.

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

Nicola Ghirardi, phD <nicola.ghirardi@cnr.it>

## Examples

``` r
# Example data: native, after QC and after SR
reflect_data    <- wisp_example_data
reflect_data_qc <- wisp_qc_reflectance_data(reflect_data)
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
reflect_data_sr <- wisp_sr_reflectance_data(reflect_data_qc)

custom_raw <- list(legend_TSM = FALSE, legend_Chla = FALSE)
custom_qc  <- list(legend_TSM = TRUE, legend_Chla = TRUE, legend_Kd = FALSE)
custom_sr  <- list(legend_TSM = TRUE, legend_mishra_CHL = FALSE)

fig_comparison <- wisp_plot_comparison(
  raw_data = reflect_data,
  qc_data  = reflect_data_qc,
  sr_data  = reflect_data_sr,
  raw_args = custom_raw,
  qc_args  = custom_qc,
  sr_args  = custom_sr
)
if (interactive()) print(fig_comparison)
```
