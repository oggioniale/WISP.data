# Run shiny app for get and visualize WISP data

**\[experimental\]** This function runs the Shiny app for querying and
visualizing data from one or more WISP stations (several stations can be
selected at once, e.g. when a WISPstation changed its ID over time). The
spectral signatures are shown in the "Spectral signatures" tab
([`wisp_plot_comparison()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_comparison.md))
and the temporal trend of the parameters in the "Time trend" tab
([`wisp_trend_plot()`](https://oggioniale.github.io/WISP.data/reference/wisp_trend_plot.md)).
The irradiance and radiances of the WISPstation (\\E_s\\, \\L_u\\,
\\L\_{sky}\\) can be downloaded too (option "Also download irradiance
and radiances", off by default): they are added to the CSV file, while
QC, SR and plots use the reflectance computed by Water Insight (see the
argument `include_radiometry` of
[`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)).

The app can also be opened directly from RStudio: open the file
`R/wisp_runApp.R` of the package source and click "Source" (or run all
its lines); the package is loaded from the source folder and the app is
launched.

## Usage

``` r
wisp_runApp(stations = c("WISPstation012", "WISPstation013"), ...)
```

## Arguments

- stations:

  A `character vector` of the station names that can be selected.

- ...:

  Other parameters passed to
  [`shiny::runApp`](https://rdrr.io/pkg/shiny/man/runApp.html) (e.g.
  `launch.browser`, `port`, `host`).

## Value

No return value, called for side effects to launch the interactive Shiny
application.

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

## Examples

``` r
if (interactive()) {
  # Launch the Shiny application
  wisp_runApp(launch.browser = TRUE)
}
```
