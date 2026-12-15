# Changelog

## WISP.data (development version)

## WISP.data 1.1.0

### New features

- The “NTU” unit is now registered as `Nephelometric_Turbidity_Unit`,
  fixing the installation error with units \>= 1.1-0
  ([\#8](https://github.com/oggioniale/WISP.data/issues/8),
  [@edzer](https://github.com/edzer)).
- New article “From the WISPstation data to water quality products: a
  worked example” on the package website: the whole workflow (data and
  radiometry, QC with different parameters, SR, algorithms, temporal
  trend) run on the example datasets
  ([\#6](https://github.com/oggioniale/WISP.data/issues/6)).
- [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  and
  [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  have a new argument `include_radiometry` (default `FALSE`). With
  `TRUE`, they also download the radiometric measurements of the
  WISPstation: the downwelling irradiance (columns `ed_350` … `ed_900`,
  W/m2/nm), the upwelling radiance (`lu_`, W/m2/nm/sr) and the sky
  radiance (`ld_`, W/m2/nm/sr). They are given for information: the
  reflectance is always the one computed by Water Insight and the other
  functions use only the reflectance
  ([\#6](https://github.com/oggioniale/WISP.data/issues/6)). In
  [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md)
  the same option is the check box “Also download irradiance and
  radiances” (off by default).
- New example datasets `wisp_example_data` (one day: the 21 measurements
  of WISPstation012, Lake Trasimeno, of 14 September 2024) and
  `wisp_example_multi_data` (three days: 11-13 September 2024), with the
  same structure as the output of
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  and
  [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  with `include_radiometry = TRUE` (reflectance, irradiance and
  radiances). The script and the CSV files used to create them are in
  `data-raw/` ([\#6](https://github.com/oggioniale/WISP.data/issues/6)).
  The examples of
  [`wisp_qc_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_qc_reflectance_data.md),
  [`wisp_sr_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_sr_reflectance_data.md),
  [`wisp_plot_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_reflectance_data.md),
  [`wisp_plot_comparison()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_comparison.md)
  and
  [`wisp_trend_plot()`](https://oggioniale.github.io/WISP.data/reference/wisp_trend_plot.md)
  use it, so they run without credentials or an internet connection and
  no longer stop with `object 'reflect_data' not found`
  ([\#2](https://github.com/oggioniale/WISP.data/issues/2)).
- [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  and
  [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  accept several stations at once, e.g.
  `station = c("WISPstation012", "WISPstation013")` when a WISPstation
  changed its ID over time: the data are combined in a single result
  (sorted by date, `instrument.name` identifies the station). Several
  stations can also be selected in
  [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md).
- [`wisp_plot_comparison()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_comparison.md):
  each panel has a black frame and its own title (WISPstation, QC, SR).
- [`wisp_trend_plot()`](https://oggioniale.github.io/WISP.data/reference/wisp_trend_plot.md):
  each panel and facet title has a black frame, both axes have tick
  marks, the legend shows the parameters with their units and is placed
  on the right, starting at the height of the first facet title, so it
  no longer overlaps the title.
- [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md)
  has a “Time trend” tab with the plot of
  [`wisp_trend_plot()`](https://oggioniale.github.io/WISP.data/reference/wisp_trend_plot.md):
  dataset (native, QC, SR), parameters, aggregation and merge of the
  parameters with the same units can be selected.
- `R/wisp_runApp.R` can be opened in RStudio and run with “Source” (or
  by running all its lines): the package is loaded from the source
  folder and the app is launched.

### Bug fixes

- The NTU unit is registered with the name
  `"Nephelometric_Turbidity_Unit"` (UDUNITS unit names cannot contain
  spaces), as required by the next version of the units package.
  Contributed by the units maintainers
  ([\#1](https://github.com/oggioniale/WISP.data/issues/1),
  [\#8](https://github.com/oggioniale/WISP.data/issues/8)).
- [`wisp_qc_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_qc_reflectance_data.md):
  - QA and QWIP are no longer added to the removal reasons of spectral
    signatures already removed by QC1-QC6: the messages (e.g. `QC1`
    instead of `QC1 QA QWIP`) and the summary table now report the
    actual reasons.
  - QWIP uses the absolute value of the score: spectral signatures with
    `|QWIP| > qwip_threshold` are removed (strongly negative scores were
    kept before), as in Dierssen et al. (2022).
  - Spectral signatures are identified by their position instead of
    `measurement.date`, so duplicated or missing dates and `NA` values
    no longer cause wrong flags.
  - `calc_mishra = TRUE` now works with `calc_NDCI = FALSE` (NDCI is
    computed internally without adding the NDCI column).
- [`wisp_sr_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_sr_reflectance_data.md):
  - the median used to compute `delta` is now computed on 750-780 nm, as
    in Jiang et al. (2020) (750-799 nm was used before). **SR results
    change.**
  - reflectance columns and `delta` keep their units (`1/sr`).
  - spectral signatures whose `delta` cannot be computed are not
    corrected.
- [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md):
  - the suggestion of other stations with data on the requested date now
    works (the check was made on the wrong dataset).
  - responses without measurements no longer cause an error.
  - `save_csv = TRUE` with no data no longer causes an error (no file is
    written).
  - the API requests are no longer printed in the console
    (`verbosity = 0`).
  - the wavelengths are read from the API response instead of being
    fixed to 350-900 nm.
- [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  checks the format of `time_from` and `time_to` and that the time
  window is valid.
- Spectral signatures with missing bands no longer stop the calculation
  of the bio-optical parameters (scattering, Novoa SPM/TUR, Jiang TSS,
  dominant wavelength, OWT): `NA` values are returned for those
  signatures.
- [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md):
  SR can be selected only together with QC (SR without QC silently
  returned no data) and the end hour must be later than the start hour.
- [`wisp_sr_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_sr_reflectance_data.md)
  with `calc_OWT = FALSE` also removes the `OWT_description` column
  computed during QC (it was kept, while the other OWT columns were
  removed).
- [`wisp_plot_comparison()`](https://oggioniale.github.io/WISP.data/reference/wisp_plot_comparison.md)
  shows the hue angle and the dominant wavelength in the tooltips of the
  QC and SR panels by default, like the other parameters.

### Changes

- `time_from`, `time_to`, `station`, `userid` and `pwd` of
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  and
  [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  no longer have a `NULL` default: they are required, and R reports a
  missing argument where the function is called
  ([\#3](https://github.com/oggioniale/WISP.data/issues/3)).
- The examples of
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  and
  [`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
  use the public demo account of WISPcloud (`userid = "demo"`,
  `pwd = "demo"`, data of WISPstation001 in July 2018), and the vignette
  explains how to try the package with the demo account or with
  `wisp_example_data`
  ([\#3](https://github.com/oggioniale/WISP.data/issues/3)).
- All the CSV files are named with dates in the format `YYYYMMDD`:
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  now writes `reflectance_data_20240801.csv` instead of
  `reflectance_data_2024-08-01.csv`. The CSV downloaded from
  [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md)
  follows the same rule, e.g.
  `wisp_reflectance_WISPstation012_20240901_20240930_sr.csv`.
- [`wisp_runApp()`](https://oggioniale.github.io/WISP.data/reference/wisp_runApp.md)
  calls SR “Sky-glint Removal”, as in the documentation (it was
  “Sunglint Removal”).
- The pkgdown site is built only by GitHub Actions (branch `gh-pages`):
  the `docs/` folder, `_pkgdown.yaml` (duplicate of `_pkgdown.yml`) and
  `inst/pkgdown.yml` were removed from the repository, and the analytics
  script of another package was removed from `_pkgdown.yml`.
- `time_from` and `time_to` must be in the format `"YYYY-MM-DDTHH:MM"`;
  `station`, `userid` and `pwd` are checked before the API request.

## WISP.data 1.0.0

CRAN release: 2026-09-29

- Initial release to CRAN.
