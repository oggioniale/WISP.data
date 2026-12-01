# Quality Control (QC) for WISPstation reflectance data

**\[stable\]** This function performs the Quality Control (QC) process
and applies different algorithms to spectral signatures. The function
applies a structured sequence of QC tests (QC1 - QC6), designed to
identify and remove low-quality or physically implausible spectra. In
addition, the function integrates independent quality assessment metrics
derived from the literature (QA and QWIP), providing robust spectral
validation through established optical criteria.

## Usage

``` r
wisp_qc_reflectance_data(
  data,
  maxPeak = 0.05,
  maxPeak_blue = 0.02,
  qa_threshold = 0.5,
  qwip_threshold = 0.2,
  calc_scatt = TRUE,
  calc_SPM = TRUE,
  calc_TUR = TRUE,
  calc_TSS = TRUE,
  calc_gons = TRUE,
  calc_gons740 = TRUE,
  calc_NDCI = TRUE,
  calc_mishra = TRUE,
  calc_dom_wave = TRUE,
  calc_OWT = TRUE,
  save_csv = FALSE,
  out_dir = NULL
)
```

## Arguments

- data:

  A `tibble`. From
  [`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
  function.

- maxPeak:

  A `decimal`. Maximum magnitude of the spectral signatures. We
  recommend setting this parameter to: 0.02 for clear and oligotrophic
  water, 0.05 for meso- to eutrophic water, and 0.08 for hypereutrophic
  and highly turbid water. Default is 0.05.

- maxPeak_blue:

  A `decimal`. Maximum magnitude 350 nm values. We recommend setting
  this parameter to: 0.02 (default).

- qa_threshold:

  A `decimal`. Minimum threshold for Quality Assurance (QA). We
  recommend setting this parameter to: 0.5 (default). To make QC more
  stringent, raise the threshold.

- qwip_threshold:

  A `decimal`. Maximum threshold for the absolute value of the Quality
  Water Index Polynomial (QWIP) score: spectral signatures with \|QWIP\|
  \> `qwip_threshold` are removed. We recommend setting this parameter
  to: 0.2 (default). To make QC more stringent, decrease the threshold.

- calc_scatt:

  A `logical`. If `TRUE`, the function calculates the peak due to
  phytoplankton scattering (690-710 nm) and the ratio of the latter to
  the second chlorophyll absorption peak (670-680 nm). Default is
  `TRUE`.

- calc_SPM:

  A `logical`. If `TRUE`, the function calculates the SPM concentrations
  in according to Novoa et al. (2017). Default is `TRUE`.

- calc_TUR:

  A `logical`. If `TRUE`, the function calculates the turbidity (FNU) in
  according to Novoa et al. (2017). Default is `TRUE`.

- calc_TSS:

  A `logical`. If `TRUE`, the function calculates the TSS concentrations
  in according to Jiang et al. (2021). Default is `TRUE`.

- calc_gons:

  A `logical`. If `TRUE`, the function calculates chlorophyll using Gons
  et al. (2002) algorithm (NIR ~782 nm). Default is `TRUE`.

- calc_gons740:

  A `logical`. If `TRUE`, the function calculates chlorophyll using Gons
  et al. (2002) algorithm (NIR ~740 nm). Default is `TRUE`.

- calc_NDCI:

  A `logical`. If `TRUE`, the function calculates The Normalised
  Difference Chlorophyll Index algorithm by Mishra and Mishra (2012).
  Default is `TRUE`.

- calc_mishra:

  A `logical`. If `TRUE`, the function calculates chlorophyll using
  Mishra and Mishra (2012) algorithm. NDCI is computed internally even
  if `calc_NDCI = FALSE` (in that case the NDCI column is not added).
  Default is `TRUE`.

- calc_dom_wave:

  A `logical`. If `TRUE`, the function calculates the hue angle and the
  dominant wavelength (van der Woerd and Wernand, 2015, 2018). Default
  is `TRUE`.

- calc_OWT:

  A `logical`. If `TRUE`, the function calculates the Optical Water Type
  classification in according to Bi and Hieronymi (2024) (OWT_class),
  the membership probability (OWT_score), and the average Z-score
  (OWT_z_dist). In addition, it adds a column with the description of
  the corresponding OWT class. "OWT_class" represents the optical
  category to which the analyzed spectral signature belongs based on
  Gaussian Likelihood. "OWT_score" is a value between 0 and 1
  representing the fuzzy membership grade; it indicates the probability
  of belonging to the selected class relative to the other available
  classes. "OWT_z_dist" indicates the statistical distance between the
  observed spectrum and the class mean, weighted by its standard
  deviation. 0-1.5 indicate an excellent fit with the OWT reference.
  Values above 3 suggest that the spectral signature is an outlier or
  deviates significantly from the typical range of that class. Default
  is `TRUE`.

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

## Value

A `tibble` with the spectral signatures that have passed QC operation
and all the extra parameters that were requested. In addition, a message
containing the reason behind the elimination of each anomalous spectral
signature. If parameter save_csv is `TRUE`, the function saves the
reflectance data in a CSV file.

## Author

Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>

Nicola Ghirardi, phD <nicola.ghirardi@cnr.it>

## Examples

``` r
# Example data (the output of wisp_get_reflectance_data() for one day)
reflect_data_qc <- wisp_qc_reflectance_data(
  data           = wisp_example_data,
  maxPeak        = 0.05,
  maxPeak_blue   = 0.02,
  qa_threshold   = 0.5,
  qwip_threshold = 0.2,
  calc_scatt     = TRUE,
  calc_SPM       = TRUE,
  calc_TUR       = TRUE,
  calc_TSS       = TRUE,
  calc_gons      = TRUE,
  calc_gons740   = TRUE,
  calc_NDCI      = TRUE,
  calc_mishra    = TRUE,
  calc_dom_wave  = TRUE,
  calc_OWT       = TRUE,
  save_csv       = FALSE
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
reflect_data_qc
#> # A tibble: 4 × 587
#>   measurement.id measurement.date    instrument.name measurement.latitude
#>   <chr>          <dttm>              <chr>                            [°]
#> 1 579354         2024-09-14 12:00:05 WISPstation012                  43.1
#> 2 579373         2024-09-14 12:15:05 WISPstation012                  43.1
#> 3 579391         2024-09-14 12:30:05 WISPstation012                  43.1
#> 4 579449         2024-09-14 13:15:05 WISPstation012                  43.1
#> # ℹ 583 more variables: measurement.longitude [°], level2.quality <chr>,
#> #   ed.selected <chr>, lu.selected <chr>, ld.selected <chr>,
#> #   waterquality.tsm [g/m^3], Novoa.SPM [g/m^3], Blended.SPM <chr>,
#> #   Novoa.TUR [NTU], Blended.TUR <chr>, Jiang.TSS [g/m^3], ref_band <chr>,
#> #   a [1/m], bbp [1/m], waterquality.chla [mg/m^3], Gons.CHL [mg/m^3],
#> #   Gons740.CHL [mg/m^3], NDCI [1], Mishra.CHL [mg/m^3],
#> #   scattering.peak [1/sr], band.ratio [1], waterquality.kd [1/m], …
```
