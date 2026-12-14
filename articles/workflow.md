# From the WISPstation data to water quality products: a worked example

This article shows the complete workflow of `WISP.data` on the two
example datasets included in the package, so all the code runs without a
WISPcloud account or an internet connection:

- `wisp_example_data`: one day, WISPstation012 (Lake Trasimeno, Italy),
  14 September 2024, 09:00-14:00 UTC;
- `wisp_example_multi_data`: three days, 11-13 September 2024.

Both datasets are the output of
[`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
/
[`wisp_get_reflectance_multi_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_multi_data.md)
with `include_radiometry = TRUE`. The script and the CSV files used to
create them are in the `data-raw/` folder of the package source.

``` r

library(WISP.data)
```

## 1. The data: Level-2 reflectance and radiometry

The WISPstation measures the downwelling irradiance ($`E_s`$), the
upwelling radiance ($`L_u`$) and the sky radiance ($`L_{sky}`$) every 15
minutes. Water Insight computes from them the remote sensing reflectance
(R_(rs), Level 2):

``` math
R_{rs}(\lambda) = \frac{L_u(\lambda) - \rho \cdot L_{sky}(\lambda)}{E_s(\lambda)}
```

`WISP.data` starts from this Level-2 R_(rs) (columns `nm_350` …
`nm_900`): it does not recompute it from the radiometry. The radiometry
(columns `ed_`, `lu_` and `ld_`) is downloaded only on request
(`include_radiometry = TRUE`) and is given for information.

``` r

dim(wisp_example_data)
#> [1]   21 2217

# quality flag given by the WISPstation to each measurement
table(wisp_example_data$level2.quality)
#> 
#>    None    okay suspect 
#>       9      11       1
```

The measurements flagged `"None"` have no spectrum. The radiometry and
the R_(rs) of one measurement:

``` r

one <- wisp_example_data[wisp_example_data$measurement.date == as.POSIXct("2024-09-14 12:00:05", tz = "UTC"), ]
wl <- 350:900
spectrum <- function(prefix) as.numeric(unlist(one[paste0(prefix, wl)]))

old_par <- par(mfrow = c(2, 2), mar = c(4, 4.5, 2, 1))
plot(wl, spectrum("ed_"), type = "l", xlab = "Wavelength (nm)", ylab = "W/(m2 nm)", main = "Es (irradiance)")
plot(wl, spectrum("lu_"), type = "l", xlab = "Wavelength (nm)", ylab = "W/(m2 nm sr)", main = "Lu (upwelling radiance)")
plot(wl, spectrum("ld_"), type = "l", xlab = "Wavelength (nm)", ylab = "W/(m2 nm sr)", main = "Lsky (sky radiance)")
plot(wl, spectrum("nm_"), type = "l", xlab = "Wavelength (nm)", ylab = "1/sr", main = "Rrs (Level 2, Water Insight)")
```

![](workflow_files/figure-html/radiometry-1.png)

``` r

par(old_par)
```

## 2. Quality Control (QC)

[`wisp_qc_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_qc_reflectance_data.md)
removes the spectral signatures of low quality and prints which ones
were removed and why:

- **QC1**: negative values below 845 nm;
- **QC2**: outliers in the NIR (R_(rs) at 840 nm greater than at 700
  nm);
- **QC3**: maximum of the spectrum greater than `maxPeak`;
- **QC4**: outliers in the blue (R_(rs) at 350 nm greater than
  `maxPeak_blue`, or greater than the green maximum);
- **QC5**: spectra shaped like a decreasing logarithm between 350 and
  500 nm (at least 95% of the steps decreasing);
- **QC6**: measurements flagged `"invalid"` or `"None"` by the
  WISPstation;
- **QA**: Quality Assurance score of Wei et al. (2016) lower than
  `qa_threshold`;
- **QWIP**: absolute value of the Quality Water Index Polynomial score
  of Dierssen et al. (2022) greater than `qwip_threshold`.

With the default parameters:

``` r

reflect_qc <- wisp_qc_reflectance_data(wisp_example_data)
#> 
#> ----
#> 17 spectral signatures were removed during QC:
#> - 7 spectral signatures were removed thanks to QA
#> - 1 spectral signatures were removed thanks to QC4
#> - 9 spectral signatures were removed thanks to QC6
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
#> 
#> QC4 remove spectral signatures with outliers in the Blue domain
#> QC6 remove 'invalid' and 'None' spectral signatures according to level2.quality
#> QA remove spectral signatures with low quality based on Wei et al. (2016)
#> ----
```

The spectral signatures that passed the QC, with their QA and QWIP
scores:

``` r

reflect_qc[, c("measurement.date", "QC", "QA_score", "QWIP_score")]
#> # A tibble: 4 × 4
#>   measurement.date    QC      QA_score QWIP_score
#>   <dttm>              <chr>      <dbl>      <dbl>
#> 1 2024-09-14 12:00:05 checked     0.67      0.119
#> 2 2024-09-14 12:15:05 checked     0.67      0.118
#> 3 2024-09-14 12:30:05 checked     0.67      0.110
#> 4 2024-09-14 13:15:05 checked     0.67      0.109
```

### Changing the QC parameters

The thresholds can be adapted to the water studied. For example,
`maxPeak` should be about 0.02 for clear and oligotrophic waters, 0.05
for meso- to eutrophic waters (default) and 0.08 for hypereutrophic and
very turbid waters. Lake Trasimeno is eutrophic and turbid: with the
threshold for clear waters, all the spectral signatures are removed by
QC3.

``` r

n_kept <- function(...) {
  res <- suppressMessages(wisp_qc_reflectance_data(wisp_example_data, ...))
  if (is.null(res)) 0L else nrow(res)
}

data.frame(
  setting = c(
    "default", "maxPeak = 0.02", "maxPeak = 0.08",
    "qa_threshold = 0.3", "qa_threshold = 0.7",
    "qwip_threshold = 0.1", "qwip_threshold = 0.3"
  ),
  spectra_kept = c(
    n_kept(), n_kept(maxPeak = 0.02), n_kept(maxPeak = 0.08),
    n_kept(qa_threshold = 0.3), n_kept(qa_threshold = 0.7),
    n_kept(qwip_threshold = 0.1), n_kept(qwip_threshold = 0.3)
  )
)
#>                setting spectra_kept
#> 1              default            4
#> 2       maxPeak = 0.02            0
#> 3       maxPeak = 0.08            4
#> 4   qa_threshold = 0.3            4
#> 5   qa_threshold = 0.7            0
#> 6 qwip_threshold = 0.1            0
#> 7 qwip_threshold = 0.3            4
```

A stricter QC uses a higher `qa_threshold` and a lower `qwip_threshold`.

## 3. Sky-glint Removal (SR)

[`wisp_sr_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_sr_reflectance_data.md)
removes the residual sky-glint from the R_(rs) that passed the QC,
following Jiang et al. (2020): for each spectral signature an offset
`delta` is computed from the median R_(rs) between 750 and 780 nm and
subtracted from the whole spectrum. SR has no thresholds to set: it can
be applied (SR) or not (QC only).

``` r

reflect_sr <- wisp_sr_reflectance_data(reflect_qc)
reflect_sr[, c("measurement.date", "delta", "SR")]
#> # A tibble: 4 × 3
#>   measurement.date          delta SR       
#>   <dttm>                   [1/sr] <chr>    
#> 1 2024-09-14 12:00:05  0.00000413 corrected
#> 2 2024-09-14 12:15:05 -0.000250   corrected
#> 3 2024-09-14 12:30:05 -0.000571   corrected
#> 4 2024-09-14 13:15:05 -0.000452   corrected
```

The original R_(rs), the R_(rs) after QC and after SR:

``` r

wisp_plot_comparison(
  raw_data = wisp_example_data,
  qc_data  = reflect_qc,
  sr_data  = reflect_sr
)
```

## 4. Bio-optical algorithms

The QC and SR functions also apply the bio-optical algorithms. Each one
can be switched off with its `calc_` argument, e.g. to compute only the
chlorophyll of Gons et al. (2002) and the Optical Water Types (Bi and
Hieronymi, 2024):

``` r

reflect_sr_chl <- wisp_sr_reflectance_data(
  reflect_qc,
  calc_scatt    = FALSE,
  calc_SPM      = FALSE,
  calc_TUR      = FALSE,
  calc_TSS      = FALSE,
  calc_gons740  = FALSE,
  calc_NDCI     = FALSE,
  calc_mishra   = FALSE,
  calc_dom_wave = FALSE
)
reflect_sr_chl[, c("measurement.date", "waterquality.chla", "Gons.CHL", "OWT_class", "OWT_description")]
#> # A tibble: 4 × 5
#>   measurement.date    waterquality.chla Gons.CHL OWT_class OWT_description      
#>   <dttm>                       [mg/m^3] [mg/m^3] <chr>     <chr>                
#> 1 2024-09-14 12:00:05              42.9     34.6 6         Bright brown water w…
#> 2 2024-09-14 12:15:05              42.1     34.6 4b        Greenish water found…
#> 3 2024-09-14 12:30:05              45       35.4 6         Bright brown water w…
#> 4 2024-09-14 13:15:05              40.3     33.9 4b        Greenish water found…
```

`waterquality.chla` is the chlorophyll computed by the WISPstation,
`Gons.CHL` the one computed by `WISP.data` on the R_(rs) after SR.

## 5. Several days

The same steps on the three days of `wisp_example_multi_data`. On 11
September only two spectra are available and both are removed by the QC.

``` r

reflect_multi_qc <- suppressMessages(wisp_qc_reflectance_data(wisp_example_multi_data))
reflect_multi_sr <- wisp_sr_reflectance_data(reflect_multi_qc)
table(as.Date(reflect_multi_sr$measurement.date))
#> 
#> 2024-09-12 2024-09-13 
#>          3         11
```

Daily mean (and standard deviation) of TSM and chlorophyll:

``` r

wisp_trend_plot(
  data      = reflect_multi_sr,
  params    = c("TSM", "Chla", "Gons_CHL"),
  aggregate = "daily_mean"
)
```

## 6. With your own data

With a WISPcloud account, the same workflow starts from the download,
e.g.:

``` r

reflect_data <- wisp_get_reflectance_multi_data(
  time_from          = "2024-09-11T09:00",
  time_to            = "2024-09-13T14:00",
  station            = "WISPstation012",
  userid             = Sys.getenv("WISP_IREA_USERID"),
  pwd                = Sys.getenv("WISP_IREA_PSW"),
  include_radiometry = TRUE
)
```

## References

- Bi, S., Hieronymi, M. (2024). Holistic optical water type
  classification for ocean, coastal, and inland waters. *Limnology and
  Oceanography*, 69, 1547-1561.
- Dierssen, H. M., et al. (2022). QWIP: A quantitative metric for
  quality control of aquatic reflectance spectral shape using the
  apparent visible wavelength. *Frontiers in Remote Sensing*, 3, 869611.
- Gons, H. J., Rijkeboer, M., Ruddick, K. G. (2002). A
  chlorophyll-retrieval algorithm for satellite imagery (Medium
  Resolution Imaging Spectrometer) of inland and coastal waters.
  *Journal of Plankton Research*, 24(9), 947-951.
- Jiang, D., Matsushita, B., Yang, W. (2020). A simple and effective
  method for removing residual reflected skylight in above-water remote
  sensing reflectance measurements. *ISPRS Journal of Photogrammetry and
  Remote Sensing*, 165, 16-27.
- Wei, J., Lee, Z., Shang, S. (2016). A system to measure the data
  quality of spectral remote-sensing reflectance of aquatic
  environments. *Journal of Geophysical Research: Oceans*, 121,
  8189-8207.
