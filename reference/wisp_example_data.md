# Example of WISPstation data for one day

**\[stable\]** The 21 measurements of WISPstation012 (Lake Trasimeno,
Italy) of 14 September 2024, between 09:00 and 14:00 UTC (one every 15
minutes). It is the output of
[`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
with `include_radiometry = TRUE`: besides the reflectance computed by
Water Insight it contains the irradiance and radiances measured by the
WISPstation. It can be used to try the other functions of the package
without credentials or an internet connection. Some measurements are
empty or flagged by the instrument (as in the real data), so that the
effect of the Quality Control can be seen.

## Usage

``` r
wisp_example_data
```

## Format

A `tibble` with 21 rows and 2217 columns:

- measurement.id:

  Identifier of the measurement (`character`).

- measurement.date:

  Date and time of the measurement (UTC, `POSIXct`).

- instrument.name:

  Name of the WISPstation.

- measurement.latitude, measurement.longitude:

  Position of the WISPstation (degrees).

- level2.quality:

  Quality flag of the instrument (`"okay"`, `"suspect"`, `"None"`, ...).

- ed.selected, lu.selected, ld.selected:

  Sensors selected for the irradiance and the radiances.

- waterquality.tsm, waterquality.chla, waterquality.kd,
  waterquality.cpc:

  Water quality parameters computed by the WISPstation: TSM (g/m3), Chla
  (mg/m3), Kd (1/m) and cpc (mg/m3).

- nm_350, ..., nm_900:

  Remote sensing reflectance (Rrs, 1/sr) computed by Water Insight, from
  350 to 900 nm, 1 nm step.

- ed_350, ..., ed_900:

  Downwelling irradiance \\E_s\\ (W/m2/nm).

- lu_350, ..., lu_900:

  Upwelling radiance \\L_u\\ (W/m2/nm/sr).

- ld_350, ..., ld_900:

  Sky radiance \\L\_{sky}\\ (W/m2/nm/sr).

## Source

Downloaded with
[`wisp_get_reflectance_data()`](https://oggioniale.github.io/WISP.data/reference/wisp_get_reflectance_data.md)
from the WISPcloud API of Water Insight B.V. (the WISPstation data
service). The script is `data-raw/wisp_example_data.R` of the package
source, with the data as CSV.

## See also

[wisp_example_multi_data](https://oggioniale.github.io/WISP.data/reference/wisp_example_multi_data.md)
for several days.

## Examples

``` r
wisp_example_data
#> # A tibble: 21 × 2,217
#>    measurement.id measurement.date    instrument.name measurement.latitude
#>    <chr>          <dttm>              <chr>                            [°]
#>  1 579117         2024-09-14 09:00:05 WISPstation012                  43.1
#>  2 579141         2024-09-14 09:15:05 WISPstation012                  43.1
#>  3 579162         2024-09-14 09:30:05 WISPstation012                  43.1
#>  4 579184         2024-09-14 09:45:05 WISPstation012                  43.1
#>  5 579205         2024-09-14 10:00:05 WISPstation012                  43.1
#>  6 579224         2024-09-14 10:15:05 WISPstation012                  43.1
#>  7 579242         2024-09-14 10:30:05 WISPstation012                  43.1
#>  8 579261         2024-09-14 10:45:05 WISPstation012                  43.1
#>  9 579281         2024-09-14 11:00:05 WISPstation012                  43.1
#> 10 579300         2024-09-14 11:15:05 WISPstation012                  43.1
#> # ℹ 11 more rows
#> # ℹ 2,213 more variables: measurement.longitude [°], level2.quality <chr>,
#> #   ed.selected <chr>, lu.selected <chr>, ld.selected <chr>,
#> #   waterquality.tsm [g/m^3], waterquality.chla [mg/m^3],
#> #   waterquality.kd [1/m], waterquality.cpc [mg/m^3], nm_350 [1/sr],
#> #   nm_351 [1/sr], nm_352 [1/sr], nm_353 [1/sr], nm_354 [1/sr], nm_355 [1/sr],
#> #   nm_356 [1/sr], nm_357 [1/sr], nm_358 [1/sr], nm_359 [1/sr], …

# Quality Control and Sky-glint Removal of the example data
qc <- wisp_qc_reflectance_data(wisp_example_data)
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
sr <- wisp_sr_reflectance_data(qc)
```
