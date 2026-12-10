test_that(".wisp_valid_date_range accepts a same-day range", {
  expect_true(.wisp_valid_date_range("2024-09-01", "2024-09-01"))
})

test_that(".wisp_valid_date_range accepts date_to after date_from", {
  expect_true(.wisp_valid_date_range("2024-09-01", "2024-09-05"))
})

test_that(".wisp_valid_date_range rejects date_to before date_from", {
  expect_false(.wisp_valid_date_range("2024-09-05", "2024-09-01"))
})

test_that(".wisp_valid_date_range works with Date objects", {
  expect_true(.wisp_valid_date_range(as.Date("2024-09-01"), as.Date("2024-09-02")))
  expect_false(.wisp_valid_date_range(as.Date("2024-09-02"), as.Date("2024-09-01")))
})

test_that(".wisp_build_download_filename joins several stations", {
  fname <- .wisp_build_download_filename(
    station   = c("WISPstation012", "WISPstation013"),
    date_from = "2024-09-01",
    date_to   = "2024-09-30",
    do_sr     = FALSE,
    do_qc     = TRUE
  )
  expect_equal(fname, "wisp_reflectance_WISPstation012_WISPstation013_20240901_20240930_qc.csv")
})

test_that(".wisp_valid_hour_range requires the end hour to be later than the start hour", {
  expect_true(.wisp_valid_hour_range("09:00", "17:00"))
  expect_false(.wisp_valid_hour_range("17:00", "09:00"))
  expect_false(.wisp_valid_hour_range("09:00", "09:00"))
})

test_that(".wisp_build_time_range combines date and hour correctly", {
  expect_equal(
    .wisp_build_time_range("2024-09-01", "09:00"),
    "2024-09-01T09:00"
  )
  expect_equal(
    .wisp_build_time_range(as.Date("2024-09-01"), "17:00"),
    "2024-09-01T17:00"
  )
})

test_that(".wisp_build_download_filename uses 'sr' suffix when SR is applied", {
  fname <- .wisp_build_download_filename(
    station   = "WISPstation012",
    date_from = "2024-09-01",
    date_to   = "2024-09-01",
    do_sr     = TRUE,
    do_qc     = TRUE
  )
  expect_equal(fname, "wisp_reflectance_WISPstation012_20240901_sr.csv")
})

test_that(".wisp_build_download_filename uses 'qc' suffix when only QC is applied", {
  fname <- .wisp_build_download_filename(
    station   = "WISPstation012",
    date_from = "2024-09-01",
    date_to   = "2024-09-02",
    do_sr     = FALSE,
    do_qc     = TRUE
  )
  expect_equal(fname, "wisp_reflectance_WISPstation012_20240901_20240902_qc.csv")
})

test_that(".wisp_build_download_filename uses 'raw' suffix when neither QC nor SR is applied", {
  fname <- .wisp_build_download_filename(
    station   = "WISPstation013",
    date_from = "2024-09-01",
    date_to   = "2024-09-01",
    do_sr     = FALSE,
    do_qc     = FALSE
  )
  expect_equal(fname, "wisp_reflectance_WISPstation013_20240901_raw.csv")
})

test_that(".wisp_build_comparison_args includes only selected AND available datasets", {
  args <- .wisp_build_comparison_args(
    raw_data = "RAW", qc_data = "QC", sr_data = "SR",
    selected = c("raw", "sr")
  )
  expect_named(args, c("raw_data", "sr_data"))
  expect_equal(args$raw_data, "RAW")
  expect_equal(args$sr_data, "SR")
})

test_that(".wisp_build_comparison_args drops selected datasets that are NULL", {
  args <- .wisp_build_comparison_args(
    raw_data = "RAW", qc_data = NULL, sr_data = "SR",
    selected = c("raw", "qc", "sr")
  )
  expect_named(args, c("raw_data", "sr_data"))
})

test_that(".wisp_build_comparison_args preserves dataset identity when 'raw' is not selected", {
  args <- .wisp_build_comparison_args(
    raw_data = "RAW", qc_data = "QC", sr_data = "SR",
    selected = "qc"
  )
  expect_named(args, "qc_data")
  expect_equal(args$qc_data, "QC")
})

test_that(".wisp_build_comparison_args returns an empty list when nothing is selected", {
  args <- .wisp_build_comparison_args(
    raw_data = "RAW", qc_data = "QC", sr_data = "SR",
    selected = character(0)
  )
  expect_equal(args, list())
})

test_that(".wisp_build_comparison_args returns an empty list when nothing is available", {
  args <- .wisp_build_comparison_args(
    raw_data = NULL, qc_data = NULL, sr_data = NULL,
    selected = c("raw", "qc", "sr")
  )
  expect_equal(args, list())
})

test_that(".wisp_available_trend_params returns only the parameters present in the data", {
  data <- data.frame(
    waterquality.tsm  = c(1, 2),
    waterquality.chla = c(NA, NA),
    Novoa.SPM         = c(3, 4)
  )
  expect_equal(.wisp_available_trend_params(data), c("TSM", "Novoa_SPM"))
  expect_equal(.wisp_available_trend_params(NULL), character(0))
})

test_that(".wisp_default_aggregate depends on the number of days", {
  one_day  <- data.frame(measurement.date = as.POSIXct(c("2024-09-01 09:00", "2024-09-01 10:00"), tz = "UTC"))
  two_days <- data.frame(measurement.date = as.POSIXct(c("2024-09-01 09:00", "2024-09-02 10:00"), tz = "UTC"))
  expect_equal(.wisp_default_aggregate(one_day), "none")
  expect_equal(.wisp_default_aggregate(two_days), "daily_mean")
  expect_equal(.wisp_default_aggregate(NULL), "none")
})

test_that(".wisp_default_trend_dataset prefers SR, then QC, then raw data", {
  df <- data.frame(x = 1)
  expect_equal(.wisp_default_trend_dataset(list(raw = df, qc = df, sr = df)), "sr")
  expect_equal(.wisp_default_trend_dataset(list(raw = df, qc = df, sr = NULL)), "qc")
  expect_equal(.wisp_default_trend_dataset(list(raw = df, qc = NULL, sr = NULL)), "raw")
  expect_null(.wisp_default_trend_dataset(list(raw = NULL, qc = NULL, sr = NULL)))
})

test_that(".wisp_build_download_filename marks the files with radiometry", {
  fname <- .wisp_build_download_filename(
    station   = "WISPstation012",
    date_from = "2024-09-01",
    date_to   = "2024-09-01",
    do_sr     = TRUE,
    do_qc     = TRUE,
    include_radiometry = TRUE
  )
  expect_equal(fname, "wisp_reflectance_WISPstation012_20240901_sr_radiometry.csv")
})
