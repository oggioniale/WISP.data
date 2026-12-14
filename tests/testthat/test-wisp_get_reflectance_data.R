library(testthat)
library(httptest2)

# Test: returns NULL if dates are inconsistent
test_that("wisp_get_reflectance_data handles inconsistent dates", {
  skip_on_cran()
  
  expect_message(
    res <- wisp_get_reflectance_data(
      time_from = "2024-09-01T09:00",
      time_to   = "2024-09-02T14:00"
    ),
    "The two dates are not consistent"
  )
  expect_null(res)
})

# Test: returns NULL when no data exists
test_that("returns NULL when no data exist for the requested date", {
  skip_on_cran()
  
  with_mock_dir("mock_no_data", {
    expect_message(
      res <- wisp_get_reflectance_data(
        time_from = "2024-09-01T09:00",
        time_to   = "2024-09-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy"
      ),
      "instrument does not acquire data"
    )
    expect_null(res)   
  })
})

# Test: returns a tibble when data is available
test_that("returns tibble when data are available", {
  skip_on_cran()
  
  with_mock_dir("mock_ref_data", {
    res <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy",
        save_csv  = FALSE
      )
    )
    expect_s3_class(res, "tbl_df")
    expect_true(nrow(res) > 0)
  })
})

# Test: check the tibble structure
test_that("output structure contains expected columns", {
  skip_on_cran()
  
  with_mock_dir("mock_ref_data", {
    res <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy",
        save_csv  = FALSE
      )
    )
    expect_true("measurement.id" %in% names(res))
    expect_true("measurement.date" %in% names(res))
    expect_true("instrument.name" %in% names(res))
    expect_true("nm_350" %in% names(res))
    expect_true("nm_900" %in% names(res))
  })
})

# Test: check CSV output (TRUE)
test_that("save_csv creates output directory and file", {
  skip_on_cran()
  
  temp_dir <- file.path(tempdir(), "test_wisp_output")
  with_mock_dir("mock_ref_data", {
    suppressWarnings({
      res <- wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy",
        save_csv  = TRUE,
        out_dir   = temp_dir
      )
    })
    expect_true(dir.exists(temp_dir))
    expected_file <- file.path(
      temp_dir,
      "reflectance_data_20240801.csv"
    )
    expect_true(file.exists(expected_file))
  })
  unlink(temp_dir, recursive = TRUE)
})

# Test: check no CSV output (FALSE)
test_that("no csv is created when save_csv is FALSE", {
  skip_on_cran()
  
  temp_dir <- file.path(tempdir(), "test_wisp_no_csv")
  with_mock_dir("mock_ref_data", {
    res <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy",
        save_csv  = FALSE,
        out_dir   = temp_dir
      )
    )
    expect_s3_class(res, "tbl_df")
    expect_false(dir.exists(temp_dir))
  })
})

# Test: several stations in a single request
test_that("combines the data of several stations", {
  skip_on_cran()

  with_mock_dir("mock_two_stations", {
    res <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = c("WISPstation012", "WISPstation013"),
        userid    = "dummy",
        pwd       = "dummy"
      )
    )
    expect_s3_class(res, "tbl_df")
    expect_equal(nrow(res), 20)
    expect_setequal(unique(res$instrument.name), c("WISPstation012", "WISPstation013"))
    expect_false(is.unsorted(res$measurement.date))
    expect_true(all(paste0("nm_", c(350, 900)) %in% names(res)))
  })
})

test_that("station must be a vector of unique station names", {
  expect_error(
    wisp_get_reflectance_data(
      time_from = "2024-08-01T09:00", time_to = "2024-08-01T14:00",
      station = c("WISPstation012", "WISPstation012"), userid = "dummy", pwd = "dummy"
    ),
    "duplicated"
  )
  expect_error(
    wisp_get_reflectance_data(
      time_from = "2024-08-01T09:00", time_to = "2024-08-01T14:00",
      station = character(0), userid = "dummy", pwd = "dummy"
    ),
    "station"
  )
})

# Test: suggests other stations with data on the same date
test_that("suggests another station when the requested one has no data", {
  skip_on_cran()

  with_mock_dir("mock_other_station", {
    expect_message(
      res <- wisp_get_reflectance_data(
        time_from = "2024-09-01T09:00",
        time_to   = "2024-09-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy"
      ),
      "WISPstation013"
    )
    expect_null(res)
  })
})

# Test: a response with no measurements (header and units rows only)
test_that("handles a response without measurements", {
  skip_on_cran()

  with_mock_dir("mock_empty_response", {
    expect_message(
      res <- wisp_get_reflectance_data(
        time_from = "2024-09-01T09:00",
        time_to   = "2024-09-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy"
      ),
      "instrument does not acquire data"
    )
    expect_null(res)
  })
})

# Test: save_csv = TRUE with no data does not fail and writes no file
test_that("save_csv with no data writes no file", {
  skip_on_cran()

  temp_dir <- file.path(tempdir(), "test_wisp_no_data_csv")
  with_mock_dir("mock_no_data", {
    msgs <- capture_messages(
      res <- wisp_get_reflectance_data(
        time_from = "2024-09-01T09:00",
        time_to   = "2024-09-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy",
        save_csv  = TRUE,
        out_dir   = temp_dir
      )
    )
    expect_true(any(grepl("CSV file has not been written", msgs)))
    expect_null(res)
    expect_false(dir.exists(temp_dir))
  })
})

# Test: input validation
test_that("invalid arguments raise informative errors", {
  expect_error(
    wisp_get_reflectance_data(time_from = "2024-09-01", time_to = "2024-09-01T14:00"),
    "time_from"
  )
  expect_error(
    wisp_get_reflectance_data(time_from = "2024-09-01T09:00", time_to = "2024-02-30T14:00"),
    "time_to"
  )
  expect_error(
    wisp_get_reflectance_data(
      time_from = "2024-09-01T09:00", time_to = "2024-09-01T14:00",
      station = "WISPstation012", userid = "dummy"
    ),
    "pwd"
  )
})

# Test: internal helpers
test_that(".wisp_wavelengths parses the units label of the API", {
  expect_equal(
    .wisp_wavelengths("[1/sr for wavelength [350..900] in 1nm steps]", 551),
    350:900
  )
  expect_equal(
    .wisp_wavelengths("[1/sr for wavelength [400..800] in 2nm steps]", 201),
    seq(400, 800, by = 2)
  )
  # default 350-900 nm if the label cannot be parsed
  expect_equal(.wisp_wavelengths(NA_character_, 551), 350:900)
  expect_error(.wisp_wavelengths("[1/sr for wavelength [350..900] in 1nm steps]", 500), "does not match")
})

test_that(".wisp_valid_rows identifies the measurements with a spectrum", {
  df <- data.frame(measurement.id = c("1", "-1", "3", "4"))
  df$level2.reflectance <- list(c("0.1", "0.2"), c("0.1", "0.2"), "None", NA_character_)
  expect_equal(.wisp_valid_rows(df), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(.wisp_valid_rows(df[0, ]), logical(0))
})

test_that("time_from, time_to, station, userid and pwd are required (no default)", {
  for (f in list(wisp_get_reflectance_data, wisp_get_reflectance_multi_data)) {
    required <- c("time_from", "time_to", "station", "userid", "pwd")
    defaults <- formals(f)[required]
    expect_true(all(vapply(defaults, function(d) identical(d, quote(expr = )), logical(1))))
  }
  # the error is raised before any request to the API
  expect_error(wisp_get_reflectance_data(time_to = "2024-08-01T14:00"), "time_from")
})

test_that("the example datasets have the structure of the download output", {
  for (d in list(wisp_example_data, wisp_example_multi_data)) {
    expect_s3_class(d, "tbl_df")
    expect_s3_class(d$measurement.date, "POSIXct")
    for (prefix in c("nm_", "ed_", "lu_", "ld_")) {
      expect_equal(grep(paste0("^", prefix), names(d), value = TRUE), paste0(prefix, 350:900))
    }
    expect_match(format(d$nm_550[1]), "1/sr", fixed = TRUE)
    expect_match(format(d$ed_550[1]), "W/(m^2*nm)", fixed = TRUE)
    expect_match(format(d$lu_550[1]), "W/(m^2*nm*sr)", fixed = TRUE)
    expect_match(format(d$ld_550[1]), "W/(m^2*nm*sr)", fixed = TRUE)
  }
  expect_equal(nrow(wisp_example_data), 21)
  expect_equal(nrow(wisp_example_multi_data), 60)
  expect_equal(
    sort(unique(as.Date(wisp_example_multi_data$measurement.date))),
    as.Date(c("2024-09-11", "2024-09-12", "2024-09-13"))
  )
  qc <- suppressMessages(wisp_qc_reflectance_data(wisp_example_data))
  expect_equal(nrow(qc), 4)
  qc_multi <- suppressMessages(wisp_qc_reflectance_data(wisp_example_multi_data))
  expect_equal(nrow(qc_multi), 14)
})


# The mock response of "mock_radiometry" is the one of "mock_ref_data" with
# synthetic irradiance and radiances added (not real measurements). The first
# measurement with reflectance has no radiometry ("None").
test_that("include_radiometry = TRUE adds the irradiance and radiances", {
  skip_on_cran()

  with_mock_dir("mock_radiometry", {
    res <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from          = "2024-08-01T09:00",
        time_to            = "2024-08-01T14:00",
        station            = "WISPstation012",
        userid             = "dummy",
        pwd                = "dummy",
        include_radiometry = TRUE
      )
    )
  })
  with_mock_dir("mock_ref_data", {
    res_default <- suppressWarnings(
      wisp_get_reflectance_data(
        time_from = "2024-08-01T09:00",
        time_to   = "2024-08-01T14:00",
        station   = "WISPstation012",
        userid    = "dummy",
        pwd       = "dummy"
      )
    )
  })

  # the default output has no radiometry
  expect_false(any(grepl("^(ed|lu|ld)_", names(res_default))))

  # one column per wavelength for each quantity, after the reflectance
  for (prefix in c("nm_", "ed_", "lu_", "ld_")) {
    expect_equal(grep(paste0("^", prefix), names(res), value = TRUE), paste0(prefix, 350:900))
  }
  expect_lt(match("nm_900", names(res)), match("ed_350", names(res)))

  # units
  expect_match(format(res$ed_350[1]), "W/(m^2*nm)", fixed = TRUE)
  expect_match(format(res$lu_350[1]), "W/(m^2*nm*sr)", fixed = TRUE)
  expect_match(format(res$ld_350[1]), "W/(m^2*nm*sr)", fixed = TRUE)

  # the reflectance and the other columns are the same as without radiometry
  expect_equal(res[names(res_default)], res_default)

  # values of a measurement with radiometry, NA without radiometry
  has_refl <- !is.na(as.numeric(res$nm_550))
  expect_true(all(is.na(as.numeric(res$ed_550[!has_refl]))))
  expect_equal(sum(is.na(as.numeric(res$ed_550[has_refl]))), 1)
  expect_equal(as.numeric(res$ed_350[has_refl][2]), 1)
  expect_equal(as.numeric(res$ld_900[has_refl][2]), 0.05 - 550 / 2e4)

  # QC and SR work with the radiometry columns, which are kept unchanged
  qc <- suppressMessages(wisp_qc_reflectance_data(res))
  if (!is.null(qc)) {
    expect_true(all(c("ed_350", "lu_900", "ld_550") %in% names(qc)))
    sr <- suppressMessages(wisp_sr_reflectance_data(qc))
    expect_equal(sr$ed_550, qc$ed_550)
  }
})

test_that("include_radiometry must be TRUE or FALSE", {
  expect_error(
    wisp_get_reflectance_data(
      time_from = "2024-08-01T09:00", time_to = "2024-08-01T14:00",
      station = "WISPstation012", userid = "dummy", pwd = "dummy",
      include_radiometry = "yes"
    ),
    "include_radiometry"
  )
})

test_that(".wisp_api_include requests the radiometry only if asked", {
  expect_false(grepl("ed.irradiance", .wisp_api_include()))
  expect_match(.wisp_api_include(TRUE), "level2.reflectance,ed.irradiance,lu.radiance,ld.radiance$")
})
