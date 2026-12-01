library(testthat)

test_that("wisp_sr_reflectance_data: validation with real QC vs SR datasets", {
  skip_on_cran()
  
  # CSV upload with portable test_path
  path_qc <- testthat::test_path("reflectance_data_qc_20240914.csv")
  path_sr <- testthat::test_path("reflectance_data_sr_20240914.csv")
  
  skip_if_not(file.exists(path_qc) && file.exists(path_sr), 
              message = "Test CSV files not found in the directory")
  
  df_input_raw <- read.csv(path_qc, check.names = FALSE)
  df_expected_raw <- read.csv(path_sr, check.names = FALSE)
  
  df_input <- df_input_raw |> 
    dplyr::mutate(dplyr::across(dplyr::starts_with("nm_"), ~units::set_units(.x, "1/sr")))
  
  # Function execution
  suppressMessages({
    res <- wisp_sr_reflectance_data(df_input, save_csv = FALSE)
  })
  
  actual_matrix <- res |> 
    dplyr::select(dplyr::starts_with("nm_")) |> 
    dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric)) |> 
    as.matrix()
  
  expected_matrix <- df_expected_raw |> 
    dplyr::select(dplyr::starts_with("nm_")) |> 
    as.matrix()
  
  # Assertions
  expect_equal(dim(actual_matrix), dim(expected_matrix))
  expect_equal(actual_matrix, expected_matrix, tolerance = 1e-7)
  
  corrected_rows <- res$SR == "corrected"
  
  expect_true(all(!is.na(res$delta[corrected_rows])))
  expect_true(all(is.na(res$delta[!corrected_rows])))

  # units are kept after SR
  expect_s3_class(res$nm_550, "units")
  expect_s3_class(res$delta, "units")
  expect_match(format(res$delta[1]), "1/sr", fixed = TRUE)
  
  expect_equal(res$measurement.id, df_expected_raw$measurement.id)
})

test_that("wisp_sr_reflectance_data uses the 750-780 nm median for delta", {
  skip_on_cran()

  df_input <- suppressMessages(wisp_qc_reflectance_data(
    make_qc_test_data(1),
    calc_scatt = FALSE, calc_SPM = FALSE, calc_TUR = FALSE, calc_TSS = FALSE,
    calc_gons = FALSE, calc_gons740 = FALSE, calc_NDCI = FALSE,
    calc_mishra = FALSE, calc_dom_wave = FALSE, calc_OWT = FALSE
  ))
  # NIR without the 810 nm water feature (RHW < 0) -> delta is the median of
  # 750-780 nm (value at 765 nm); the high values between 781 and 799 nm must
  # not change it
  nm_cols <- grep("^nm_", names(df_input), value = TRUE)
  wl <- as.numeric(sub("nm_", "", nm_cols))
  for (i in which(wl >= 750 & wl <= 780)) {
    df_input[[nm_cols[i]]] <- units::set_units(0.001 + (wl[i] - 750) * 1e-5, "1/sr")
  }
  for (i in which(wl > 780 & wl < 800)) {
    df_input[[nm_cols[i]]] <- units::set_units(0.003, "1/sr")
  }
  for (i in which(wl >= 800)) {
    df_input[[nm_cols[i]]] <- units::set_units(0.001, "1/sr")
  }
  res <- suppressMessages(wisp_sr_reflectance_data(
    df_input,
    calc_scatt = FALSE, calc_SPM = FALSE, calc_TUR = FALSE, calc_TSS = FALSE,
    calc_gons = FALSE, calc_gons740 = FALSE, calc_NDCI = FALSE,
    calc_mishra = FALSE, calc_dom_wave = FALSE, calc_OWT = FALSE
  ))
  expect_equal(res$SR, "corrected")
  expect_equal(as.numeric(res$delta), 0.00115)
})

test_that("wisp_sr_reflectance_data with calc_OWT = FALSE drops all the OWT columns of QC", {
  skip_on_cran()

  path_qc <- testthat::test_path("reflectance_data_qc_20240914.csv")
  skip_if_not(file.exists(path_qc), message = "Test CSV file not found in the directory")

  df_input <- read.csv(path_qc, check.names = FALSE) |>
    dplyr::mutate(dplyr::across(dplyr::starts_with("nm_"), ~units::set_units(.x, "1/sr")))
  expect_true("OWT_description" %in% names(df_input))

  res <- suppressMessages(wisp_sr_reflectance_data(df_input, calc_OWT = FALSE))

  # the OWT description of QC would no longer match the corrected spectra
  expect_false(any(c("OWT_class", "OWT_description", "OWT_score", "OWT_z_dist") %in% names(res)))
})
