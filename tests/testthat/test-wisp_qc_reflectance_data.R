library(testthat)

test_that("wisp_qc_reflectance_data: Full check (QC1-6, QA, QWIP, Bio-optics)", {
  skip_on_cran()
  
  df_test <- make_qc_test_data(10)
  
  # Causing QC failures
  df_test[2, "nm_400"] <- -0.001           
  df_test[3, "nm_840"] <- 0.10             
  df_test[4, "nm_550"] <- 0.20             
  df_test[5, "nm_350"] <- 0.10             
  cols_5 <- grep("^nm_(3[5-9][0-9]|4[0-9]{2}|500)$", colnames(df_test), value = TRUE)
  df_test[6, cols_5] <- as.list(seq(0.05, 0.01, length.out = length(cols_5)))
  df_test[7, "level2.quality"] <- "invalid" 
  qa_bands <- paste0("nm_", c(412, 443, 488, 510, 531, 547, 555, 667, 678))
  df_test[8, qa_bands] <- 0.00001
  df_test[9, "nm_665"] <- 0.5
  df_test[9, "nm_492"] <- 0.00001
  
  # Function execution
  suppressMessages({
    res <- wisp_qc_reflectance_data(
      data = df_test,
      maxPeak        = 0.05,
      maxPeak_blue   = 0.02,
      qa_threshold   = 0.5,
      qwip_threshold = 0.2,
      calc_scatt = TRUE,
      calc_SPM = TRUE,
      calc_TUR = TRUE,
      calc_TSS = TRUE,
      calc_gons = TRUE,
      calc_NDCI = TRUE,
      calc_dom_wave = TRUE,
      calc_OWT = TRUE,
      save_csv = FALSE
    )
  })
  
  # Assertions
  expect_false(is.null(res), info = "The Standard Spectral Signature has been removed! Check the QC parameters.")
  expect_s3_class(res, "tbl_df")
  expect_lt(nrow(res), 10)
  
  expected_cols <- c("QA_score", "QWIP_score", "NDCI", "OWT_class", "Jiang.TSS")
  expect_true(any(expected_cols %in% colnames(res)))
  
  expect_s3_class(res$nm_550, "units")
  expect_match(format(res$nm_550[1]), "1/sr", fixed = TRUE)

  expect_true(all(res$QC == "checked"))
})

test_that("wisp_qc_reflectance_data reports the correct reason for each removed spectrum", {
  skip_on_cran()

  df_test <- make_qc_test_data(6)
  df_test[2, "nm_400"] <- -0.001                # QC1 only
  df_test[3, "level2.quality"] <- "invalid"     # QC6 only
  df_test[4, "nm_665"] <- 0.000001              # NDI(492, 665) ~ -1 -> QWIP << -0.2
  df_test[5, "measurement.date"] <- df_test$measurement.date[1]  # duplicated date

  msgs <- capture_messages(
    res <- wisp_qc_reflectance_data(
      data = df_test,
      calc_scatt = FALSE, calc_SPM = FALSE, calc_TUR = FALSE, calc_TSS = FALSE,
      calc_gons = FALSE, calc_gons740 = FALSE, calc_NDCI = FALSE,
      calc_mishra = FALSE, calc_dom_wave = FALSE, calc_OWT = FALSE
    )
  )
  removed <- grep("has been removed thanks to", msgs, value = TRUE)

  # QA and QWIP are not added to spectra already removed by QC1-QC6
  expect_length(removed, 3)
  expect_match(removed[1], "10:01:00 has been removed thanks to: QC1\n", fixed = TRUE)
  expect_match(removed[2], "10:02:00 has been removed thanks to: QC6\n", fixed = TRUE)
  # negative QWIP scores beyond the threshold are removed (absolute value)
  expect_match(removed[3], "10:03:00 has been removed thanks to: QWIP\n", fixed = TRUE)

  # rows are identified by position: the spectrum with a duplicated date is kept
  expect_equal(nrow(res), 3)
  expect_true(all(abs(res$QWIP_score) <= 0.2))
})

test_that("calc_mishra works without calc_NDCI", {
  skip_on_cran()

  # raw data, without the columns of previous calculations
  df_test <- make_qc_test_data(3) |>
    dplyr::select(-NDCI, -Mishra.CHL)

  res <- suppressMessages(
    wisp_qc_reflectance_data(
      data = df_test,
      calc_NDCI = FALSE,
      calc_mishra = TRUE
    )
  )
  expect_false("NDCI" %in% names(res))
  expect_true("Mishra.CHL" %in% names(res))
  expect_false(anyNA(res$Mishra.CHL))
  # same values as when NDCI is computed
  res_ndci <- suppressMessages(wisp_qc_reflectance_data(df_test))
  expect_equal(res$Mishra.CHL, res_ndci$Mishra.CHL)

  # an NDCI column already present is not used when calc_NDCI = FALSE
  df_old_ndci <- make_qc_test_data(3)
  df_old_ndci$NDCI <- 0.9
  res_old <- suppressMessages(
    wisp_qc_reflectance_data(df_old_ndci, calc_NDCI = FALSE, calc_mishra = TRUE)
  )
  expect_equal(res_old$Mishra.CHL, res_ndci$Mishra.CHL)
})

test_that("the bio-optical algorithms do not fail on spectra with missing bands", {
  skip_on_cran()

  df_test <- suppressMessages(wisp_qc_reflectance_data(
    make_qc_test_data(2),
    calc_scatt = FALSE, calc_SPM = FALSE, calc_TUR = FALSE, calc_TSS = FALSE,
    calc_gons = FALSE, calc_gons740 = FALSE, calc_NDCI = FALSE,
    calc_mishra = FALSE, calc_dom_wave = FALSE, calc_OWT = FALSE
  ))
  nm_cols <- grep("^nm_", names(df_test), value = TRUE)
  for (col in nm_cols) df_test[[col]][2] <- units::set_units(NA_real_, "1/sr")

  res <- wisp_calc_scatt(df_test)
  res <- wisp_calc_Novoa_SPM(res)
  res <- wisp_calc_Novoa_TUR(res)
  res <- wisp_calc_Jiang_TSS(res)
  res <- wisp_calc_dom_wave(res)
  res <- wisp_calc_OWT_class(res)

  expect_equal(nrow(res), 2)
  for (col in c("scattering.peak", "Novoa.SPM", "Novoa.TUR", "Jiang.TSS", "hue_angle", "OWT_class")) {
    expect_false(is.na(res[[col]][1]), info = col)
    expect_true(is.na(res[[col]][2]), info = col)
  }
})

test_that(".wisp_qwip_score keeps the sign of the QWIP score", {
  wave <- 350:900
  spec <- matrix(0.01, nrow = 2, ncol = length(wave))
  spec[1, wave == 665] <- 0.000001   # NDI ~ -1
  spec[2, wave == 492] <- 0.000001   # NDI ~ +1
  qwip <- .wisp_qwip_score(spec, wave)
  expect_lt(qwip[1], 0)
  expect_gt(qwip[2], 0)
})