testthat::test_that("safety_02 produces expected results", {
  # Synthetic test data
  test_data <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    epatient_15 = c(34, 5, 45, 2, 60), # Ages
    epatient_16 = c("Years", "Years", "Years", "Months", "Years"),
    eresponse_05 = rep(2205001, 5),
    edisposition_18 = rep(4218015, 5),
    edisposition_28 = rep(4228001, 5),
    edisposition_30 = rep(4230001, 5)
  )

  # Run function
  result <- suppressWarnings(safety_02(
    df = test_data,
    erecord_01_col = erecord_01,
    incident_date_col = NULL,
    patient_DOB_col = NULL,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30,
    confidence_interval = TRUE
  ))

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "pop",
      "numerator",
      "denominator",
      "prop",
      "prop_label",
      "lower_ci",
      "upper_ci"
    ) %in%
      names(result)
  ))

  # should throw a warning due to small counts
  testthat::expect_warning(safety_02(
    df = test_data,
    erecord_01_col = erecord_01,
    incident_date_col = NULL,
    patient_DOB_col = NULL,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30,
    confidence_interval = TRUE
  ))

  # Run function
  result <- safety_02(
    df = test_data,
    erecord_01_col = erecord_01,
    incident_date_col = NULL,
    patient_DOB_col = NULL,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30
  )

  # Check structure
  testthat::expect_s3_class(result, "data.frame")
  testthat::expect_true(all(
    c("measure", "pop", "numerator", "denominator", "prop", "prop_label") %in%
      names(result)
  ))

  # Check calculations
  testthat::expect_equal(sum(result$numerator), 9)
  testthat::expect_equal(sum(result$denominator), 9)
  testthat::expect_equal(result$prop[result$pop == "All"], 1)
  testthat::expect_equal(nrow(result), 3)

  # create tables to test correct functioning
  patient_table <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    incident_date = as.Date(c(
      "2025-01-01",
      "2025-01-05",
      "2025-02-01",
      "2025-01-01",
      "2025-06-01"
    )),
    patient_dob = as.Date(c(
      "2000-01-01",
      "2020-01-01",
      "2023-02-01",
      "2023-01-01",
      "1970-06-01"
    )),
    epatient_15 = c(25, 5, 2, 2, 55), # Ages
    epatient_16 = c("Years", "Years", "Years", "Years", "Years")
  )

  response_table <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    eresponse_05 = rep(2205001, 5)
  )

  disposition_table <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    edisposition_18 = rep(4218015, 5),
    edisposition_28 = rep(4228001, 5),
    edisposition_30 = rep(4230001, 5)
  )

  # test the success of the function

  result_2 <- safety_02(
    patient_scene_table = patient_table,
    response_table = response_table,
    disposition_table = disposition_table,
    erecord_01_col = erecord_01,
    incident_date_col = incident_date,
    patient_DOB_col = patient_dob,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30
  )

  # Check calculations
  testthat::expect_equal(sum(result_2$numerator), 10)
  testthat::expect_equal(sum(result_2$denominator), 10)
  testthat::expect_equal(result_2$prop[result_2$pop == "All"], 1)
  testthat::expect_equal(nrow(result_2), 3)
})

testthat::test_that("safety_02 handles missing data correctly", {
  # Synthetic test data
  missing_data <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    epatient_15 = c(34, 5, 45, 2, 60), # Ages
    epatient_16 = c("Years", "Years", "Years", "Months", "Years"),
    eresponse_05 = rep(2205001, 5),
    edisposition_18 = c(rep(4218015, 3), NA_integer_, NA_integer_),
    edisposition_28 = c(rep(4228001, 3), NA_integer_, NA_integer_),
    edisposition_30 = c(rep(4230001, 3), NA_integer_, NA_integer_)
  )

  result <- safety_02(
    df = missing_data,
    erecord_01_col = erecord_01,
    incident_date_col = NULL,
    patient_DOB_col = NULL,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30
  )

  testthat::expect_true(nrow(result) > 0)
  testthat::expect_true(all(!is.na(result$denominator)))
})

testthat::test_that("safety_02 returns empty result for non-matching criteria", {
  # Synthetic test data
  non_matching_data <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    epatient_15 = c(34, 5, 45, 2, 60), # Ages
    epatient_16 = c("Years", "Years", "Years", "Months", "Years"),
    eresponse_05 = rep(2205001, 5),
    edisposition_18 = rep(4218015, 5),
    edisposition_28 = rep(4228001, 5),
    edisposition_30 = rep("car ride", 5)
  )

  result <- safety_02(
    df = non_matching_data,
    erecord_01_col = erecord_01,
    incident_date_col = NULL,
    patient_DOB_col = NULL,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    edisposition_18_col = edisposition_18,
    edisposition_28_col = edisposition_28,
    transport_disposition_col = edisposition_30
  )

  testthat::expect_equal(sum(result$denominator), 0)
})

testthat::test_that("safety_02 errors when deprecated transport_disposition_cols is used", {
  test_data <- tibble::tibble(
    erecord_01 = "R1",
    epatient_15 = 30,
    epatient_16 = "Years",
    eresponse_05 = 2205001,
    edisposition_18 = 4218015,
    edisposition_28 = 4228001,
    edisposition_30 = 4230001
  )

  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30,

      # deprecated argument
      transport_disposition_cols = "DATA"
    ),
    class = "lifecycle_error_deprecated"
  )
})

testthat::test_that("safety_02 errors when both df and tables are supplied", {
  test_data <- tibble::tibble(
    erecord_01 = "R1",
    epatient_15 = 30,
    epatient_16 = "Years",
    eresponse_05 = 2205001,
    edisposition_18 = 4218015,
    edisposition_28 = 4228001,
    edisposition_30 = 4230001
  )

  patient_table <- tibble::tibble(
    erecord_01 = "R1",
    incident_date = Sys.Date(),
    patient_dob = as.Date("1990-01-01"),
    epatient_15 = 30,
    epatient_16 = "Years"
  )

  response_table <- tibble::tibble(
    erecord_01 = "R1",
    eresponse_05 = 2205001
  )

  disposition_table <- tibble::tibble(
    erecord_01 = "R1",
    edisposition_18 = 4218015,
    edisposition_28 = 4228001,
    edisposition_30 = 4230001
  )

  testthat::expect_error(
    safety_02(
      df = test_data,
      patient_scene_table = patient_table,
      response_table = response_table,
      disposition_table = disposition_table,
      erecord_01_col = erecord_01,
      incident_date_col = incident_date,
      patient_DOB_col = patient_dob,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    "will only work by passing"
  )
})

testthat::test_that("safety_02 errors when neither df nor tables are supplied", {
  testthat::expect_error(
    safety_02(
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    "will only work by passing"
  )
})

testthat::test_that("safety_02 errors when any required *_col argument is omitted", {
  test_data <- tibble::tibble(
    erecord_01 = "R1",
    epatient_15 = 30,
    epatient_16 = "Years",
    eresponse_05 = 2205001,
    edisposition_18 = 4218015,
    edisposition_28 = 4228001,
    edisposition_30 = 4230001
  )

  common_error <-
    "One or more of the \\*_col arguments is missing"

  # erecord_01_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # epatient_15_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # epatient_16_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # eresponse_05_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # edisposition_18_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_28_col = edisposition_28,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # edisposition_28_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      transport_disposition_col = edisposition_30
    ),
    common_error
  )

  # transport_disposition_col
  testthat::expect_error(
    safety_02(
      df = test_data,
      erecord_01_col = erecord_01,
      incident_date_col = NULL,
      patient_DOB_col = NULL,
      epatient_15_col = epatient_15,
      epatient_16_col = epatient_16,
      eresponse_05_col = eresponse_05,
      edisposition_18_col = edisposition_18,
      edisposition_28_col = edisposition_28
    ),
    common_error
  )
})
