test_that("prep.csv skips stations with only NAs and processes remaining stations", {
  tmp <- tempfile("climodr_prep_test_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  envrmt <- list(
    path_tabular = file.path(tmp, "input", "tabular"),
    path_tworkflow = file.path(tmp, "workflow", "tworkflow")
  )
  dir.create(envrmt$path_tabular, recursive = TRUE)
  dir.create(envrmt$path_tworkflow, recursive = TRUE)

  station_ok <- data.frame(
    plotID = c("S1", "S1"),
    datetime = c("2017-07-01T00", "2017-07-01T01"),
    Ta_200 = c(10.0, 20.0),
    stringsAsFactors = FALSE
  )
  station_partial_na <- data.frame(
    plotID = c("S2", "S2"),
    datetime = c("2017-07-01T00", "2017-07-01T01"),
    Ta_200 = c(12.0, NA_real_),
    stringsAsFactors = FALSE
  )
  station_all_na <- data.frame(
    plotID = c("S3", "S3"),
    datetime = c("2017-07-01T00", "2017-07-01T01"),
    Ta_200 = c(NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )

  utils::write.csv(station_ok, file.path(envrmt$path_tabular, "Station_S1.csv"), row.names = FALSE)
  utils::write.csv(station_partial_na, file.path(envrmt$path_tabular, "Station_S2.csv"), row.names = FALSE)
  utils::write.csv(station_all_na, file.path(envrmt$path_tabular, "Station_S3.csv"), row.names = FALSE)

  expect_warning(
    expect_message(
      prep.csv(envrmt = envrmt, method = "proc", save_output = TRUE),
      "Removed NAs from 2 stations"
    ),
    "Skipping Station_S3.csv"
  )

  out_files <- sort(list.files(envrmt$path_tworkflow, pattern = "_no_NAs\\.csv$"))
  expect_equal(out_files, c("S1_no_NAs.csv", "S2_no_NAs.csv"))

  s2_out <- utils::read.csv(file.path(envrmt$path_tworkflow, "S2_no_NAs.csv"))
  expect_equal(nrow(s2_out), 2L)
  expect_false(anyNA(s2_out))

  monthly <- proc.csv(envrmt = envrmt, method = "monthly", rbind = TRUE, save_output = FALSE)
  expect_equal(sort(monthly$plot), c("S1", "S2"))
})

test_that("prep.csv skips completely NA rows, empty CSVs, and empty directories", {
  tmp <- tempfile("climodr_prep_empty_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  envrmt <- list(
    path_tabular = file.path(tmp, "input", "tabular"),
    path_tworkflow = file.path(tmp, "workflow", "tworkflow")
  )
  dir.create(envrmt$path_tabular, recursive = TRUE)
  dir.create(envrmt$path_tworkflow, recursive = TRUE)

  expect_message(
    prep.csv(envrmt = envrmt, method = "proc", save_output = TRUE),
    "Removed NAs from 0 stations"
  )

  all_na_rows <- data.frame(
    plotID = c(NA, NA),
    datetime = c(NA, NA),
    Ta_200 = c(NA, NA)
  )
  empty_rows <- data.frame(
    plotID = character(0),
    datetime = character(0),
    Ta_200 = numeric(0)
  )
  utils::write.csv(all_na_rows, file.path(envrmt$path_tabular, "Station_AllNA.csv"), row.names = FALSE)
  utils::write.csv(empty_rows, file.path(envrmt$path_tabular, "Station_Empty.csv"), row.names = FALSE)

  warnings_seen <- character(0)
  withCallingHandlers(
    expect_message(
      prep.csv(envrmt = envrmt, method = "proc", save_output = TRUE),
      "Removed NAs from 0 stations"
    ),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings_seen, 2L)
  expect_true(any(grepl("Station_AllNA\\.csv", warnings_seen)))
  expect_true(any(grepl("Station_Empty\\.csv", warnings_seen)))
  expect_equal(list.files(envrmt$path_tworkflow), character(0))
})
