test_that("preview requires an existing HTML report", {
  report_directory <- withr::local_tempdir()
  missing_report <- file.path(report_directory, "missing.html")
  html_directory <- file.path(report_directory, "directory.html")
  csv_file <- file.path(report_directory, "findings.csv")
  dir.create(html_directory)
  writeLines("message", csv_file)

  expect_error(preview_validation_report(NA_character_), "path must be one nonempty string")
  expect_error(preview_validation_report(missing_report, browser = NA), "browser must be TRUE or FALSE")
  expect_error(preview_validation_report(missing_report), "Expected an existing HTML report")
  expect_error(preview_validation_report(html_directory), "Expected an existing HTML report")
  expect_error(preview_validation_report(csv_file), "Expected an existing HTML report")
})

test_that("preview starts on loopback and opens the requested report path", {
  skip_on_cran()
  skip_if_not_installed("servr")
  report_directory <- withr::local_tempdir()
  report_path <- file.path(report_directory, "Review #1 %20.html")
  writeLines("<title>Validation report</title>", report_path)

  output <- capture.output({
    preview <- preview_validation_report(report_path, browser = FALSE)
  }, type = "message")
  on.exit(preview$stop_server())
  expect_true("  VALIDATION REPORT PREVIEW" %in% output)
  expect_identical(grep("http://", output, value = TRUE), paste0("  ", preview$url))
  expect_identical(preview$host, "127.0.0.1")
  expect_match(preview$url, "/Review%20%231%20%2520.html", fixed = TRUE)
})

test_that("preview opens index.html from a report directory", {
  skip_on_cran()
  skip_if_not_installed("servr")
  report_directory <- withr::local_tempdir()
  writeLines("<title>Validation report</title>", file.path(report_directory, "index.html"))

  output <- capture.output({
    preview <- preview_validation_report(report_directory, browser = FALSE)
  }, type = "message")
  on.exit(preview$stop_server())
  expect_true("  VALIDATION REPORT PREVIEW" %in% output)
  expect_identical(grep("http://", output, value = TRUE), paste0("  ", preview$url))
  expect_match(preview$url, "/index.html$", perl = TRUE)
})
