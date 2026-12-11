test_that("workbook reading preserves positions and mixed types", {
  skip_if_not_installed("readxl"); skip_if_not_installed("openxlsx")
  path <- tempfile(fileext = ".xlsx"); on.exit(unlink(path))
  wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "Second"); openxlsx::addWorksheet(wb, "First")
  openxlsx::writeData(wb, "Second", "001", startRow = 2, startCol = 2, colNames = FALSE)
  openxlsx::writeData(wb, "Second", 12, startRow = 3, startCol = 2, colNames = FALSE)
  openxlsx::writeData(wb, "Second", " NA ", startRow = 4, startCol = 2, colNames = FALSE)
  openxlsx::writeData(wb, "First", TRUE, colNames = FALSE)
  openxlsx::saveWorkbook(wb, path)
  stages <- character()
  data <- read_workbook_cells(path, function(stage, expression) {
    stages <<- c(stages, stage)
    force(expression)
  })
  expect_identical(stages, c("read.sheets", "read.worksheets"))
  expect_identical(names(data), c("Second", "First"))
  expect_identical(dim(data$Second), c(4L, 2L))
  expect_identical(data$Second[[2]][[2]], "001")
  expect_identical(data$Second[[2]][[3]], 12)
  expect_identical(data$Second[[2]][[4]], " NA ")
  expect_true(is.na(data$Second[[1]][[1]]))
  expect_true(data$First[[1]][[1]])
})

test_that("reading uses cached formula values and treats Excel errors as missing", {
  workbook_path <- test_path("fixtures", "stored-values.xlsx")
  workbook_checksum <- tools::md5sum(workbook_path)
  workbook_data <- read_workbook_cells(workbook_path)
  expect_identical(workbook_data$Values[[1]][[2]], 42)
  expect_true(is.na(workbook_data$Values[[1]][[3]]))
  expect_true(is.na(workbook_data$Values[[1]][[4]]))
  expect_identical(workbook_data$Values[[1]][[5]], "tail")
  expect_identical(tools::md5sum(workbook_path), workbook_checksum)
})

test_that("Excel dates are prepared only through the explicit conversion policy", {
  skip_if_not_installed("readxl"); skip_if_not_installed("openxlsx")
  path <- tempfile(fileext = ".xlsx"); on.exit(unlink(path))
  wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "Values")
  openxlsx::writeData(wb, "Values", as.Date("2023-01-02"), startRow = 1, colNames = FALSE)
  openxlsx::writeData(wb, "Values", as.POSIXct("2023-01-02 12:00:00", tz = "UTC"),
                      startRow = 2, colNames = FALSE)
  openxlsx::saveWorkbook(wb, path)
  raw <- read_workbook_cells(path)
  expect_s3_class(raw$Values[[1]][[1]], "POSIXct")
  data <- convert_form_field_values(raw, field_model("date"))
  expect_identical(data$Values[[1]][[1]], as.Date("2023-01-02"))
  expect_s3_class(data$Values[[1]][[2]], "POSIXct")
  expect_identical(format(data$Values[[1]][[2]], "%H:%M", tz = "UTC"), "12:00")
})

test_that("an unreadable workbook records the read failure and skips every planned rule", {
  plan <- create_validation_plan(field_model("string"))
  result <- validate_workbook("missing.xlsx", plan, source = "batch/missing.xlsx",
                              reader = function(path, timed) stop("Cannot read ", path),
                              log = function(...) NULL)
  expect_identical(result$status, "failed")
  expect_false(result$complete)
  expect_false(result$structure_passed)
  expect_identical(result$source, "batch/missing.xlsx")
  expect_equal(nrow(result$findings), 0L)
  expect_identical(result$execution$rule_id[1], "input/read")
  expect_identical(result$execution$status[1], "failed")
  expect_identical(result$execution$message[1], "Cannot read batch/missing.xlsx")
  expect_identical(result$execution$rule_id[-1], unname(vapply(plan$rules, "[[", "", "id")))
  expect_true(all(result$execution$status[-1] == "skipped"))
})

test_that("workbook entry points reject invalid options before reading input", {
  path <- "unused.xlsx"
  expect_error(read_workbook_cells(path, timed = FALSE), "timed must be a function")
  expect_error(read_workbook_cells(path, trim_ws = NA), "trim_ws")
  expect_error(validate_workbook(path, plan = list()), "validation_plan")
  plan <- create_validation_plan(field_model("integer"))
  expect_error(validate_workbook(path, plan, prepare_data = TRUE), "Invalid reader")
})

test_that("workbook validation can use raw values and skips conversion after structural failure", {
  plan <- create_validation_plan(field_model("integer"))
  raw <- validate_workbook("values.xlsx", plan, prepare_data = NULL,
                           reader = function(path, timed) list(Values = data.frame(value = "42")),
                           log = function(...) NULL)
  expect_true(raw$structure_passed)
  expect_true("Values/value/type_integer" %in% raw$findings$rule_id)

  messages <- character()
  wrong_sheet <- validate_workbook("values.xlsx", plan,
    reader = function(path, timed) list(Other = data.frame(value = "42")),
    prepare_data = function(data, model) stop("Unexpected conversion"),
    log = function(message) messages <<- c(messages, message))
  expect_false(wrong_sheet$structure_passed)
  expect_true(any(grepl("conversion=skipped", messages, fixed = TRUE)))
})
