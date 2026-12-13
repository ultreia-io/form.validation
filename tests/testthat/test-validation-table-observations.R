test_that("the engine reports populated rows and warns for empty tables", {
  definition <- form.model::form_definition(field_model("string", mandatory = FALSE))
  definition$sheets$Values$layout$start_row <- 2L
  model <- resolved_fixture_model(definition)
  plan <- create_validation_plan(model)
  data <- list(Values = matrix(c("Header", NA, "A", "", "B", NA), ncol = 1))
  result <- validate_data(plan, data)
  expect_true(result$valid)
  expect_identical(result$findings$rule_id, "Values/row_count")
  expect_identical(result$findings$severity, "info")
  expect_equal(result$findings$value[[1L]], 2L)
  expect_identical(result$findings$row, NA_integer_)
  expect_false("Values/row_count" %in% result$execution$rule_id)
  frame <- validate_data(plan, list(Values = data.frame(value = data$Values[, 1])))
  expect_identical(frame$findings, result$findings)

  prepared <- validate_data(plan, data, prepare_data = function(data) {
    data$Values[4, 1] <- "filled during preparation"
    data
  })
  expect_equal(prepared$findings$value[[1L]], 3L)

  for (values in list("Header", c("Header", NA, ""))) {
    empty <- validate_data(plan, list(Values = matrix(values, ncol = 1)))
    expect_true(empty$valid)
    expect_equal(empty$findings$value[[1L]], 0L)
    expect_identical(empty$findings$severity, "warning")
    expect_identical(prepare_validation_report_data(empty, model)$tables$details$stage, "Content")
  }

  blocked <- validate_data(plan, list())
  expect_false("Values/row_count" %in% blocked$findings$rule_id)
  disabled <- validate_data(plan, data, config = list(report_row_counts = FALSE))
  expect_equal(nrow(disabled$findings), 0L)
  expect_error(validate_data(plan, data, config = list(report_row_counts = NA)),
    "report_row_counts must be TRUE or FALSE", fixed = TRUE)
})

test_that("row counts use every declared field and include zero and false", {
  plan <- create_validation_plan(fixture_model())
  data <- fixture_data()
  data$Observations[] <- NA
  data$Observations$amount[1] <- 0
  data$Observations$unit <- c(NA, FALSE)
  result <- validate_data(plan, data)
  counts <- result$findings[result$findings$rule_id == "Observations/row_count", ]
  expect_equal(counts$value[[1L]], 2L)
})

test_that("row_count is rejected as a generated rule", {
  model <- fixture_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  lines <- readLines(path)
  writeLines(append(lines, "    Observations/row_count: {severity: info}",
    after = match("  content:", lines)), path)
  expect_error(read_validation_plan_from_rulesets(path, model),
    "Unknown generated rule: Observations/row_count", fixed = TRUE)
})
