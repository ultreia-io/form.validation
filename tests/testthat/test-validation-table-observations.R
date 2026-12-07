test_that("row counts include blank lines in the supplied table", {
  definition <- form.model::form_definition(field_model("string", mandatory = FALSE))
  definition$sheets$Values$layout$start_row <- 2L
  model <- resolved_fixture_model(definition)
  plan <- create_validation_plan(model)
  data <- list(Values = matrix(c("Header", NA, "A", "", "B", NA), ncol = 1))
  result <- validate_data(plan, data, prepare_data = function(data) {
    data$Values[4, 1] <- "filled during preparation"
    data
  })
  expect_true(result$valid)
  expect_identical(result$findings$rule_id, "sheet/Values/row_count")
  expect_identical(result$findings$severity, "info")
  expect_identical(result$findings$value[[1]], 5L)
  expect_identical(result$findings$row, NA_integer_)
  frame <- validate_data(plan, list(Values = data.frame(value = data$Values[, 1])))
  expect_identical(frame$findings, result$findings)
  empty <- validate_data(plan, list(Values = matrix("Header", ncol = 1)))
  expect_true(empty$valid)
  expect_identical(empty$findings$value[[1]], 0L)
  expect_identical(empty$findings$severity, "info")
  blocked <- validate_data(plan, list())
  expect_false(any(blocked$findings$severity == "info"))
})
