test_that("explicit conversion preserves values outside the declared policy", {
  model <- field_model("string")
  values <- list(FALSE, 42, "001", " spaced ", "", NA_character_, NULL)
  data <- list(Values = data.frame(value = I(values)))
  result <- convert_form_field_values(data, model)
  expect_identical(unclass(result$Values$value), list("FALSE", "42", "001", " spaced ", "", NA_character_, NULL))
  expect_identical(data$Values$value[[1]], FALSE)
  expect_identical(convert_form_field_values(list(Values = matrix(FALSE, 1, 1)), model)$Values[[1]][[1]], "FALSE")
  expect_identical(dim(result$Values), dim(data$Values))
  expect_error(convert_form_field_values(list(Values = 1), model), "data frame or matrix")
})

test_that("date conversion retains time components and skips preambles", {
  definition <- form.model::form_definition(field_model("date", mandatory = FALSE))
  definition$sheets$Values$layout$start_row <- 2L
  model <- resolved_fixture_model(definition)
  midnight <- as.POSIXct("2024-01-01", tz = "UTC")
  values <- list(midnight, midnight, midnight + 3600, NA_real_, "2024-01-02")
  data <- list(Values = data.frame(value = I(values)))
  result <- convert_form_field_values(data, model)$Values$value
  expect_identical(result[[1]], midnight)
  expect_identical(result[[2]], as.Date("2024-01-01"))
  expect_identical(result[3:5], data$Values$value[3:5])
  plan <- create_validation_plan(model)
  expect_identical(declared_findings(validate_data(plan, data))$row, c(2L, 3L))
  prepared <- validate_data(plan, data, prepare_data = function(data) convert_form_field_values(data, model))
  expect_identical(declared_findings(prepared)$row, 3L)
})

convert_test_values <- function(type, values) {
  data <- list(Values = data.frame(value = values))
  convert_form_field_values(data, field_model(type))$Values$value
}

test_that("boolean and numeric text is converted only when representable", {
  expect_identical(convert_test_values("boolean", c("yes", "n", "maybe")),
                   list(TRUE, FALSE, "maybe"))
  expect_identical(convert_test_values("number", c("-.25e2", "1e999", "1e-999", "0e-999")),
                   list(-25, "1e999", "1e-999", 0))
  expect_identical(convert_test_values("integer", c("+42", "1.5", "9007199254740992")),
                   list(42, "1.5", "9007199254740992"))
})

test_that("calendar conversion respects date order and leap days", {
  expect_identical(convert_test_values("date", c("3/4/2024", "2024.2.29", "29/2/2023")),
                   list("2024-04-03", "2024-02-29", "29/2/2023"))
})

test_that("datetime conversion applies UTC offsets and preserves fractional seconds", {
  expect_identical(convert_test_values("datetime", c("2024-01-01T00:30+01:00",
                                                     "2024-01-01T23:30-02:00")),
                   list("2023-12-31T23:30:00Z", "2024-01-02T01:30:00Z"))
  fraction <- convert_test_values("datetime", "2024-01-01T12:00:00.25Z")[[1]]
  expect_equal(fraction, as.POSIXct("2024-01-01 12:00:00", tz = "UTC") + 0.25)
  invalid <- c("2024-01-01T12:00", "9999-12-31T23:30-02:00", "2023-02-29T12:00Z", "2024-01-01T12:00-00:00",
               "2024-01-01T12:00+14:01", "2024-01-01T12:00+00:60")
  expect_identical(convert_test_values("datetime", invalid), as.list(invalid))
})

test_that("missing-value tokens match whole cells with the requested case policy", {
  model <- field_model("string")
  data <- list(Values = data.frame(value = c("missing", "Missing", " missing")))
  exact <- convert_form_field_values(data, model, na_strings = "Missing")
  expect_identical(exact$Values$value, list("missing", NA_character_, " missing"))

  tokens <- function(field) {
    expect_identical(field$id, "Values.value")
    "Missing"
  }
  folded <- convert_form_field_values(data, model, na_strings = tokens, na_ignore_case = TRUE)
  expect_identical(folded$Values$value, list(NA_character_, NA_character_, " missing"))
  expect_error(convert_form_field_values(data, model, na_ignore_case = NA), "na_ignore_case")
  expect_error(convert_form_field_values(data, model, na_strings = NA_character_), "na_strings")
  expect_error(convert_form_field_values(data, model, na_strings = function(field) 1),
               "Missing-value tokens.*Values.value")
})

test_that("conversion leaves grids unchanged when declared cells are absent", {
  model <- field_model("integer")
  for (data in list(list(Other = data.frame(value = "42")),
                    list(Values = data.frame(row.names = 1L)),
                    list(Values = data.frame(value = character())))) {
    expect_identical(convert_form_field_values(data, model), data)
  }
})
