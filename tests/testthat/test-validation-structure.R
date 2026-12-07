test_that("valid data returns informational findings and model identity", {
  result <- validate_fixture()
  expect_s3_class(result, "validation_result")
  expect_identical(result$status, "valid")
  expect_true(result$valid)
  expect_true(result$complete)
  expect_identical(result$findings$severity, "info")
  expect_true(is.list(result$findings$value))
  expect_identical(result$model$form$id, "fixture")
  expect_output(print(result), "valid")
})

test_that("sheet presence, order, dimensions, are checked and extra sheets are ignored", {
  empty <- validate_fixture(list())
  expect_identical(empty$findings$rule_id, c("sheet/Cover/present", "sheet/Observations/present"))
  data <- fixture_data()
  result <- validate_fixture(data[2])
  expect_identical(result$status, "invalid")
  expect_true(result$complete)
  expect_identical(result$findings$rule_id, "sheet/Cover/present")
  expect_identical(result$execution$status[result$execution$rule_id == "field/Cover.title/type"], "skipped")
  expect_identical(validate_fixture(data[2:1])$findings$rule_id, c("sheet/Cover/position", "sheet/Observations/position"))
  data$Cover <- matrix("Example", 2, 3)
  expect_true(validate_fixture(data)$valid)
  data <- fixture_data()
  data <- append(data, list(Extra = matrix(1)), after = 1L)
  expect_true(validate_fixture(data)$valid)
})

test_that("multi-row preambles are ignored and data retains physical coordinates", {
  d <- fixture_definition()
  d$sheets$Observations$layout$start_row <- 3L
  data <- fixture_data()
  grid <- matrix(vector("list", 12), nrow = 3, ncol = 4)
  grid[1, ] <- list("First heading", "", "Merged heading", NULL)
  grid[2, ] <- list("Different label", "Units", NULL, "Notes")
  grid[3, ] <- list("S01", 2, "cm", "north")
  data$Observations <- grid
  model <- resolved_fixture_model(d)
  expect_true(validate_fixture(data, model = model)$valid)
  data$Observations[1:2, ] <- rep(list("Arbitrary preamble"), 8)
  expect_true(validate_fixture(data, model = model)$valid)
  data$Observations[[3, 2]] <- -1
  finding <- declared_findings(validate_fixture(data, model = model))
  expect_identical(finding$rule_id, "field/Observations.amount/minimum")
  expect_identical(finding$row, 3L)
  expect_identical(finding$column, 2L)
  expect_identical(finding$value[[1]], -1)
  expect_identical(finding$source, "submission.xlsx")
  data$Observations <- grid[1, , drop = FALSE]
  result <- validate_fixture(data, model = model)
  expect_true(result$structure_passed)
  expect_true(result$valid)
})

test_that("mandatory fields require a filled value", {
  data <- fixture_data()
  data$Cover <- matrix(NA_character_, 1, 1)
  expect_identical(declared_findings(validate_fixture(data))$rule_id, "field/Cover.title/mandatory")
  data$Cover <- matrix(character(), 0, 1)
  result <- validate_fixture(data)
  expect_false(result$structure_passed)
  expect_identical(result$findings$rule_id, "sheet/Cover/minimum_row_count")
  data$Cover <- matrix("", 1, 1)
  expect_true(validate_fixture(data)$valid)
  expect_identical(declared_findings(validate_fixture(data, config = list(blank_strings = TRUE)))$rule_id,
                   "field/Cover.title/mandatory")
  data$Observations <- data$Observations[FALSE, ]
  expect_true(validate_fixture(data, references = list())$valid)
})

test_that("all structure finishes before fields and business, and alone gates content", {
  calls <- 0L
  callback <- create_validation_rule("business/counter", function(...) { calls <<- calls + 1L; NULL })
  plan <- create_validation_plan(fixture_model(), list(callback))
  expect_identical(names(plan$rulesets), c("structure", "fields"))
  expect_identical(tail(plan$rulesets$fields, 1), "business/counter")
  stages <- vapply(plan$rules, `[[`, character(1), "stage")
  expect_identical(unique(stages), c("structure", "fields"))
  data <- fixture_data()
  data$Observations <- data$Observations[, 1:3]
  result <- validate_data(plan, data)
  expect_identical(result$findings$rule_id, "sheet/Observations/column_count")
  expect_identical(result$findings$message, "Expected column count: 4; found: 3")
  expect_true(all(result$execution$status[stages != "structure"] == "skipped"))
  expect_identical(calls, 0L)
  data <- fixture_data()
  data$Observations$amount[[1]] <- -1
  result <- validate_data(plan, data)
  expect_identical(result$status, "incomplete")
  expect_identical(calls, 1L)
})

test_that("failed or incomplete structural execution never invokes callbacks", {
  calls <- 0L
  callback <- create_validation_rule("business/counter", function(...) { calls <<- calls + 1L; NULL })
  original <- form.validation:::run_generated_structure_check
  for (problem in c("incomplete", "failed")) {
    local_mocked_bindings(run_generated_structure_check = function(rule, context) {
      if (rule$id == "sheet/Cover/present") {
        if (problem == "incomplete") signal_validation_incomplete("Structure unavailable")
        stop("Structure failed")
      }
      original(rule, context)
    }, .package = "form.validation")
    result <- validate_data(create_validation_plan(fixture_model(), list(callback)), fixture_data())
    expect_identical(result$status, problem)
    expect_identical(calls, 0L)
    expect_identical(result$execution$status[result$execution$rule_id == "sheet/Observations/column_count"], "completed")
    expect_true(all(result$execution$status[grepl("^(field/|business/)", result$execution$rule_id)] == "skipped"))
  }
})

test_that("A1 cell locations retain physical finding coordinates", {
  d <- fixture_definition()
  d$sheets$Cover$fields$title$location <- "AA2"
  data <- fixture_data()
  data$Cover <- matrix(vector("list", 54), 2, 27)
  data$Cover[[2, 27]] <- 42
  result <- validate_fixture(data, model = resolved_fixture_model(d))
  expect_identical(declared_findings(result)$rule_id, "field/Cover.title/type")
  expect_identical(declared_findings(result)$row, 2L)
  expect_identical(declared_findings(result)$column, 27L)
  expect_identical(declared_findings(result)$value[[1]], 42)
})

test_that("fixed-cell height and width each have their own inclusive minimum", {
  d <- fixture_definition()
  d$sheets$Cover$fields$title$location <- "AB3"
  plan <- create_validation_plan(resolved_fixture_model(d))
  for (size in list(c(2L, 28L), c(3L, 27L), c(2L, 27L), c(3L, 28L), c(4L, 29L))) {
    data <- fixture_data()
    data$Cover <- matrix("filled", size[1L], size[2L])
    result <- validate_data(plan, data, fixture_references())
    expected <- c(if (size[1L] < 3L) "sheet/Cover/minimum_row_count",
      if (size[2L] < 28L) "sheet/Cover/minimum_column_count")
    expect_identical(result$structure_passed, !length(expected))
    expect_identical(declared_findings(result)$rule_id, as.character(expected))
  }
})
