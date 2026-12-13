# Build a small table with two grouping components and a numbered text field.
# @param type Declared sequence field type.
# @param start First expected number in each group.
# @return A checked synthetic form model.
sequence_model <- function(type = "string", start = 1L) {
  resolved_fixture_model(list(schema_version = "1.0.0",
    form = list(id = "sequence", version = "1", kind = "workbook"),
    sheets = list(Items = list(layout = list(kind = "table", start_row = 1L),
      fields = list(batch = list(mandatory = TRUE, type = "string"),
        group = list(mandatory = TRUE, type = "string"),
        item = c(list(mandatory = TRUE, type = type),
          if (type == "string") list(pattern = "^[0-9]{4}$"),
          list(sequence = list(start = start, group_by = list("batch", "group")))))))))
}

# Select the sequence findings while retaining other findings in the result.
# @param result Completed validation result.
# @return Sequence finding rows with physical positions and expected numbers.
sequence_findings <- function(result) {
  result$findings[result$findings$rule_id == "Items/item/sequence", , drop = FALSE]
}

test_that("sequence follows worksheet order and rejects gaps and reversed values", {
  plan <- create_validation_plan(sequence_model())
  for (values in list(c("0002", "0001"), c("0001", "0003"))) {
    result <- validate_data(plan, list(Items = data.frame(batch = "A", group = "B", item = values)))
    rows <- sequence_findings(result)
    expect_true(result$complete)
    expect_equal(rows$row, if (values[1] == "0002") c(1L, 2L) else 2L)
    expect_equal(unlist(rows$expected), rows$row)
    expect_identical(rows$value, I(as.list(values[rows$row])))
    expect_true(all(rows$column == 3L))
  }
})

test_that("interleaved composite groups keep independent numbering without collisions", {
  data <- data.frame(batch = c("A|B", "A", "A|B", "A"),
    group = c("C", "B|C", "C", "B|C"), item = c("0001", "0001", "0002", "0002"))
  plan <- create_validation_plan(sequence_model())
  result <- validate_data(plan, list(Items = data))
  expect_true(result$valid)
  expect_equal(nrow(sequence_findings(result)), 0L)
  data$item[4] <- "0003"
  rows <- sequence_findings(validate_data(plan, list(Items = data)))
  expect_identical(rows$row, 4L)
  expect_equal(rows$expected[[1]], 2)
})

test_that("invalid sequence values keep their row positions without cascading findings", {
  data <- data.frame(batch = c(rep("A", 5), NA, "A"), group = "B",
    item = I(list("0001", "bad", NA_character_, 4L, "0005", "9999", "0006")))
  result <- validate_data(create_validation_plan(sequence_model()), list(Items = data))
  expect_true(result$complete)
  expect_equal(nrow(sequence_findings(result)), 0L)
  expect_true(all(c("Items/item/pattern", "Items/item/mandatory",
    "Items/item/type_string", "Items/batch/mandatory") %in% result$findings$rule_id))
})

test_that("integer sequences support another start and empty tables", {
  plan <- create_validation_plan(sequence_model("integer", 5L))
  data <- data.frame(batch = "A", group = "B", item = c(5L, 6L, 8L))
  result <- validate_data(plan, list(Items = data))
  expect_true(result$complete)
  rows <- sequence_findings(result)
  expect_identical(rows$row, 3L)
  expect_equal(rows$expected[[1]], 7)
  result <- validate_data(plan, list(Items = data[FALSE, ]))
  expect_true(result$complete)
  expect_equal(nrow(sequence_findings(result)), 0L)
})

test_that("loading a sequence checks its target, start and group_by in the YAML", {
  model <- upstream_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  load_sequence <- function(settings, id = "Samples/sample_no/sequence") {
    writeLines(c(
      'schema_version: "1.0.0"',
      'rules_version: "1"',
      'model: {id: survey, version: "1.0.0"}',
      'stages:',
      '  structure: {}',
      '  content:',
      paste0("    ", id, ": {value: {", settings, "}}")
    ), path)
    read_validation_plan_from_rulesets(path, model)
  }

  expect_error(load_sequence("start: 1, group_by: [station, sample_no]"),
    "Samples/sample_no/sequence: sequence cannot group by itself", fixed = TRUE)
  expect_error(load_sequence("start: 1, group_by: [station]", "Observations/latitude/sequence"),
    "Observations/latitude/sequence: sequence requires an integer or string field", fixed = TRUE)
  expect_error(load_sequence("start: 1, group_by: [comment]", "Metadata/submission/sequence"),
    "Metadata/submission/sequence: sequence requires a table layout", fixed = TRUE)
  expect_s3_class(load_sequence("start: 1, group_by: [station]", "Samples/observation_id/sequence"),
    "validation_plan")

  expect_error(load_sequence("group_by: [station]"), "Samples/sample_no/sequence.*start")
  expect_error(load_sequence("start: 1"), "Samples/sample_no/sequence.*group_by")

  expect_error(load_sequence("start: 1, group_by: [station], patern: '^[0-9]+$'"),
    "Samples/sample_no/sequence: unknown sequence settings: patern", fixed = TRUE)

  for (start in c("0", "-2", "2.0")) {
    plan <- load_sequence(paste0("start: ", start, ", group_by: [observation_id, station]"))
    expect_equal(plan$rules[[1L]]$value$start, as.numeric(start))
    expect_identical(plan$rules[[1L]]$value$group_by, list("observation_id", "station"))
  }
  for (start in c("1.5", "'1'", "true", "[1]", ".inf", ".nan")) {
    expect_error(load_sequence(paste0("start: ", start, ", group_by: [station]")),
      "Samples/sample_no/sequence.*start")
  }
  # quality exists on Observations only.
  for (groups in c("[]", "station", "{first: station}", "[station, [observation_id]]",
      "[station, station]", "[null]", "['']", "[2]", "[unknown]", "[quality]")) {
    expect_error(load_sequence(paste0("start: 1, group_by: ", groups)),
      "Samples/sample_no/sequence.*group_by")
  }
})

test_that("a pattern with a severity still supplies the sequence filter", {
  path <- withr::local_tempfile(fileext = ".yaml")
  definition <- form.model::form_definition(sequence_model())
  definition$sheets$Items$fields$item$pattern <- list(value = "^[0-9]{4}$", severity = "warning")
  model <- form.model::as_form_model(definition)
  write_validation_rules(model, path)
  rules <- read_rules_yaml(path)$stages$content
  expect_identical(rules[["Items/item/sequence"]]$value$pattern, "^[0-9]{4}$")

  data <- list(Items = data.frame(batch = "A", group = "B", item = c("0001", "9", "0003")))
  result <- validate_data(read_validation_plan_from_rulesets(path, model), data)
  expect_identical(sequence_findings(result)$row, integer())
  findings <- declared_findings(result)
  expect_identical(findings$rule_id, "Items/item/pattern")
  expect_identical(findings$severity, "warning")
})

test_that("the sequence uses the pattern saved in its own YAML settings", {
  path <- withr::local_tempfile(fileext = ".yaml")
  id <- "Items/item/sequence"
  model <- sequence_model()
  write_validation_rules(model, path)
  expect_identical(read_rules_yaml(path)$stages$content[[id]]$value$pattern, "^[0-9]{4}$")

  data <- list(Items = data.frame(batch = "A", group = "B", item = c("0001", "9", "0003")))
  for (plan in list(create_validation_plan(model), read_validation_plan_from_rulesets(path, model))) {
    result <- validate_data(plan, data)
    expect_identical(sequence_findings(result)$row, integer())
    expect_identical(result$findings$row[result$findings$rule_id == "Items/item/pattern"], 2L)
  }

  # The field still has its format rule. Only the sequence filter changes.
  for (pattern in list("^[0-9]+$", NULL)) {
    change_rules(path, function(doc) {
      doc$stages$content[[id]]$value$pattern <- pattern
      doc
    })
    result <- validate_data(read_validation_plan_from_rulesets(path, model), data)
    expect_identical(sequence_findings(result)$row, 2L)
  }

  for (invalid in list(FALSE, "[")) {
    change_rules(path, function(doc) {
      doc$stages$content[[id]]$value$pattern <- invalid
      doc
    })
    expect_error(read_validation_plan_from_rulesets(path, model), "value.pattern", fixed = TRUE)
  }

  write_validation_rules(sequence_model("integer"), path, overwrite = TRUE)
  expect_named(read_rules_yaml(path)$stages$content[[id]]$value, c("start", "group_by"))
})

test_that("generated callbacks receive named settings directly for both plan sources", {
  model <- sequence_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  data <- list(Items = data.frame(batch = "A", group = "B", item = "0001"))
  for (plan in list(create_validation_plan(model), read_validation_plan_from_rulesets(path, model))) {
    received <- new.env()
    capture <- function(inputs, context, settings) {
      received[[inputs$id]] <- settings
      NULL
    }
    for (i in seq_along(plan$rules)) plan$rules[[i]]$check <- capture
    expect_true(validate_data(plan, data)$valid)
    expect_identical(received[["Items/sheet_position"]], list(position = 1L))
    expect_identical(received[["Items/item/mandatory"]], list())
    expect_identical(received[["Items/item/pattern"]], list(pattern = "^[0-9]{4}$"))
    expect_equal(received[["Items/item/sequence"]],
      list(start = 1L, group_by = list("batch", "group"), pattern = "^[0-9]{4}$"))
  }
})
