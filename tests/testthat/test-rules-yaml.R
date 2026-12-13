test_that("generated validation files are compact and round-trip the plan", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  document <- read_rules_yaml(paths)
  expect_named(document, c("schema_version", "rules_version", "model", "stages"))
  expect_identical(document$stages$structure[["Cover/sheet_position"]], 1L)
  lines <- readLines(paths)
  expect_false(any(!nzchar(trimws(lines))))
  headers <- trimws(grep("# Sheet ", lines, value = TRUE))
  expect_length(headers, 4L)
  expect_identical(headers[1:2], c("# Sheet Cover (4 errors, 0 warnings, 0 info)",
    "# Sheet Observations (3 errors, 0 warnings, 0 info)"))
  fields <- document$stages$content
  expect_identical(fields[["Observations/amount/minimum"]], 0)
  expect_identical(fields[["Observations/site/reference"]], list(value = list(id = "code_lists/sites/code", matching = "exact"), severity = "warning"))
  expect_identical(fields[["Observations/unit/enum"]], list("cm", "m"))
  plan <- read_validation_plan_from_rulesets(paths, fixture_model())
  actual <- validate_data(plan, fixture_data(), fixture_references())
  expected <- validate_data(create_validation_plan(fixture_model()), fixture_data(), fixture_references())
  expect_identical(actual$findings, expected$findings)
  expect_identical(actual$execution, expected$execution)
  expect_identical(actual$rules_version, "1")
})

test_that("sheet rules require a flat YAML sequence of distinct fields on their sheet", {
  model <- fixture_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_rule <- function(id, declaration) {
    writeLines(c(
      'schema_version: "1.0.0"',
      'rules_version: "1"',
      'model: {id: fixture, version: "1"}',
      'stages:',
      '  structure: {}',
      '  content:',
      paste0("    ", id, ": ", declaration)
    ), path)
  }

  for (control in c("primary_key_unique", "unique_key", "at_least_one")) {
    id <- paste("Observations", control, sep = "/")
    for (invalid in c("[]", "unit", "{value: {first: unit}}", "[unit, [amount]]",
        "[unit, 1]", "[null]", "['']", "[unit, unit]", "[unit, unknown]", "[title]")) {
      # title exists on Cover only.
      write_rule(id, invalid)
      expect_error(read_validation_plan_from_rulesets(path, model), id, fixed = TRUE)
    }
    write_rule(id, "[unit]")
    expect_s3_class(read_validation_plan_from_rulesets(path, model), "validation_plan")

    write_rule(id, "{value: [unit, amount], severity: warning}")
    plan <- read_validation_plan_from_rulesets(path, model)
    expect_named(plan$rules[[1L]]$key_fields, c("Observations.unit", "Observations.amount"))
  }
})

test_that("parent_key requires the name of an existing parent sheet in the YAML", {
  model <- upstream_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  change_rules(path, function(doc) {
    doc$stages$content[["Samples/parent_key"]]$value$sheet <- NULL
    doc
  })
  expect_error(read_validation_plan_from_rulesets(path, model),
    "Samples/parent_key: missing value.sheet", fixed = TRUE)

  change_rules(path, function(doc) {
    doc$stages$content[["Samples/parent_key"]]$value$sheet <- "MissingSheet"
    doc
  })
  expect_error(read_validation_plan_from_rulesets(path, model),
    "Samples/parent_key: unknown parent sheet: MissingSheet", fixed = TRUE)
})

test_that("parent_key fields must be distinct field names on the child sheet", {
  model <- upstream_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  id <- "Samples/parent_key"
  lines <- readLines(path)
  entry <- startsWith(lines, paste0("    ", id, ":"))
  load_fields <- function(fields_yaml) {
    lines[entry] <- paste0("    ", id, ": {value: {sheet: Observations, fields: ", fields_yaml, "}}")
    writeLines(lines, path)
    read_validation_plan_from_rulesets(path, model)
  }

  for (invalid in c("[]", "station", "{first: station}", "[station, [observation_id]]",
      "[station, null]", "[station, station]", "[station, missing_field]", "[station, quality]")) {
    # quality is on the parent Observations sheet only.
    expect_error(load_fields(invalid), id, fixed = TRUE)
  }
  plan <- load_fields("[station, observation_id]")
  rule <- plan$rules[[match(id, vapply(plan$rules, `[[`, character(1), "id"))]]
  expect_named(rule$key_fields, c("Samples.station", "Samples.observation_id"))
})

test_that("required_field must name a companion on the target sheet in the YAML", {
  model <- upstream_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  change_rules(path, function(doc) {
    # sample_no exists on Samples, but the rule targets Observations.
    doc$stages$content[["Observations/unit/required_field"]] <- "sample_no"
    doc
  })
  expect_error(read_validation_plan_from_rulesets(path, model),
    "Observations/unit/required_field: unknown companion field on Observations: sample_no",
    fixed = TRUE)
})

test_that("the generator carries enum, bound and sequence severities into findings", {
  path <- withr::local_tempfile(fileext = ".yaml")
  definition <- list(
    schema_version = "1.0.0",
    form = list(id = "records", version = "1", kind = "workbook"),
    sheets = list(Records = list(
      layout = list(kind = "table", start_row = 1L),
      fields = list(
        group = list(type = "string"),
        unit = list(type = "string",
          enum = list(values = list("cm", "m"), ignore_case = FALSE, severity = "warning")),
        lower = list(type = "integer"),
        upper = list(type = "integer"),
        count = list(type = "integer",
          minimum = list(value = 0L, severity = "info"),
          maximum = list(value = 10L, exclusive = TRUE, severity = "warning"),
          minimum_field = list(field = "lower", severity = "warning"),
          maximum_field = list(field = "upper", exclusive = TRUE, severity = "info")),
        item = list(type = "integer",
          sequence = list(start = 1L, group_by = list("group"), severity = "warning"))))))
  model <- form.model::as_form_model(definition)
  write_validation_rules(model, path)
  saved <- read_rules_yaml(path)$stages$content
  expected <- c("Records/unit/enum" = "warning", "Records/count/minimum" = "info",
    "Records/count/maximum" = "warning", "Records/count/minimum_field" = "warning",
    "Records/count/maximum_field" = "info", "Records/item/sequence" = "warning")
  expect_identical(vapply(saved[names(expected)], `[[`, character(1), "severity"), expected)
  expect_identical(saved[["Records/unit/enum"]]$ignore_case, FALSE)
  expect_identical(saved[["Records/count/maximum"]]$exclusive, TRUE)
  expect_identical(saved[["Records/count/maximum_field"]]$exclusive, TRUE)
  expect_named(saved[["Records/item/sequence"]]$value, c("start", "group_by"))

  data <- list(Records = data.frame(group = "A", unit = c("CM", "cm", "m"),
    lower = 1L, upper = 9L, count = c(-1L, 11L, 5L), item = c(1L, 3L, 3L)))
  for (plan in list(create_validation_plan(model), read_validation_plan_from_rulesets(path, model))) {
    result <- validate_data(plan, data)
    findings <- declared_findings(result)
    expect_true(result$valid)
    expect_setequal(findings$rule_id, names(expected))
    expect_identical(unname(expected[findings$rule_id]), findings$severity)
  }
})

test_that("generated pattern rules use the model severity and default to error", {
  path <- withr::local_tempfile(fileext = ".yaml")
  definition <- fixture_definition()
  id <- "Observations/site/pattern"
  for (pattern in list("^north$", list(value = "^north$"),
      list(value = "^north$", severity = "warning"),
      list(value = "^north$", severity = "info"))) {
    definition$sheets$Observations$fields$site$pattern <- pattern
    model <- resolved_fixture_model(definition)
    explicit <- is.list(pattern) && !is.null(pattern$severity)
    severity <- if (explicit) pattern$severity else "error"
    expected <- if (explicit) list(value = "^north$", severity = severity) else "^north$"

    write_validation_rules(model, path, overwrite = TRUE)
    expect_identical(yaml::read_yaml(path)$stages$content[[id]], expected)
    for (plan in list(create_validation_plan(model), read_validation_plan_from_rulesets(path, model))) {
      result <- validate_data(plan, fixture_data(), fixture_references())
      findings <- declared_findings(result)
      expect_identical(findings$rule_id, id)
      expect_identical(findings$severity, severity)
      expect_identical(result$valid, severity != "error")
    }
  }
})

test_that("business YAML can use the built-in pattern rule", {
  model <- fixture_model()
  directory <- withr::local_tempdir()
  generated <- file.path(directory, "generated.yaml")
  business <- file.path(directory, "business.yaml")
  write_validation_rules(model, generated, version = "1")
  rule_id <- "Observations/site/pattern"
  write_business_rule <- function(id, value) {
    entry <- stats::setNames(list(list(value = value, severity = "warning")), id)
    document <- list(schema_version = "1.0.0", rules_version = "1",
      model = list(id = "fixture", version = "1"), stages = list(content = entry))
    yaml::write_yaml(document, business)
  }

  write_business_rule(rule_id, "^north$")
  paths <- c(generated, business)
  plan <- read_validation_plan_from_rulesets(paths, model)
  expect_identical(tail(plan$rulesets$content, 1L), rule_id)
  result <- validate_data(plan, fixture_data(), fixture_references())
  findings <- declared_findings(result)
  expect_true(result$valid)
  expect_identical(findings$rule_id, rule_id)
  expect_identical(findings$severity, "warning")
  expect_identical(findings$row, 2L)
  expect_identical(findings$value[[1L]], "south")

  write_business_rule(rule_id, "[")
  expect_error(read_validation_plan_from_rulesets(paths, model),
    "Observations/site/pattern: invalid value", fixed = TRUE)
  write_business_rule("Observations/pattern", "^north$")
  expect_error(read_validation_plan_from_rulesets(paths, model),
    "Observations/pattern: pattern requires a field target", fixed = TRUE)
})

test_that("pattern must be a valid PCRE expression when loading the YAML", {
  model <- fixture_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  change_rules(path, function(doc) {
    doc$stages$content[["Observations/id/pattern"]] <- "["
    doc
  })
  expect_error(read_validation_plan_from_rulesets(path, model),
    "Observations/id/pattern: invalid value", fixed = TRUE)

  change_rules(path, function(doc) {
    doc$stages$content[["Observations/id/pattern"]] <- "(?<=S)[0-9]+"
    doc
  })
  expect_s3_class(read_validation_plan_from_rulesets(path, model), "validation_plan")
})

test_that("enum requires a nonempty YAML sequence, even for one allowed value", {
  model <- fixture_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  id <- "Observations/unit/enum"
  lines <- readLines(path)
  entry <- startsWith(lines, paste0("    ", id, ":"))
  write_enum <- function(declaration) {
    lines[entry] <- paste0("    ", id, ": ", declaration)
    writeLines(lines, path)
  }

  for (invalid in c("[]", "cm", "{value: {unit: cm}}")) {
    write_enum(invalid)
    expect_error(read_validation_plan_from_rulesets(path, model),
      "Observations/unit/enum: expected a nonempty list", fixed = TRUE)
  }

  for (invalid in c("[[1]]", "[cm, [m]]", "{value: [cm, {unit: m}]}", "[null]")) {
    write_enum(invalid)
    expect_error(read_validation_plan_from_rulesets(path, model),
      "Observations/unit/enum: expected a scalar", fixed = TRUE)
  }
  for (valid in c("[cm]", "{value: [cm, m], ignore_case: false}")) {
    write_enum(valid)
    expect_s3_class(read_validation_plan_from_rulesets(path, model), "validation_plan")
  }
})

test_that("parameterless generated rules use empty mappings or just severity", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  document <- read_rules_yaml(paths)
  expect_identical(document$stages$structure[["Cover/sheet_present"]],
    stats::setNames(list(), character()))
  expect_false("Observations/row_count" %in% names(document$stages$content))
  expect_named(document$stages$content[["Observations/amount/type_number"]], character())
  expect_named(document$stages$content[["Observations/id/unique"]], character())

  for (value in c("true", "false", "[]", "null", "{value: 1}")) {
    lines <- sub("    Observations/amount/type_number: {}", paste0("    Observations/amount/type_number: ", value),
      readLines(paths), fixed = TRUE)
    file <- tempfile(fileext = ".yaml")
    writeLines(lines, file)
    expect_error(read_validation_plan_from_rulesets(file, fixture_model()), "takes no value", fixed = TRUE)
    unlink(file)
  }
  change_rules(paths, function(d) {
    d$stages$content[["Observations/amount/minimum"]] <- list(severity = "warning")
    d
  })
  expect_error(read_validation_plan_from_rulesets(paths, fixture_model()),
    "generated rule requires a value: Observations/amount/minimum", fixed = TRUE)
})

test_that("regeneration uses the current model's enum case setting", {
  directory <- withr::local_tempdir()
  generated <- file.path(directory, "generated.yaml")
  id <- "Values/value/enum"
  values <- list("kW", "hp")
  data <- list(Values = data.frame(value = c("kW", "KW")))
  strict <- field_model("string", list(enum = list(values = values, ignore_case = FALSE)))
  write_validation_rules(strict, generated)
  expect_identical(read_rules_yaml(generated)$stages$content[[id]]$ignore_case, FALSE)
  loaded <- read_validation_plan_from_rulesets(generated, strict)
  expect_identical(declared_findings(validate_data(loaded, data))$row, 2L)

  default <- field_model("string", list(enum = values))
  expect_identical(declared_findings(validate_data(
    read_validation_plan_from_rulesets(generated, default), data))$row, 2L)
  write_validation_rules(default, generated, overwrite = TRUE)
  fresh <- file.path(directory, "fresh.yaml")
  write_validation_rules(default, fresh)
  expect_identical(readLines(generated), readLines(fresh))
  expect_identical(read_rules_yaml(generated)$stages$content[[id]], values)
  loaded <- read_validation_plan_from_rulesets(generated, default)
  expect_identical(loaded$rules, create_validation_plan(default)$rules)
  expect_true(validate_data(loaded, data)$valid)

  change_rules(generated, function(document) {
    document$stages$content[[id]] <- list(value = values, ignore_case = TRUE)
    document
  })
  loaded <- read_validation_plan_from_rulesets(generated, default)
  expect_identical(loaded$rules, create_validation_plan(default)$rules)
})

test_that("reference validates its lookup ID and matching mode when loading YAML", {
  model <- fixture_model()
  path <- withr::local_tempfile(fileext = ".yaml")
  write_validation_rules(model, path)
  lines <- readLines(path)
  id <- "Observations/site/reference"
  entry <- startsWith(lines, paste0("    ", id, ":"))
  load_reference <- function(settings) {
    lines[entry] <- paste0("    ", id, ": {value: {", settings, "}}")
    writeLines(lines, path)
    read_validation_plan_from_rulesets(path, model)
  }

  for (settings in c("matching: exact", "id: null", "id: 42", "id: [code_lists/sites/code]",
      "id: sites/code", "id: code_lists//code", "id: code_lists/sites/code/",
      "id: code_lists/2sites/code", "id: code_lists/sites/site code")) {
    expect_error(load_reference(settings), paste0(id, ": invalid value.id"), fixed = TRUE)
  }

  key <- "code_lists/refs_admin.sites-v2/site_code"
  settings <- paste0("id: ", key)
  for (invalid in c("typo", "ex", "null", "[exact, name]")) {
    expect_error(load_reference(paste0(settings, ", matching: ", invalid)),
      paste0(id, ": value.matching must be exact or name"), fixed = TRUE)
  }

  data <- fixture_data()
  data$Observations$site <- c("NORTH PORT", "PORT NORTH")
  catalogues <- stats::setNames(list(list(values = "NORTH PORT")), key)
  reference_rows <- function(settings) {
    result <- validate_data(load_reference(settings), data, catalogues)
    expect_true(result$complete)
    result$findings$row[result$findings$rule_id == id]
  }
  expect_identical(reference_rows(settings), 2L)
  expect_identical(reference_rows(paste0(settings, ", matching: exact")), 2L)
  expect_identical(reference_rows(paste0(settings, ", matching: name")), integer())
})

test_that("generated reference case settings follow the resolved catalogue", {
  directory <- withr::local_tempdir()
  paths <- file.path(directory, "generated.yaml")
  id <- "Observations/site/reference"
  configuration <- read_upstream_catalogues()
  configuration$catalogues$code_lists$tables$sites <- list(code = list(
    matching = "exact", ignore_case = FALSE))
  strict <- form.model::resolve_form_catalogue_lookups(
    form.model::as_form_model(fixture_definition()), configuration)
  default <- fixture_model()
  data <- fixture_data()
  data$Observations$site[1L] <- "NORTH"

  write_validation_rules(strict, paths)
  expect_identical(read_rules_yaml(paths)$stages$content[[id]]$ignore_case, FALSE)
  loaded <- read_validation_plan_from_rulesets(paths, strict)
  expect_identical(loaded$rules, create_validation_plan(strict)$rules)
  expect_identical(declared_findings(validate_data(loaded, data, fixture_references()))$rule_id, id)

  expect_identical(declared_findings(validate_data(read_validation_plan_from_rulesets(paths, default), data, fixture_references()))$rule_id, id)
  write_validation_rules(default, paths, overwrite = TRUE)
  expect_null(read_rules_yaml(paths)$stages$content[[id]]$ignore_case)
  expect_true(validate_data(read_validation_plan_from_rulesets(paths, default), data, fixture_references())$valid)
  loaded <- read_validation_plan_from_rulesets(paths, default)
  expect_identical(loaded$rules, create_validation_plan(default)$rules)
  expect_identical(nrow(declared_findings(validate_data(loaded, data, fixture_references()))), 0L)
})

test_that("compact business rules receive explicit values and defaults", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  plan <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(),
    checks = list(rule_content_total_amount = limit_check))
  data <- fixture_data()
  data$Observations$amount[[1L]] <- 11
  result <- validate_data(plan, data, fixture_references(),
    config = list(custom = list(caller = "test")))
  expect_identical(declared_findings(result)$rule_id, "Observations/total_amount")
  expect_identical(declared_findings(result)$severity, "warning")
  expect_equal(declared_findings(result)$expected[[1L]], 10)

  document <- form.validation:::read_rules_yaml(business)
  document$stages$content[[1L]]$severity <- NULL
  document$stages$content[[1L]]$description <- NULL
  yaml::write_yaml(document, business)
  defaulted <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(),
    checks = list(rule_content_total_amount = limit_check))
  rule <- tail(defaulted$rules, 1L)[[1L]]
  expect_identical(rule$severity, "error")
  expect_identical(rule$description, rule$id)
})

test_that("rule files reject wrong versions, stages and stale definitions", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  expect_error(write_validation_rules(fixture_model(), paths), "File exists")
  expect_error(read_validation_schema("2"), "Unsupported")
  expect_error(read_validation_plan_from_rulesets(business_path(), fixture_model()), "first ruleset")
  change_rules(paths, function(d) { d$model$version <- "2"; d })
  expect_error(read_validation_plan_from_rulesets(paths, fixture_model()), "identity/version")
  change_rules(paths, function(d) { d$model$version <- "1"; d })
  original <- form.validation:::read_rules_yaml(paths[[1L]])
  for (change in list(
    function(d) { d$schema_version <- "2"; d },
    function(d) { d$stages$structure[["Observations/sheet_column_count"]] <- 0L; d },
    function(d) { d$stages$structure[["Cover/sheet_present"]] <- FALSE; d },
    function(d) { d$stages$structure[["Observations/sheet_position"]] <- 1L; d }
  )) {
    yaml::write_yaml(change(original), paths[[1L]])
    expect_error(read_validation_plan_from_rulesets(paths, fixture_model()), "unsupported schema_version|positive dimension|takes no value|positions must be unique")
  }
})

test_that("generated and business files load in the supplied order", {
  directory <- withr::local_tempdir()
  paths <- system.file("examples", "survey", c("generated-validation.yaml", "business-validation.yaml"),
    package = "form.validation", mustWork = TRUE)
  model <- upstream_model()
  plan <- read_validation_plan_from_rulesets(paths, model, checks = upstream_checks())
  expect_identical(plan$rules_version, "1")
  expect_identical(vapply(plan$rules, `[[`, character(1), "stage") |> unique(),
                   c("structure", "content"))
  data <- upstream_data()
  expect_true(validate_data(plan, data, upstream_references())$valid)
  data$Observations[6:7, 2] <- list(600L, 700L)
  result <- validate_data(plan, data, upstream_references())
  expect_identical(declared_findings(result)$rule_id, "Observations/total_count")
  expect_identical(declared_findings(result)$value[[1]], 1300L)
  data$Observations[[6, 2]] <- "wrong"
  result <- validate_data(plan, data, upstream_references())
  expect_identical(result$status, "incomplete")
  expect_identical(declared_findings(result)$row, 6L)
  extra <- file.path(directory, "extra.yaml")
  document <- form.validation:::read_rules_yaml(paths[[2L]])
  names(document$stages$content) <- "Observations/count/total_count"
  yaml::write_yaml(document, extra)
  appended <- read_validation_plan_from_rulesets(c(paths, extra), model, checks = upstream_checks())
  expect_identical(tail(appended$rulesets$content, 2), c("Observations/total_count", "Observations/count/total_count"))
  expect_error(read_validation_plan_from_rulesets(rev(paths), model, checks = upstream_checks()), "first ruleset")
})

test_that("invalid YAML is data only and never drops duplicate keys", {
  path <- tempfile(fileext = ".yaml")
  marker <- tempfile()
  on.exit(unlink(c(path, marker)))
  writeLines("schema_version: '1'\nschema_version: '2'", path)
  expect_error(form.validation:::read_rules_yaml(path), "Duplicate")
  writeLines("schema_version: '1'\n---\nschema_version: '2'", path)
  expect_error(form.validation:::read_rules_yaml(path), "Document markers")
  writeLines(paste0("test: !expr file.create('", marker, "')"), path)
  expect_error(form.validation:::read_rules_yaml(path), "Expression tags")
  expect_false(file.exists(marker))
  writeLines("1: value", path)
  expect_error(form.validation:::read_rules_yaml(path), "Mapping keys must be strings")
})

test_that("changed model values require regenerating the concrete rules", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  changed <- fixture_definition()
  changed$sheets$Observations$fields$amount$minimum <- 1
  model <- resolved_fixture_model(changed)
  expect_true(validate_data(read_validation_plan_from_rulesets(paths, model), fixture_data(), fixture_references())$valid)
  write_validation_rules(model, paths, "1", overwrite = TRUE)
  plan <- read_validation_plan_from_rulesets(paths, model)
  data <- fixture_data()
  data$Observations$amount[[1L]] <- 0
  expect_identical(declared_findings(validate_data(plan, data, fixture_references()))$rule_id,
                   "Observations/amount/minimum")
})

test_that("declaration checks run only when loading the saved plan", {
  path <- withr::local_tempfile(fileext = ".yaml")
  model <- fixture_model()
  calls <- character()
  record_check <- function(entry, rule, context) {
    calls <<- c(calls, rule$id)
    entry
  }
  local_mocked_bindings(check_rule_structure_sheet_column_count = record_check,
    check_rule_content_enum = record_check)

  write_validation_rules(model, path)
  expect_length(calls, 0L)
  plan <- read_validation_plan_from_rulesets(path, model)
  expected <- c("Observations/sheet_column_count", "Observations/unit/enum")
  expect_identical(calls, expected)
  for (i in 1:2) expect_true(validate_data(plan, fixture_data(), fixture_references())$valid)
  expect_identical(calls, expected)
})

test_that("a loaded plan executes the saved rules with callbacks bound at load time", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  change_rules(paths, function(document) {
    document$stages$content <- list("Observations/amount/minimum" = list(value = 5, severity = "warning"))
    document
  })
  local_mocked_bindings(create_validation_plan = function(...) stop("unexpected generation"))
  plan <- read_validation_plan_from_rulesets(paths, fixture_model())
  local_mocked_bindings(validation_callback_name = function(...) stop("unexpected callback lookup"))
  data <- fixture_data()
  result <- validate_data(plan, data)
  findings <- declared_findings(result)
  expect_identical(findings$rule_id, "Observations/amount/minimum")
  expect_identical(findings$severity, "warning")
  expect_identical(findings$row, 1L)
  expect_identical(plan$rulesets$content, "Observations/amount/minimum")
})

test_that("the model locates the cell and the saved YAML decides what to check", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  definition <- fixture_definition()
  definition$sheets$Cover$fields$title <- list(type = "number", location = "B2")
  model <- resolved_fixture_model(definition)
  local_mocked_bindings(create_validation_plan = function(...) stop("unexpected generation"))
  plan <- read_validation_plan_from_rulesets(paths, model)
  data <- fixture_data()
  data$Cover <- matrix(list("old position", NA, NA, 12), nrow = 2)
  findings <- declared_findings(validate_data(plan, data, fixture_references()))
  expect_identical(findings$rule_id, "Cover/title/type_string")
  expect_equal(c(findings$row, findings$column), c(2, 2))
  data$Cover[[2, 2]] <- NA
  findings <- declared_findings(validate_data(plan, data, fixture_references()))
  expect_identical(findings$rule_id, "Cover/title/mandatory")
})

test_that("compact settings preserve quoted text and numeric values", {
  d <- fixture_definition()
  d$sheets$Observations$fields$amount$minimum <- 0.12345678901234567
  d$sheets$Observations$fields$unit$enum <- list("01", "true", "a: b", "quote\"", "line\nbreak")
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  compact <- read_validation_plan_from_rulesets(paths, fixture_model())
  expanded <- form.validation:::read_and_check_validation_ruleset(paths)
  yaml::write_yaml(expanded, paths)
  expect_identical(read_validation_plan_from_rulesets(paths, compact$model)$rules, compact$rules)
  model <- resolved_fixture_model(d)
  write_validation_rules(model, paths, "1", overwrite = TRUE)
  loaded <- read_validation_plan_from_rulesets(paths, model)
  expected <- create_validation_plan(model)
  expect_identical(loaded$rules, expected$rules)
})

test_that("business IDs bind the callback and field without duplicate properties", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  document <- form.validation:::read_rules_yaml(business)
  names(document$stages$content) <- "Observations/amount/inspect_amount"
  yaml::write_yaml(document, business)
  seen <- NULL
  inspect <- function(inputs, context, settings) { seen <<- settings; NULL }
  plan <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(), list(rule_content_inspect_amount = inspect))
  validate_data(plan, fixture_data(), fixture_references())
  expect_identical(seen$sheet, "Observations")
  expect_identical(seen$field, "Observations.amount")
  expect_equal(seen$maximum, 10)
  expect_false("check" %in% names(seen))
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model()), "Missing custom check: rule_content_inspect_amount")
  for (property in c("check", "sheet", "field")) {
    changed <- document; changed$stages$content[[1L]][[property]] <- "duplicate"
    yaml::write_yaml(changed, business)
    expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model()), "belong in the rule ID")
  }
  names(document$stages$content) <- "Observations/absent/inspect_amount"
  yaml::write_yaml(document, business)
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model(), list(rule_content_inspect_amount = inspect)), "Unknown business-rule field")
  names(document$stages$content) <- "Absent/inspect_amount"
  yaml::write_yaml(document, business)
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model()),
    "Unknown business-rule sheet: Absent", fixed = TRUE)
  names(document$stages$content) <- "business/inspect_amount"
  yaml::write_yaml(document, business)
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model()),
    "Unknown business-rule sheet: business", fixed = TRUE)
  names(document$stages$content) <- "Observations/id/type_string"
  yaml::write_yaml(document, business)
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model(), list(rule_content_type_string = inspect)), "Duplicate rule IDs")
})

test_that("business callback signatures are checked when the YAML plan is loaded", {
  generated <- rule_paths()
  on.exit(unlink(dirname(generated), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  paths <- c(generated, business)
  model <- fixture_model()

  expect_error(read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = function(inputs, settings) NULL)),
    "Invalid callback signature: rule_content_total_amount (Observations/total_amount). Missing arguments: context",
    fixed = TRUE)
  expect_error(read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = function(inputs, context, parameters) NULL)),
    "Invalid callback signature: rule_content_total_amount (Observations/total_amount). Missing arguments: settings",
    fixed = TRUE)
  expect_error(read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = function() NULL)),
    "Missing arguments: inputs, context, settings", fixed = TRUE)

  expect_error(read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = function(inputs, ...) NULL)),
    "'...' is not allowed. Missing arguments: context, settings", fixed = TRUE)
  expect_error(read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = function(inputs, context, settings, ...) NULL)),
    "Invalid callback signature: rule_content_total_amount (Observations/total_amount). '...' is not allowed.",
    fixed = TRUE)

  rule_content_total_amount <- function(inputs, context, settings) NULL
  plan <- read_validation_plan_from_rulesets(paths, model,
    checks = list(rule_content_total_amount = rule_content_total_amount))
  result <- validate_data(plan, fixture_data(), fixture_references())
  expect_identical(tail(result$execution$status, 1L), "completed")
})

test_that("business settings checkers run once at plan loading and can reject YAML settings", {
  generated <- rule_paths()
  on.exit(unlink(dirname(generated), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  change_rules(business, function(document) {
    document$stages$content[["Observations/total_amount"]]$inputs <-
      list(amount = "Observations.amount")
    document
  })
  paths <- c(generated, business)
  model <- fixture_model()
  checked <- list()
  executed <- list()
  validate <- function(inputs, context, settings) {
    executed[[length(executed) + 1L]] <<- settings$maximum
    NULL
  }
  check_settings <- function(entry, rule, context) {
    maximum <- entry$maximum
    if (!is.numeric(maximum) || length(maximum) != 1L || !is.finite(maximum))
      stop("maximum must be a finite number", call. = FALSE)
    checked[[length(checked) + 1L]] <<- list(
      id = rule$id, sheet = rule$sheet, inputs = rule$inputs,
      field = context$fields[["Observations.amount"]]$id,
      layout = context$sheets$Observations$layout$kind)
    NULL
  }
  checks <- list(rule_content_total_amount = validate,
    check_rule_content_total_amount = check_settings)
  plan <- read_validation_plan_from_rulesets(paths, model, checks)
  expect_identical(checked, list(list(id = "Observations/total_amount",
    sheet = "Observations", inputs = list(amount = "Observations.amount"),
    field = "Observations.amount", layout = "table")))
  expect_length(executed, 0L)

  for (i in 1:2) expect_true(validate_data(plan, fixture_data(), fixture_references())$valid)
  expect_equal(executed, list(10, 10))
  expect_length(checked, 1L)

  change_rules(business, function(document) {
    document$stages$content[["Observations/total_amount"]]$maximum <- NULL
    document
  })
  expect_error(read_validation_plan_from_rulesets(paths, model, checks),
    paste0("Invalid settings for Observations/total_amount (check_rule_content_total_amount): ",
      "maximum must be a finite number"), fixed = TRUE)
  expect_length(executed, 2L)
})

test_that("business rules resolve multiple named fields to their physical coordinates", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  set_inputs <- function(document, site) {
    document$stages$content[["Observations/total_amount"]]$inputs <-
      list(amount = "Observations.amount", site = site)
    document
  }
  rule_content_total_amount <- function(inputs, context, settings) {
    expect_named(inputs, c("amount", "site"))
    expect_identical(inputs$amount$rows, inputs$site$rows)
    expect_identical(inputs$site$field, "Observations.site")
    expect_equal(settings$maximum, 10)
    NULL
  }
  checks <- list(rule_content_total_amount = rule_content_total_amount)
  change_rules(business, function(d) set_inputs(d, "Observations.site"))
  plan <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(), checks)
  result <- validate_data(plan, fixture_data(), fixture_references())
  expect_identical(tail(result$execution$status, 1L), "completed")
  change_rules(business, function(d) set_inputs(d, "Observations.absent"))
  expect_error(read_validation_plan_from_rulesets(c(paths, business), fixture_model(), checks),
    "Unknown business-rule input field: Observations.absent", fixed = TRUE)
})

test_that("rule generation rejects a declared sheet without fields", {
  model <- fixture_model()
  model$sheets$Cover$fields <- stats::setNames(list(), character())
  directory <- withr::local_tempdir()
  generated_path <- file.path(directory, "generated.yaml")
  expect_error(write_validation_rules(model, generated_path, "1"),
               "sheet must declare at least one field", class = "model_form_error")
  expect_identical(list.files(directory), character())
})

test_that("business shortcuts preserve values and parameterless mappings", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  document <- form.validation:::read_rules_yaml(business)
  header <- sub("\n$", "", yaml::as.yaml(document[setdiff(names(document), "stages")]))
  examples <- c('"01"', 'false', '0', 'null', '[]', '[cm, null]', '{value: {code: x}}', '{}')
  values <- list("01", FALSE, 0L, NULL, list(), list("cm", NULL), list(code = "x"), NULL)
  seen <- NULL
  inspect <- function(inputs, context, settings) { seen <<- settings; NULL }
  for (i in seq_along(examples)) {
    writeLines(c(header, "stages:", "  content:", paste0("    Observations/inspect: ", examples[[i]])), business)
    plan <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(), list(rule_content_inspect = inspect))
    validate_data(plan, fixture_data(), fixture_references())
    expect_identical(seen$value, values[[i]])
    expect_identical("value" %in% names(seen), examples[[i]] != "{}")
    expect_identical(tail(plan$rules, 1L)[[1L]]$severity, "error")
  }
})

test_that("fixed-cell addresses come from the model and column checks from YAML", {
  d <- fixture_definition()
  d$sheets$Cover$fields$title$location <- "B3"
  model <- resolved_fixture_model(d)
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  write_validation_rules(model, paths, overwrite = TRUE)
  document <- form.validation:::read_rules_yaml(paths[[1L]])
  expect_null(document$sheets)
  expect_identical(document$stages$structure[["Cover/sheet_minimum_row_count"]], 3L)
  plan <- read_validation_plan_from_rulesets(paths, model)
  for (rows in c(3L, 4L)) {
    data <- fixture_data(); data$Cover <- matrix("Title", rows, 2)
    expect_true(validate_data(plan, data, fixture_references())$valid)
  }
  data$Cover <- data$Cover[1:2, , drop = FALSE]
  result <- validate_data(plan, data, fixture_references())
  expect_false(result$structure_passed)
  expect_identical(result$findings$rule_id, "Cover/sheet_minimum_row_count")
  data$Cover <- matrix("Title", 3, 2)
  change_rules(paths[[1L]], function(d) { d$stages$structure[["Observations/sheet_column_count"]] <- 5L; d })
  result <- validate_data(read_validation_plan_from_rulesets(paths, model), data, fixture_references())
  expect_false(result$structure_passed)
  expect_identical(result$findings$rule_id, "Observations/sheet_column_count")
})

test_that("structure YAML binds explicit callbacks and survives regeneration", {
  paths <- rule_paths()
  on.exit(unlink(dirname(paths[[1L]]), recursive = TRUE))
  business <- business_path()
  on.exit(unlink(business), add = TRUE)
  change_rules(business, function(d) {
    d$stages$structure <- list("Cover/check_structure" = list())
    d
  })
  before <- readLines(business)
  write_validation_rules(fixture_model(), paths, "1", overwrite = TRUE)
  expect_identical(readLines(business), before)
  invoked <- FALSE
  checks <- list(
    rule_structure_check_structure = function(inputs, context, settings) create_validation_finding("Blocked"),
    rule_content_total_amount = function(inputs, context, settings) { invoked <<- TRUE; NULL }
  )
  plan <- read_validation_plan_from_rulesets(c(paths, business), fixture_model(), checks)
  result <- validate_data(plan, fixture_data())
  expect_false(invoked)
  expect_false(result$structure_passed)
  expect_true(all(result$execution$status[result$execution$stage == "content"] == "skipped"))
})

test_that("each ruleset requires stages", {
  directory <- withr::local_tempdir()
  generated <- file.path(directory, "generated.yaml")
  yaml::write_yaml(list(schema_version = "1.0.0", rules_version = "1",
    model = list(id = "fixture", version = "1"), stage = "content", rules = list()), generated)
  expect_error(read_validation_plan_from_rulesets(generated, fixture_model()), "expected keys")
})

test_that("generation preserves business files and loading rejects mixed rule versions", {
  directory <- withr::local_tempdir()
  model <- fixture_model()
  generated <- file.path(directory, "generated.yaml")
  write_validation_rules(model, generated, version = "2")
  business <- business_path()
  on.exit(unlink(business))
  original <- readLines(business)
  expect_error(write_validation_rules(model, business, overwrite = TRUE),
               "Only a generated ruleset can be replaced")
  expect_identical(readLines(business), original)
  expect_error(read_validation_plan_from_rulesets(c(generated, business), model),
               "Different rules_version values")
  expect_error(read_validation_plan_from_rulesets(character(), model), "explicit YAML filenames")
  expect_error(read_validation_plan_from_rulesets(generated, model, checks = list(total = 1)),
               "checks must contain functions")
})

test_that("saved numeric and companion bounds execute with the declared inclusivity", {
  path <- withr::local_tempfile(fileext = ".yaml")
  for (kind in c("minimum", "maximum", "minimum_field", "maximum_field")) {
    by_field <- endsWith(kind, "_field")
    lower <- startsWith(kind, "minimum")
    limit <- if (by_field) "limit" else 2
    for (exclusive in c(FALSE, TRUE)) {
      definition <- form.model::form_definition(field_model("number"))
      bound <- if (by_field) list(field = limit) else list(value = limit)
      bound$exclusive <- exclusive
      definition$sheets$Values$fields$value[[kind]] <- if (exclusive) bound else limit
      definition$sheets$Values$fields$limit <- list(type = "number")
      model <- form.model::as_form_model(definition)
      write_validation_rules(model, path, overwrite = TRUE)
      id <- paste0("Values/value/", kind)
      entry <- read_rules_yaml(path)$stages$content[[id]]
      if (exclusive) expect_identical(entry, list(value = limit, exclusive = TRUE))
      else expect_equal(entry, limit)
      data <- list(Values = data.frame(value = c(1, 2, 3), limit = c(2, 2, 2)))
      expected <- if (lower) 1L else 3L
      if (exclusive) expected <- sort(c(expected, 2L))
      for (plan in list(create_validation_plan(model), read_validation_plan_from_rulesets(path, model))) {
        findings <- validate_data(plan, data)$findings
        expect_identical(findings$row[findings$rule_id == id], expected)
      }
    }
  }
})

test_that("the generated YAML controls whether equality is allowed at execution", {
  path <- withr::local_tempfile(fileext = ".yaml")
  model <- field_model("integer", list(minimum = 2L))
  write_validation_rules(model, path)
  id <- "Values/value/minimum"
  for (exclusive in c(TRUE, FALSE)) {
    change_rules(path, function(document) {
      document$stages$content[[id]] <- list(value = 2L, exclusive = exclusive)
      document
    })
    plan <- read_validation_plan_from_rulesets(path, model)
    result <- validate_data(plan, list(Values = data.frame(value = 2L)))
    expect_identical(result$valid, !exclusive)
  }
  change_rules(path, function(document) {
    document$stages$content[[id]]$exclusive <- "true"
    document
  })
  expect_error(read_validation_plan_from_rulesets(path, model), "exclusive must be true or false")
})
