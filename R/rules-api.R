# Public operations ---------------------------------------------------------

# Plan construction ---------------------------------------------------------

#' Define a custom validation rule
#'
#' Add a check that model declarations cannot express. The callback runs once
#' per validation. A callback runs in the stage it declares.
#' Structural callbacks run with all other structural checks and gate content.
#' Field findings or execution failures never suppress business checks.
#' @param id One unique nonempty rule ID. IDs must not collide with generated IDs.
#' @param check Function accepting `inputs`, `context`, and `settings`.
#'   Return `NULL` on success or rows from [`create_validation_finding()`][form.validation::create_validation_finding] on failure.
#'   Signal [`signal_validation_incomplete()`][form.validation::signal_validation_incomplete] when prerequisites are missing.
#'   `inputs` contains prepared fields under their declared names.
#'   Use `context$field_values("Sheet.field")` to retrieve a field explicitly.
#'   The context also supplies `model`, `data`, `references` and `config`.
#'   It returns `sheet`, `field`, `type`, physical `rows` and `column`, and
#'   `original` values as a list. Logical `present`, `null`, `filled`, and `typed`
#'   masks align with `rows`; `eligible` indexes correctly typed, filled cells.
#'   `values` contains normalized comparison values for `eligible` cells only.
#'   Blank-string policy affects the masks, never `original`. Treat returned
#'   data as read-only; caches are private to one validation call.
#' @param stage `"content"` (default) or `"structure"`. Structural checks finish
#'   before any field or business check, even when another structural check fails.
#' @param severity Finding severity: `"error"`, `"warning"`, or `"info"`.
#' @param description Short explanation of what the rule checks.
#' @param parameters Named list of rule-specific values passed as the callback’s `settings`.
#' @param inputs Named list mapping callback input names to model field IDs.
#'   This is separate from caller-supplied `config$custom`.
#' @return A `validation_rule` list holding the ID, callback, severity, and description.
#' @examples
#' # Prepare rule.
#' validation_custom_rule <- create_validation_rule(
#'   "review/source", function(inputs, context, settings) {
#'   if (!"Observations" %in% names(context$data)) {
#'     create_validation_finding("Observations are missing", sheet = "Observations")
#'   }
#' }, severity = "warning", description = "Review missing observations")
#' # Display the returned values.
#' validation_custom_rule$id
#' @export
create_validation_rule <- function(id, check, severity = "error", description = id, parameters = list(), stage = "content", inputs = list()) {
  form.model::require_nonempty_string(id, "id")
  form.model::require_nonempty_string(description, "description")
  form.model::require_unique_named_list(parameters, "parameters")
  form.model::require_unique_named_list(inputs, "inputs")
  for (field in inputs) form.model::require_nonempty_string(field, "input field ID")
  if (!is.function(check)) stop("check must be a function", call. = FALSE)
  if (!is.character(severity) || length(severity) != 1L || is.na(severity) ||
      !severity %in% c("error", "warning", "info")) {
    stop("severity must be error, warning, or info", call. = FALSE)
  }
  if (!is.character(stage) || length(stage) != 1L || is.na(stage) ||
      !stage %in% c("structure", "content")) stop("stage must be structure or content", call. = FALSE)
  structure(list(id = id, kind = "custom", stage = stage, severity = severity,
                 description = description, check = check, parameters = parameters, inputs = inputs), class = "validation_rule")
}

#' Generate a validation plan from a form model
#'
#' Recheck the definition through form.model's public API, then generate ordered
#' structure and content checks. Append explicit custom rules without modifying the model.
#' @param model A `form_model` from form.model.
#' @param rules List of custom rules created by [`create_validation_rule()`][form.validation::create_validation_rule].
#' @return A `validation_plan` with checked `model`, ordered `rules`, and
#'   `rulesets` grouping rule IDs into the structure and content stages.
#'   Each rule has a stable `id`, `kind`, and `severity`; generated field rules
#'   also identify their model sheet and field. Treat plans as read-only and
#'   regenerate after editing a model. Direct plans have no `rules_version`;
#'   use [`write_validation_rules()`][form.validation::write_validation_rules] and [`read_validation_plan_from_rulesets()`][form.validation::read_validation_plan_from_rulesets] for versioned files.
#' @details Supported declarations include declared sheets, sheet order,
#'   exact table widths, minimum fixed-cell dimensions, mandatory fields,
#'   all nine field types, enums, bounds, patterns, uniqueness, reference matching,
#'   and same-sheet conditional requiredness.
#'   Sequence declarations generate consecutive numbering checks in worksheet order, within each group.
#'   Declared primary keys generate mandatory field rules for each component,
#'   plus a sheet-level uniqueness check for complete keys.
#'   Unique keys generate uniqueness checks for complete, correctly typed tuples only.
#'   `at_least_one` checks populated rows for a supplied selected value, using its
#'   declared severity or error by default. Zero and false are supplied values.
#'
#' Uniqueness applies only to table fields. Unsupported schema versions, types, layouts, or constraints
#' are explicit generation errors; they are never silently discarded.
#' @section Errors:
#' Invalid model definitions raise form.model errors. Invalid custom rules,
#' duplicate rule IDs, and unsupported declarations raise generation errors.
#' @examples
#' # Load the requested form model.
#' form_model_definition <- form.model::read_form_model(
#'   "examples/survey/form-model.yaml", "form.model"
#' )
#' # Read the named reference lookup settings.
#' catalogue_path <- system.file("examples/survey/catalogues/target",
#'   package = "form.model", mustWork = TRUE)
#' catalogue_configuration <- form.model::read_catalogues_configuration(
#'   file.path(catalogue_path, "catalogues-configuration.yaml"),
#'   sources_path = file.path(catalogue_path, "catalogues-sources.yaml")
#' )
#' # Resolve reference lookups without changing the original form model.
#' reference_resolved_form_model <- form.model::resolve_form_catalogue_lookups(
#'   form_model_definition, catalogue_configuration)
#' # Prepare the validation rules and their execution order.
#' validation_plan <- create_validation_plan(reference_resolved_form_model)
#' # Display the returned values.
#' vapply(validation_plan$rules, function(rule) rule$id, character(1))
#' @export
create_validation_plan <- function(model, rules = list()) {
  lookups <- attr(model, "reference_lookups", exact = TRUE)
  meta <- form.model::get_form_metadata(model)
  model <- form.model::as_form_model(form.model::form_definition(model))
  attr(model, "reference_lookups") <- lookups
  if (!identical(meta$schema_version, "1.0.0")) {
    stop("Unsupported model schema version: ", meta$schema_version, call. = FALSE)
  }
  if (!is.list(rules)) stop("rules must be a list", call. = FALSE)
  for (rule in rules) {
    if (!inherits(rule, "validation_rule") || !identical(rule$kind, "custom")) {
      stop("rules must contain create_validation_rule() objects", call. = FALSE)
    }
    create_validation_rule(rule$id, rule$check, rule$severity, rule$description, rule$parameters, rule$stage, rule$inputs)
  }
  generated <- list()
  sheets <- form.model::get_form_sheets(model)
  execution_fields <- lapply(form.model::get_form_fields(model), function(field) {
    field[intersect(c("id", "name", "sheet", "type", "column", "row"), names(field))]
  })
  for (sheet_name in names(sheets)) {
    sheet <- sheets[[sheet_name]]
    fields <- form.model::get_form_fields(model, sheet_name)
    primary_key <- unlist(sheet$primary_key, use.names = FALSE)
    layout <- sheet$layout
    if (!layout$kind %in% c("cells", "table")) stop("Unsupported layout: ", layout$kind, call. = FALSE)
    dimensions <- if (layout$kind == "cells")
      list(sheet_minimum_row_count = layout$row_count, sheet_minimum_column_count = layout$column_count)
    else list(sheet_column_count = layout$column_count)
    structure_values <- c(list(sheet_present = NULL, sheet_position = match(sheet_name, names(sheets))), dimensions)
    for (kind in names(structure_values)) {
      rule <- create_generated_rule_descriptor(paste(sheet_name, kind, sep = "/"),
        kind, sheet = sheet_name, stage = "structure")
      rule$value <- structure_values[[kind]]
      generated[[length(generated) + 1L]] <- rule
    }
    for (field in fields) {
      type_rule <- paste0("type_", field$type)
      if (!type_rule %in% names(validation_type_checks)) {
        stop("Unsupported field type: ", field$type, call. = FALSE)
      }
      unsupported <- setdiff(names(field),
                             c("id", "name", "sheet", "location", "row", "column", "type",
                               "mandatory", "enum", "enum_ignore_case", "enum_severity", "minimum", "maximum", "minimum_field", "maximum_field",
                               "pattern", "sequence", "unique",
                               "reference", "required_field"))
      if (length(unsupported)) stop("Unsupported constraints: ", paste(unsupported, collapse = ", "), call. = FALSE)
      if (isTRUE(field$unique) && layout$kind != "table") {
        stop("unique is only supported for table fields: ", field$id, call. = FALSE)
      }
      kinds <- c(if (field$mandatory || field$name %in% primary_key) "mandatory",
                 if (!is.null(field$required_field)) "required_field", type_rule,
                 intersect(c("reference", "enum", "minimum", "maximum", "minimum_field", "maximum_field", "pattern", "sequence", "unique"),
                           names(field)))
      pattern <- field$pattern
      if (is.character(pattern)) pattern <- list(value = pattern)
      for (kind in kinds) {
        if (kind == "unique" && !isTRUE(field$unique)) next
        declaration <- field[[kind]]
        severity <- if (kind == "enum") field$enum_severity else if (is.list(declaration)) declaration$severity
        if (is.null(severity)) severity <- "error"
        rule <- create_generated_rule_descriptor(paste(sheet_name, field$name, kind, sep = "/"), kind,
                            severity, sheet_name, field$id, stage = "content")
        if (kind == "reference") {
          binding <- field$reference
          key <- paste(binding$catalogue, binding$table, binding$lookup, sep = "/")
          lookup <- lookups[[key]]
          if (is.null(lookup)) stop("Resolve named lookups before generating rules: ", field$id, call. = FALSE)
          rule$ignore_case <- lookup$ignore_case
          rule$value <- list(id = key, matching = lookup$matching)
        } else if (kind %in% bound_controls && is.list(declaration)) {
          rule$value <- if (kind %in% c("minimum_field", "maximum_field")) declaration$field else declaration$value
          if (isTRUE(declaration$exclusive)) rule$exclusive <- TRUE
        } else if (kind == "pattern") {
          rule$value <- pattern$value
        } else if (generated_rule_requires_value(kind)) {
          rule$value <- declaration
          if (kind == "sequence") {
            rule$value$severity <- NULL
            rule$value$pattern <- pattern$value
          }
          if (kind == "enum") rule$ignore_case <- field$enum_ignore_case
        }
        generated[[length(generated) + 1L]] <- rule
      }
    }
    if (!is.null(sheet$primary_key)) {
      key_ids <- paste(sheet_name, primary_key, sep = ".")
      rule <- create_generated_rule_descriptor(paste(sheet_name, "primary_key_unique", sep = "/"),
        "primary_key_unique", sheet = sheet_name, stage = "content")
      rule$value <- sheet$primary_key
      rule$key_fields <- execution_fields[key_ids]
      generated[[length(generated) + 1L]] <- rule
    }
    for (kind in c("unique_key", "at_least_one")) {
      declaration <- sheet[[kind]]
      if (is.null(declaration)) next
      selected <- if (kind == "at_least_one") declaration$fields else declaration
      severity <- if (kind == "at_least_one" && !is.null(declaration$severity)) declaration$severity else "error"
      rule <- create_generated_rule_descriptor(paste(sheet_name, kind, sep = "/"), kind,
                          severity = severity, sheet = sheet_name, stage = "content")
      rule$value <- selected
      rule$key_fields <- execution_fields[paste(sheet_name, unlist(selected, use.names = FALSE), sep = ".")]
      generated[[length(generated) + 1L]] <- rule
    }
    if (!is.null(sheet$parent_key)) {
      rule <- create_generated_rule_descriptor(paste(sheet_name, "parent_key", sep = "/"), "parent_key",
                          sheet = sheet_name, stage = "content")
      rule$value <- sheet$parent_key
      key_ids <- paste(sheet_name, unlist(sheet$parent_key$fields, use.names = FALSE), sep = ".")
      rule$key_fields <- execution_fields[key_ids]
      generated[[length(generated) + 1L]] <- rule
    }
  }
  all_rules <- c(generated, unname(rules))
  structural <- vapply(all_rules, function(rule) rule$stage == "structure", logical(1))
  all_rules <- c(all_rules[structural], all_rules[!structural])
  ids <- vapply(all_rules, function(rule) rule$id, character(1))
  if (anyDuplicated(ids)) stop("Duplicate rule IDs: ", paste(unique(ids[duplicated(ids)]), collapse = ", "), call. = FALSE)
  structure(list(model = model, fields = execution_fields, sheets = lapply(sheets, "[", "layout"),
                 rules = all_rules, rulesets = execution_rulesets(all_rules),
                 rules_version = NA_character_), class = "validation_plan")
}

# Reading ---------------------------------------------------------

#' Inspect the validation YAML contract
#'
#' Return the installed contract for structure, generated field, and business
#' validation files.
#' @param version Exact schema version, currently `"1.0.0"`.
#' @return A nested list read from `schema/validation-1.0.0.yaml`.
#' @examples
#' # Display the returned values.
#' read_validation_schema()$ruleset
#' @export
read_validation_schema <- function(version = "1.0.0") {
  form.model::require_nonempty_string(version, "version")
  if (version != "1.0.0") stop("Unsupported validation schema version: ", version, call. = FALSE)
  read_rules_yaml(system.file("schema/validation-1.0.0.yaml", package = "form.validation", mustWork = TRUE))
}

#' Load generated and optional business rules for a named form
#' @param name Prefix shared by the generated and business rule filenames.
#' @param directory Directory containing `<name>-generated-validation.yaml` and optionally
#'   `<name>-business-validation.yaml`.
#' @inheritParams read_validation_plan_from_rulesets
#' @param lookup_configuration Optional catalogue configuration for model metadata.
#' @param model Form model in memory. Defaults to the named model in the rules directory.
#' @param business Additional business YAML paths in execution order.
#' @return A validation plan loaded from the saved rules.
#' @export
load_named_validation_plan <- function(name, directory, checks = list(), lookup_configuration = NULL,
                                       model = form.model::load_form_model(name, directory), business = character()) {
  form.model::require_nonempty_string(name, "name")
  if (!grepl("^[A-Za-z][A-Za-z0-9._-]*$", name)) stop("expected a model name", call. = FALSE)
  if (!is.null(lookup_configuration))
    model <- form.model::resolve_form_catalogue_lookups(model, lookup_configuration)
  if (!is.character(business) || anyNA(business) || any(!nzchar(business)))
    stop("business must contain explicit YAML filenames", call. = FALSE)
  generated <- file.path(directory, paste0(name, "-generated-validation.yaml"))
  packaged_business <- file.path(directory, paste0(name, "-business-validation.yaml"))
  paths <- c(generated, if (file.exists(packaged_business)) packaged_business, business)
  read_validation_plan_from_rulesets(paths, model, checks = checks)
}

#' Read a validation plan from explicit rule files
#' @param paths YAML paths in execution order, generated file first, then business files.
#' @param model In-memory form model supplying the positions of fields and the callback context.
#' @param checks Named functions for business rules. Use `rule_<stage>_<control>`
#'   for validation callbacks and `check_rule_<stage>_<control>` for optional
#'   settings checks performed during plan loading.
#' @return A `validation_plan` for [`validate_data()`][form.validation::validate_data].
#' @details Reads the saved structure and ordered rules. The model locates fields.
#'   The YAML supplies the checks and their settings.
#'   Business rule IDs use `<sheet_name>/<control>` or `<sheet_name>/<field_name>/<control>`.
#'   Field rules named `pattern` in the content stage can use the built-in
#'   callback. Supply the regular expression as `value` and set `severity` if
#'   needed. Supply a named function in `checks` to bind an R callback to a
#'   business rule explicitly.
#'   For supplied callbacks, use `inputs` to bind named fields. Other rule
#'   values and the target
#'   sheet and optional field ID are passed in `settings`.
#'   Severity defaults to `error`, and description to the rule ID.
#'   Supply the callbacks explicitly. Declare `inputs`, `context` and
#'   `settings` as named arguments. The loader rejects `...`.
#'   A signature error identifies the callback, rule ID and missing arguments.
#'
#'   An optional settings checker receives `entry` (the parsed YAML entry),
#'   `rule` (the rule descriptor, including its target and resolved inputs),
#'   and `context` (the model’s `sheets` and `fields`).
#'   Signal an error to reject the declaration. The loader ignores the return
#'   value and includes the rule ID and checker name in any error.
#' @seealso [`load_named_validation_plan()`][form.validation::load_named_validation_plan], [`read_validation_schema()`][form.validation::read_validation_schema]
#' @export
read_validation_plan_from_rulesets <- function(paths, model, checks = list()) {
  if (!is.character(paths) || !length(paths) || anyNA(paths) || any(!nzchar(paths))) {
    stop("paths must contain explicit YAML filenames", call. = FALSE)
  }
  form.model::require_unique_named_list(checks, "checks")
  if (any(!vapply(checks, is.function, logical(1)))) stop("checks must contain functions", call. = FALSE)
  documents <- lapply(paths, read_and_check_validation_ruleset)
  versions <- vapply(documents, `[[`, character(1), "rules_version")
  if (length(unique(versions)) != 1L) stop("Different rules_version values", call. = FALSE)
  version <- versions[[1L]]
  plan <- bind_generated_rules(documents, model)
  business <- bind_business_rules(documents[-1L], plan$sheets, plan$fields, checks)
  ids <- c(vapply(plan$rules, `[[`, character(1), "id"),
           vapply(business, `[[`, character(1), "id"))
  if (anyDuplicated(ids)) stop("Duplicate rule IDs across validation files", call. = FALSE)
  plan$rules <- c(plan$rules, business)
  structural <- vapply(plan$rules, function(rule) rule$stage == "structure", logical(1))
  plan$rules <- c(plan$rules[structural], plan$rules[!structural])
  plan$rulesets <- execution_rulesets(plan$rules)
  plan$rules_version <- version
  plan
}

# Writing ---------------------------------------------------------

#' Write validation rules for a named form model
#' @param name Prefix of `<name>-form.yaml`.
#' @param directory Directory containing the model.
#' @param version Version shared by all validation files.
#' @param overwrite Replace existing generated files; defaults to `FALSE`.
#' @return Generated ruleset path, invisibly. Business files are untouched.
#' @seealso [`write_validation_rules()`][form.validation::write_validation_rules], [`load_named_validation_plan()`][form.validation::load_named_validation_plan]
#' @param lookup_configuration Optional reference lookup definitions, resolved before generation.
#' @export
write_named_validation_rules <- function(name, directory, version = "1.0.0", overwrite = FALSE, lookup_configuration = NULL) {
  model <- form.model::load_form_model(name, directory)
  if (!is.null(lookup_configuration))
    model <- form.model::resolve_form_catalogue_lookups(model, lookup_configuration)
  write_validation_rules(model, file.path(directory, paste0(name, "-generated-validation.yaml")),
    version = version, overwrite = overwrite)
}

#' Write model-derived validation files
#' @param model Checked form.model model.
#' @param generated_path Output YAML path for generated structure and content rules.
#' @param version Version shared by all validation files.
#' @param overwrite Replace existing matching generated files; defaults to `FALSE`.
#' @return The generated path, invisibly.
#' @details Business rules belong in a separate file. Generated rules use compact YAML;
#'   edit the form and regenerate when its definition changes.
#'   Each generation uses the model's enum settings and the resolved catalogue
#'   lookups. The generated file records `ignore_case: false` for case-sensitive
#'   comparisons and omits the option for the case-insensitive default.
#'   It writes any non-default finding severity on the rule itself.
#' @seealso [`write_named_validation_rules()`][form.validation::write_named_validation_rules], [`read_validation_plan_from_rulesets()`][form.validation::read_validation_plan_from_rulesets]
#' @export
write_validation_rules <- function(model, generated_path, version = "1.0.0", overwrite = FALSE) {
  form.model::require_nonempty_string(generated_path, "generated_path")
  form.model::require_nonempty_string(version, "version")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite))
    stop("overwrite must be TRUE or FALSE", call. = FALSE)
  if (file.exists(generated_path)) {
    if (!overwrite) stop("File exists: ", generated_path, call. = FALSE)
    previous <- read_and_check_validation_ruleset(generated_path)
    if (!any(grepl("^[^/]+/sheet_(column_count|minimum_row_count|present)$", names(previous$stages$structure))))
      stop("Only a generated ruleset can be replaced", call. = FALSE)
  }
  plan <- create_validation_plan(model)
  header <- list(schema_version = "1.0.0", rules_version = version, model = rules_model_identity(model))
  lines <- c(sub("\n$", "", yaml::as.yaml(header)), "stages:")
  for (stage in c("structure", "content")) {
    entries <- generated_rule_entries(plan, stage)
    lines <- c(lines, paste0("  ", stage, if (length(entries)) ":" else ": {}"))
    rules <- Filter(function(rule) rule$stage == stage, plan$rules)
    sheet_names <- vapply(rules, function(rule) if (is.null(rule$sheet)) "" else rule$sheet, character(1))
    blocks <- split(rules, factor(sheet_names, levels = unique(sheet_names)))
    for (sheet in names(blocks)) {
      block <- blocks[[sheet]]
      severity <- vapply(block, `[[`, character(1), "severity")
      errors <- sum(severity == "error")
      warnings <- sum(severity == "warning")
      lines <- c(lines, sprintf("    # Sheet %s (%d %s, %d %s, %d info)", sheet,
        errors, if (errors == 1L) "error" else "errors",
        warnings, if (warnings == 1L) "warning" else "warnings", sum(severity == "info")))
      for (rule in block) {
        entry <- entries[[rule$id]]
        value <- if (identical(names(entry), "value") && is.null(names(entry$value))) entry$value else entry
        id <- rule$id
        if (!grepl("^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)+$", id))
          id <- format_rule_value_as_yaml(id)
        lines <- c(lines, paste0("    ", id, ": ", format_rule_value_as_yaml(value)))
      }
    }
  }
  writeLines(lines, generated_path, useBytes = TRUE)
  invisible(generated_path)
}
