# Internal helpers ---------------------------------------------------------

# Plan construction ---------------------------------------------------------

#' Describe one generated check
#' @param id,kind,severity Rule identity, operation, and finding severity.
#' @param sheet,field Model identifiers, when the check targets a sheet or field.
#' @param stage Execution stage: `"structure"` or `"content"`.
#' @return An ordinary rule descriptor consumed by the executor.
#' @keywords internal
create_generated_rule_descriptor <- function(id, kind, severity = "error", sheet = NULL, field = NULL,
                        stage = "content") {
  list(id = id, kind = kind, stage = stage, severity = severity, sheet = sheet, field = field,
    check = resolve_generated_callback(stage, kind))
}

#' Group rules into structure and content stages
#' @param rules Ordered rule descriptors.
#' @return Structure and merged content rule IDs.
#' @keywords internal
execution_rulesets <- function(rules) {
  ids <- vapply(rules, `[[`, character(1), "id")
  structural <- vapply(rules, function(rule) rule$stage == "structure", logical(1))
  list(structure = ids[structural], content = ids[!structural])
}

#' Extract portable model identity through its public API
#' @param model Checked form model.
#' @return Form ID and version.
#' @keywords internal
rules_model_identity <- function(model) {
  meta <- form.model::get_form_metadata(model)
  list(id = meta$form$id, version = meta$form$version)
}

bound_controls <- c("minimum", "maximum", "minimum_field", "maximum_field")

generated_rule_requires_value <- function(control) {
  !control %in% c("sheet_present", "mandatory", "unique", names(validation_type_checks))
}

#' Describe generated rules for serialization
#' @param plan Generated validation plan.
#' @param stage Stage to serialize.
#' @return Ordered mapping from rule IDs to values and non-default options.
#' @keywords internal
generated_rule_entries <- function(plan, stage) {
  rules <- Filter(function(rule) rule$stage == stage, plan$rules)
  entries <- lapply(rules, function(rule) {
    entry <- if (is.null(rule$value)) stats::setNames(list(), character()) else list(value = rule$value)
    if (isTRUE(rule$exclusive)) entry$exclusive <- TRUE
    if (rule$severity != "error") entry$severity <- rule$severity
    if (identical(rule$ignore_case, FALSE)) entry$ignore_case <- FALSE
    entry
  })
  stats::setNames(entries, vapply(rules, `[[`, character(1), "id"))
}

# Reading ---------------------------------------------------------

#' Validate one parsed validation document
#' @param path YAML path.
#' @return Parsed validation document with normalized rule entries.
#' @keywords internal
read_and_check_validation_ruleset <- function(path) {
  document <- read_rules_yaml(path)
  check_rule_keys(document, c("schema_version", "rules_version", "model", "stages"), path)
  check_validation_header(document, path)
  stages <- document$stages
  form.model::require_unique_named_list(stages, "stages")
  if (!length(stages) || any(!names(stages) %in% c("structure", "content")))
    stop("Expected structure or content stages", call. = FALSE)
  for (stage in names(stages)) {
    entries <- stages[[stage]]
    form.model::require_unique_named_list(entries, paste(path, stage))
    document$stages[[stage]] <- lapply(entries, function(entry) {
      if (is.null(names(entry))) list(value = entry) else entry
    })
  }
  document
}

#' Load the saved execution context and ordered rule descriptors
#' @param documents Checked rulesets in execution order.
#' @param model In-memory form model supplying field coordinates.
#' @return A validation plan with field coordinates and executable rules.
#' @keywords internal
bind_generated_rules <- function(documents, model) {
  stages <- documents[[1L]]$stages
  if (!setequal(names(stages), c("structure", "content")))
    stop("The first ruleset must contain generated structure and content stages", call. = FALSE)
  structural <- stages$structure
  identity <- rules_model_identity(model)
  for (document in documents) {
    if (!rules_equal(document$model, identity))
      stop("Validation files have different model identity/version values", call. = FALSE)
  }
  execution_sheets <- lapply(form.model::get_form_sheets(model), "[", "layout")
  sheets <- names(execution_sheets)
  fields <- lapply(form.model::get_form_fields(model), function(field) {
    field[intersect(c("id", "name", "sheet", "type", "column", "row"), names(field))]
  })
  context <- list(sheets = execution_sheets, fields = fields)
  lookups <- list()
  rules <- lapply(names(structural), function(id) {
    entry <- structural[[id]]
    target <- parse_validation_rule_id(id)
    if (target$scope != "sheet" ||
        !target$control %in% c("sheet_present", "sheet_position", "sheet_column_count", "sheet_minimum_row_count", "sheet_minimum_column_count") ||
        !target$id %in% sheets)
      stop("Unknown structural check: ", id, call. = FALSE)
    rule <- create_generated_rule_descriptor(id, target$control, sheet = target$id, stage = "structure")
    entry <- check_generated_rule(entry, rule, context)
    if (!is.null(entry$severity)) rule$severity <- entry$severity
    rule$value <- entry$value
    rule
  })
  positions <- Filter(function(rule) rule$kind == "sheet_position", rules)
  if (anyDuplicated(vapply(positions, `[[`, numeric(1), "value")))
    stop("Sheet positions must be unique", call. = FALSE)
  entries <- stages$content
  typed_fields <- character()
  for (id in names(entries)) {
    entry <- entries[[id]]
    parsed <- parse_validation_rule_id(id)
    target <- parsed$id
    kind <- parsed$control
    severity <- if (is.null(entry$severity)) "error" else entry$severity
    if (parsed$scope == "field" && identical(fields[[target]]$sheet, parsed$sheet) &&
        kind %in% c(names(validation_type_checks), "mandatory", "required_field", "enum", "reference",
          "minimum", "maximum", "minimum_field", "maximum_field", "pattern", "sequence", "unique")) {
      rule <- create_generated_rule_descriptor(id, kind, severity, fields[[target]]$sheet, target)
      entry <- check_generated_rule(entry, rule, context)
      if (isTRUE(entry$exclusive)) rule$exclusive <- TRUE
      if (kind %in% names(validation_type_checks)) {
        if (target %in% typed_fields)
          stop("Multiple type checks for field: ", target, call. = FALSE)
        typed_fields <- c(typed_fields, target)
      }
      if (kind == "reference") {
        rule$ignore_case <- !identical(entry$ignore_case, FALSE)
        key <- entry$value$id
        parts <- strsplit(key, "/", fixed = TRUE)[[1L]]
        label <- attr(model, "reference_lookups", exact = TRUE)[[key]]$catalogue_label
        if (is.null(label)) label <- parts[1L]
        lookups[[key]] <- list(catalogue = parts[1L], table = parts[2L], name = parts[3L],
          column = parts[3L], catalogue_label = label, matching = entry$value$matching,
          ignore_case = rule$ignore_case)
      }
      if (kind == "enum" && identical(entry$ignore_case, FALSE)) rule$ignore_case <- FALSE
    } else if (parsed$scope == "sheet" && target %in% sheets &&
        kind %in% c("primary_key_unique",
          "parent_key", "unique_key", "at_least_one")) {
      rule <- create_generated_rule_descriptor(id, kind, severity, sheet = target)
      entry <- check_generated_rule(entry, rule, context)
      rule$value <- entry$value
      rule$key_fields <- entry$key_fields
    } else stop("Unknown generated rule: ", id, call. = FALSE)
    rule$value <- entry$value
    rules[[length(rules) + 1L]] <- rule
  }
  attr(model, "reference_lookups") <- lookups
  structure(list(model = model, fields = fields, sheets = execution_sheets, rules = rules),
    class = "validation_plan")
}

#' Bind business rules to callbacks
#' @param documents Parsed rulesets.
#' @param sheets,fields Named sheet and field definitions from the model.
#' @param checks Named callback functions.
#' @return Business rules in document order.
#' @keywords internal
bind_business_rules <- function(documents, sheets, fields, checks) {
  rules <- list()
  context <- list(sheets = sheets, fields = fields)
  for (document in documents) for (stage in names(document$stages)) {
    entries <- document$stages[[stage]]
    check_custom_rules(entries, stage)
    for (id in names(entries)) {
      rule <- entries[[id]]
      target <- parse_validation_rule_id(id)
      if (target$scope == "field") {
        field <- fields[[target$id]]
        if (!identical(field$sheet, target$sheet)) stop("Unknown business-rule field: ", target$id, call. = FALSE)
        sheet <- field$sheet
      } else {
        if (!target$id %in% names(sheets)) stop("Unknown business-rule sheet: ", target$id, call. = FALSE)
        sheet <- target$id
        field <- NULL
      }
      name <- validation_callback_name(stage, target$control)
      check <- checks[[name]]
      severity <- if (is.null(rule$severity)) "error" else rule$severity
      description <- if (is.null(rule$description)) id else rule$description
      if (is.null(check) && stage == "content" && target$control == "pattern") {
        if (is.null(field))
          stop(id, ": pattern requires a field target", call. = FALSE)
        descriptor <- create_generated_rule_descriptor(id, "pattern", severity, sheet, field$id)
        descriptor$description <- description
        entry <- rule[setdiff(names(rule), "description")]
        descriptor$value <- check_generated_rule(entry, descriptor, context)$value
        rules[[length(rules) + 1L]] <- descriptor
        next
      }
      if (is.null(check)) stop("Missing custom check: ", name, " (", id, ")", call. = FALSE)
      arguments <- names(formals(check))
      missing_arguments <- setdiff(c("inputs", "context", "settings"), arguments)
      signature_issues <- c(
        if ("..." %in% arguments) "'...' is not allowed.",
        if (length(missing_arguments)) paste0("Missing arguments: ", paste(missing_arguments, collapse = ", "))
      )
      if (length(signature_issues)) {
        stop("Invalid callback signature: ", name, " (", id, "). ",
          paste(signature_issues, collapse = " "), call. = FALSE)
      }
      inputs <- if (is.null(rule$inputs)) list() else rule$inputs
      form.model::require_unique_named_list(inputs, paste(id, "inputs"))
      for (input in inputs) {
        form.model::require_nonempty_string(input, "input field ID")
        if (!input %in% names(fields)) stop("Unknown business-rule input field: ", input, " (", id, ")", call. = FALSE)
      }
      settings <- rule[setdiff(names(rule), c("severity", "description", "inputs"))]
      settings$sheet <- sheet
      settings$field <- field$id
      descriptor <- create_validation_rule(
        id, check, severity, description, parameters = settings, stage = stage, inputs = inputs)
      descriptor$sheet <- sheet
      descriptor$field <- field$id
      checker_name <- paste0("check_", name)
      checker <- checks[[checker_name]]
      if (!is.null(checker)) {
        tryCatch(checker(rule, descriptor, context), error = function(error) {
          stop("Invalid settings for ", id, " (", checker_name, "): ",
            conditionMessage(error), call. = FALSE)
        })
      }
      rules[[length(rules) + 1L]] <- descriptor
    }
  }
  rules
}

check_rule_field_names <- function(keys, label) {
  if (!is.list(keys) || !length(keys) || !is.null(names(keys)))
    stop(label, ": expected a nonempty list of field names", call. = FALSE)
  for (key in keys) form.model::require_nonempty_string(key, paste(label, "field name"))
  duplicate <- anyDuplicated(keys)
  if (duplicate) stop(label, ": duplicate field: ", keys[[duplicate]], call. = FALSE)
}

resolve_rule_fields <- function(keys, sheet, fields, label) {
  ids <- paste(sheet, unlist(keys, use.names = FALSE), sep = ".")
  selected <- fields[ids]
  on_sheet <- vapply(selected, function(field) identical(field$sheet, sheet), logical(1))
  if (!length(keys) || !all(on_sheet))
    stop(label, ": unknown key field on ", sheet, ": ", paste(ids[!on_sheet], collapse = ", "), call. = FALSE)
  selected
}

check_rule_pattern <- function(pattern, id, setting) {
  form.model::require_nonempty_string(pattern, paste(id, setting))
  tryCatch(suppressWarnings(grepl(pattern, "", perl = TRUE)),
    error = function(e) stop(id, ": invalid ", setting, ": ", conditionMessage(e), call. = FALSE))
}

#' Check one generated YAML declaration when binding a saved plan
#' @param entry Parsed YAML declaration for this rule.
#' @param rule Rule descriptor identifying the stage, control and target.
#' @param context Model sheets and fields for resolving rule settings.
#' @return The checked entry with any resolved settings or key fields.
#' @keywords internal
check_generated_rule <- function(entry, rule, context) {
  id <- rule$id
  stage <- rule$stage
  form.model::require_unique_named_list(entry, paste(stage, id))
  requires_value <- generated_rule_requires_value(rule$kind)
  if (requires_value && is.null(entry$value))
    stop(stage, ": generated rule requires a value: ", id, call. = FALSE)
  if (!requires_value && "value" %in% names(entry))
    stop(stage, ": generated rule takes no value; use {} or specify severity: ", id, call. = FALSE)
  if (!is.null(entry$severity) && !entry$severity %in% c("error", "warning", "info"))
    stop(stage, ": generated severity must be error, warning, info or omitted: ", id, call. = FALSE)

  name <- paste0("check_", validation_callback_name(stage, rule$kind))
  check <- get0(name, envir = environment(check_generated_rule), mode = "function", inherits = FALSE)
  if (is.null(check)) return(check_rule_options(entry, rule))
  check(entry, rule, context)
}

# All generated rules allow severity. Some also accept a named boolean option.
check_rule_options <- function(entry, rule, flags = character()) {
  if (length(setdiff(names(entry), c("value", "severity", flags))))
    stop(rule$stage, ": unexpected properties for generated rule: ", rule$id, call. = FALSE)
  for (name in intersect(flags, names(entry))) {
    value <- entry[[name]]
    if (!is.logical(value) || length(value) != 1L || is.na(value))
      stop(rule$stage, ": ", name, " must be true or false: ", rule$id, call. = FALSE)
  }
  entry
}

#' Check structural and business rule entries
#' The rule ID declares the callback and its location.
#' @param rules Expanded custom-rule mappings, or `NULL`.
#' @param path Source path for errors.
#' @return Invisible `NULL`, or an error.
#' @keywords internal
check_custom_rules <- function(rules, path) {
  for (id in names(rules)) {
    form.model::require_nonempty_string(id, paste(path, "rule ID"))
    rule <- rules[[id]]
    form.model::require_unique_named_list(rule, paste(path, "rule", id))
    if (any(c("check", "sheet", "field") %in% names(rule))) {
      stop(path, ": check, sheet and field belong in the rule ID: ", id, call. = FALSE)
    }
    if (!is.null(rule$severity)) {
      form.model::require_nonempty_string(rule$severity, paste(path, id, "severity"))
      if (!rule$severity %in% c("error", "warning", "info")) {
        stop(path, ": unsupported severity for ", id, call. = FALSE)
      }
    }
    if (!is.null(rule$description)) form.model::require_nonempty_string(rule$description, paste(path, id, "description"))
  }
  invisible(NULL)
}

#' Check shared validation document metadata
#' @param document Parsed process or ruleset.
#' @param path Source path for errors.
#' @return Invisible `NULL`, or an error for unsupported or mismatched metadata.
#' @keywords internal
check_validation_header <- function(document, path) {
  for (key in c("schema_version", "rules_version")) form.model::require_nonempty_string(document[[key]], paste(path, key))
  if (document$schema_version != "1.0.0") stop(path, ": unsupported schema_version", call. = FALSE)
  check_rule_keys(document$model, c("id", "version"), paste(path, "model"))
  for (key in c("id", "version")) form.model::require_nonempty_string(document$model[[key]], key)
  invisible(NULL)
}

#' Read a single YAML rule document without executing expressions
#' @param path Explicit UTF-8 YAML file path.
#' @return Parsed values, preserving sequences as lists and null values.
#' @keywords internal
read_rules_yaml <- function(path) {
  form.model::require_nonempty_string(path, "path")
  if (!file.exists(path) || dir.exists(path)) stop("Missing YAML file: ", path, call. = FALSE)
  tryCatch({
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    if (any(grepl("^(---|\\.\\.\\.)([[:space:]]|$)", lines))) {
      stop("Document markers are unsupported; use one YAML document per file", call. = FALSE)
    }
    problem <- NULL
    handlers <- list(seq = identity, expr = function(x) {
      problem <<- "Expression tags are unsupported"
      x
    }, map = function(x) {
      keys <- attr(x, "keys")
      valid <- vapply(keys, function(k) is.character(k) && length(k) == 1L && !is.na(k), logical(1))
      if (!all(valid)) problem <<- "Mapping keys must be strings"
      if (all(valid) && anyDuplicated(unlist(keys))) problem <<- "Duplicate mapping keys are unsupported"
      attr(x, "keys") <- NULL
      if (all(valid)) names(x) <- vapply(keys, identity, character(1))
      x
    })
    result <- withCallingHandlers(yaml::yaml.load(paste(lines, collapse = "\n"),
      as.named.list = FALSE, handlers = handlers, eval.expr = FALSE),
      warning = function(w) stop(conditionMessage(w), call. = FALSE))
    if (!is.null(problem)) stop(problem, call. = FALSE)
    result
  }, error = function(e) stop(path, ": ", conditionMessage(e), call. = FALSE))
}

#' Check the exact keys of a schema mapping
#' @param x Mapping to check.
#' @param keys Required and allowed keys, as a vector or list.
#' @param label Diagnostic file and document location.
#' @return Invisibly `NULL`, or a load error.
#' @keywords internal
check_rule_keys <- function(x, keys, label) {
  form.model::require_unique_named_list(x, label)
  keys <- unlist(keys, use.names = FALSE)
  if (!setequal(names(x), keys)) {
    stop(label, ": expected keys: ", paste(keys, collapse = ", "), call. = FALSE)
  }
  invisible(NULL)
}

#' Compare YAML values independently of mapping order and integer storage
#' @param x,y Parsed values; sequences remain ordered.
#' @return One logical value. Scalar types and sequence order are significant.
#' @keywords internal
rules_equal <- function(x, y) {
  if (is.list(x) && is.list(y)) {
    if (length(x) != length(y) || is.null(names(x)) != is.null(names(y))) return(FALSE)
    if (!is.null(names(x))) {
      if (!setequal(names(x), names(y))) return(FALSE)
      y <- y[names(x)]
    }
    return(all(vapply(seq_along(x), function(i) rules_equal(x[[i]], y[[i]]), logical(1))))
  }
  if (is.numeric(x) && is.numeric(y)) return(identical(as.double(x), as.double(y)))
  identical(x, y)
}

#' Parse the scope, target and control of a YAML rule
#' @param id Rule ID of the form `<sheet_name>/<control>` or
#'   `<sheet_name>/<field_name>/<control>`.
#' @return A list containing the scope, sheet, target ID and control.
#' @keywords internal
parse_validation_rule_id <- function(id) {
  if (!grepl("^[^/]+/([^/]+/)?[A-Za-z][A-Za-z0-9_]*$", id)) {
    stop("Expected <sheet>/<control> or <sheet>/<field>/<control>: ", id, call. = FALSE)
  }
  parts <- strsplit(id, "/", fixed = TRUE)[[1L]]
  scope <- if (length(parts) == 2L) "sheet" else "field"
  target <- if (scope == "sheet") parts[[1L]] else paste(parts[1:2], collapse = ".")
  list(scope = scope, sheet = parts[[1L]], id = target, control = parts[[length(parts)]])
}

# Writing ---------------------------------------------------------

#' Serialize a generated parameter as a single-line YAML value
#' @param value Scalar or sequence of scalars from the checked form.
#' @return One flow-style YAML string, preserving scalar types and escaping text.
#' @keywords internal
format_rule_value_as_yaml <- function(value) {
  if (is.null(value)) return("null")
  if (is.list(value)) {
    if (!length(value)) return(if (is.null(names(value))) "[]" else "{}")
    if (!is.null(names(value))) return(paste0("{", paste(paste0(
      vapply(names(value), format_rule_value_as_yaml, character(1)), ": ",
      vapply(value, format_rule_value_as_yaml, character(1))), collapse = ", "), "}"))
    return(paste0("[", paste(vapply(value, format_rule_value_as_yaml, character(1)), collapse = ", "), "]"))
  }
  if (is.logical(value)) return(if (value) "true" else "false")
  if (is.character(value)) return(encodeString(value, quote = '"'))
  trimws(yaml::as.yaml(value, precision = 17))
}
