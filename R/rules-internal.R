# Internal helpers ---------------------------------------------------------

# Plan construction ---------------------------------------------------------

#' Describe one generated check
#' @param id,kind,severity Rule identity, operation, and finding severity.
#' @param sheet,field Model identifiers, when the check targets a sheet or field.
#' @param stage Execution stage: `"structure"`, `"fields"`, or `"business"`.
#' @return An ordinary rule descriptor consumed by the executor.
#' @keywords internal
create_generated_rule_descriptor <- function(id, kind, severity = "error", sheet = NULL, field = NULL,
                        stage = "fields") {
  list(id = id, kind = kind, stage = stage, severity = severity, sheet = sheet, field = field)
}

#' Group rules into structure and content stages
#' @param rules Ordered rule descriptors.
#' @return Structure and merged content rule IDs.
#' @keywords internal
execution_rulesets <- function(rules) {
  ids <- vapply(rules, `[[`, character(1), "id")
  structural <- vapply(rules, function(rule) rule$stage == "structure", logical(1))
  list(structure = ids[structural], fields = ids[!structural])
}

#' Extract portable model identity through its public API
#' @param model Checked form model.
#' @return Form ID and version.
#' @keywords internal
rules_model_identity <- function(model) {
  meta <- form.model::get_form_metadata(model)
  list(id = meta$form$id, version = meta$form$version)
}

#' Describe generated field rules for serialization
#' @param plan Generated validation plan.
#' @param stage Stage to serialize.
#' @return Ordered mapping from rule IDs to values and non-default options.
#' @keywords internal
generated_rule_entries <- function(plan, stage) {
  rules <- Filter(function(rule) rule$stage == stage, plan$rules)
  entries <- lapply(rules, function(rule) {
    entry <- list(value = rule$value)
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
  if (!length(stages) || any(!names(stages) %in% c("structure", "fields")))
    stop("Expected structure or fields stages", call. = FALSE)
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
  if (!setequal(names(stages), c("structure", "fields")))
    stop("The first ruleset must contain generated structure and fields stages", call. = FALSE)
  structural <- stages$structure
  check_generated_rules(structural, "structure")
  check_generated_rules(stages$fields, "fields")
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
  lookups <- list()
  rules <- lapply(names(structural), function(id) {
    entry <- structural[[id]]
    value <- entry$value
    parts <- strsplit(id, "/", fixed = TRUE)[[1L]]
    if (length(parts) != 3L || parts[1L] != "sheet" ||
        !parts[3L] %in% c("present", "position", "column_count", "minimum_row_count", "minimum_column_count") ||
        !parts[2L] %in% sheets)
      stop("Unknown structural check: ", id, call. = FALSE)
    if (parts[3L] == "present") {
      if (!isTRUE(value)) stop("Expected true for ", id, call. = FALSE)
    } else if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
        value < 1 || value != trunc(value))
      stop("Expected a positive dimension or position for ", id, call. = FALSE)
    rule <- create_generated_rule_descriptor(id, parts[3L], sheet = parts[2L], stage = "structure")
    if (!is.null(entry$severity)) rule$severity <- entry$severity
    rule$value <- value
    rule
  })
  positions <- Filter(function(rule) rule$kind == "position", rules)
  if (anyDuplicated(vapply(positions, `[[`, numeric(1), "value")))
    stop("Sheet positions must be unique", call. = FALSE)
  entries <- stages$fields
  for (id in names(entries)) {
    entry <- entries[[id]]
    parts <- strsplit(id, "/", fixed = TRUE)[[1L]]
    if (length(parts) != 3L) stop("Invalid generated rule ID: ", id, call. = FALSE)
    target <- parts[2L]
    kind <- parts[3L]
    severity <- if (is.null(entry$severity)) "error" else entry$severity
    if (parts[1L] == "field" && target %in% names(fields) &&
        kind %in% c("mandatory", "type", "required_field", "enum", "reference",
          "minimum", "maximum", "maximum_field", "pattern", "sequence", "unique")) {
      rule <- create_generated_rule_descriptor(id, kind, severity, fields[[target]]$sheet, target)
      if (kind == "reference") {
        rule$ignore_case <- !identical(entry$ignore_case, FALSE)
        key <- entry$value$id
        parts <- strsplit(key, "/", fixed = TRUE)[[1L]]
        if (length(parts) != 3L) stop("Invalid lookup ID: ", key, call. = FALSE)
        label <- attr(model, "reference_lookups", exact = TRUE)[[key]]$catalogue_label
        if (is.null(label)) label <- parts[1L]
        lookups[[key]] <- list(catalogue = parts[1L], table = parts[2L], name = parts[3L],
          column = parts[3L], catalogue_label = label, matching = entry$value$matching,
          ignore_case = rule$ignore_case)
      }
      if (kind == "enum" && identical(entry$ignore_case, FALSE)) rule$ignore_case <- FALSE
    } else if (parts[1L] == "sheet" && target %in% sheets &&
        kind %in% c("row_count", "primary_key_unique",
          "parent_key", "unique_key", "at_least_one")) {
      rule <- create_generated_rule_descriptor(id, kind, severity, sheet = target)
      rule$value <- entry$value
      if (kind != "row_count") {
        keys <- if (kind == "parent_key") entry$value$fields else entry$value
        key_ids <- paste(target, unlist(keys, use.names = FALSE), sep = ".")
        if (!length(keys) || !all(key_ids %in% names(fields)))
          stop("Unknown key field in saved rule: ", id, call. = FALSE)
        rule$key_fields <- fields[key_ids]
      }
    } else stop("Unknown generated rule: ", id, call. = FALSE)
    rule$value <- entry$value
    rules[[length(rules) + 1L]] <- rule
  }
  attr(model, "reference_lookups") <- lookups
  structure(list(model = model, fields = fields, sheets = execution_sheets, rules = rules),
    class = "validation_plan")
}

#' Bind custom rules to callbacks
#' @param documents Parsed rulesets.
#' @param field_ids Saved field identifiers.
#' @param checks Named callback functions.
#' @return Custom rules in document order.
#' @keywords internal
bind_custom_rules <- function(documents, field_ids, checks) {
  rules <- list()
  for (document in documents) for (stage in names(document$stages)) {
    entries <- document$stages[[stage]]
    check_custom_rules(entries, stage)
    for (id in names(entries)) {
      rule <- entries[[id]]
      target <- parse_business_rule_id(id)
      check <- checks[[target$check]]
      if (is.null(check)) stop("Missing custom check: ", target$check, " (", id, ")", call. = FALSE)
      if (!is.null(target$field) && !target$field %in% field_ids) {
        stop("Unknown business-rule field: ", target$field, call. = FALSE)
      }
      severity <- if (is.null(rule$severity)) "error" else rule$severity
      description <- if (is.null(rule$description)) id else rule$description
      parameters <- rule[setdiff(names(rule), c("severity", "description"))]
      if (!is.null(target$field)) parameters$field <- target$field
      rules[[length(rules) + 1L]] <- create_validation_rule(
        id, check, severity, description, parameters, stage = stage)
    }
  }
  rules
}

#' Check generated rule entries
#' @param rules Expanded field-rule mappings.
#' @param path Source path for errors.
#' @return Invisible `NULL`, or an error.
#' @keywords internal
check_generated_rules <- function(rules, path) {
  for (id in names(rules)) {
    rule <- rules[[id]]
    form.model::require_unique_named_list(rule, paste(path, id))
    allowed <- c("value", "severity", if (grepl("/(enum|reference)$", id)) "ignore_case")
    if (!"value" %in% names(rule) || length(setdiff(names(rule), allowed))) {
      stop(path, ": generated rule requires value and optional severity: ", id, call. = FALSE)
    }
    if ("ignore_case" %in% names(rule) &&
        (!is.logical(rule$ignore_case) || length(rule$ignore_case) != 1L || is.na(rule$ignore_case))) {
      stop(path, ": ignore_case must be true or false: ", id, call. = FALSE)
    }
    if (!is.null(rule$severity) && !rule$severity %in% c("error", "warning", "info")) {
      stop(path, ": generated severity must be error, warning, info or omitted: ", id, call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Check structural and business rule entries
#' A field in the rule ID is an executable target and must exist in the model.
#' A `sheet`/`field` pair in the mapping is callback location metadata and may
#' identify an absent source declaration. The two field forms cannot be combined.
#' @param rules Expanded custom-rule mappings, or `NULL`.
#' @param path Source path for errors.
#' @return Invisible `NULL`, or an error.
#' @keywords internal
check_custom_rules <- function(rules, path) {
  for (id in names(rules)) {
    form.model::require_nonempty_string(id, paste(path, "rule ID"))
    rule <- rules[[id]]
    form.model::require_unique_named_list(rule, paste(path, "rule", id))
    target <- parse_business_rule_id(id)
    if ("check" %in% names(rule)) {
      stop(path, ": callback identifiers belong in the rule ID: ", id, call. = FALSE)
    }
    if ("field" %in% names(rule)) {
      if (!is.null(target$field)) {
        stop(path, ": executable field targets belong in the rule ID; remove the duplicate field property: ", id, call. = FALSE)
      }
      form.model::require_nonempty_string(rule$sheet, paste(path, id, "sheet"))
      form.model::require_nonempty_string(rule$field, paste(path, id, "field"))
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

#' Read a business callback and optional field from its rule ID
#' @param id `<namespace>/<field>/<callback>` or `<namespace>/<callback>`.
#' @return Callback name and optional field ID.
#' @keywords internal
parse_business_rule_id <- function(id) {
  if (!grepl("^[A-Za-z][A-Za-z0-9_.-]*/([A-Za-z][A-Za-z0-9_.-]*/)?[A-Za-z][A-Za-z0-9_.-]*$", id)) {
    stop("Business rule ID must be namespace/[field/]callback: ", id, call. = FALSE)
  }
  parts <- strsplit(id, "/", fixed = TRUE)[[1L]]
  list(check = parts[[length(parts)]], field = if (length(parts) == 3L) parts[[2L]] else NULL)
}

# Writing ---------------------------------------------------------

#' Serialize a generated parameter as a single-line YAML value
#' @param value Scalar or sequence of scalars from the checked form.
#' @return One flow-style YAML string, preserving scalar types and escaping text.
#' @keywords internal
format_rule_value_as_yaml <- function(value) {
  if (is.null(value)) return("null")
  if (is.list(value)) {
    if (!is.null(names(value))) return(paste0("{", paste(paste0(
      vapply(names(value), format_rule_value_as_yaml, character(1)), ": ",
      vapply(value, format_rule_value_as_yaml, character(1))), collapse = ", "), "}"))
    return(paste0("[", paste(vapply(value, format_rule_value_as_yaml, character(1)), collapse = ", "), "]"))
  }
  if (is.logical(value)) return(if (value) "true" else "false")
  if (is.character(value)) return(encodeString(value, quote = '"'))
  trimws(yaml::as.yaml(value, precision = 17))
}
