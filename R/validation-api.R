# Public operations ---------------------------------------------------------

# Reference preparation ---------------------------------------------------------

#' Prepare reference lookups for reuse across submissions
#' @param references Named list of reference snapshots accepted by [`validate_data()`][form.validation::validate_data].
#' @param ids Character vector identifying reference snapshots to prepare.
#'   Defaults to all supplied names.
#' @return The supplied list with a private attribute containing shared indexes.
#'   Snapshot values, aliases, versions, and existing attributes are preserved.
#' @details Prepare once after loading a batch's reference snapshots, then pass
#'   the result to each [`validate_data()`][form.validation::validate_data] call. No data is read or rewritten.
#'   Indexes include canonical codes and validated aliases. Missing or malformed
#'   snapshots are recorded, but signal incomplete or failed execution only when
#'   an eligible reference rule runs after the structure gate. Unused references
#'   do not fail a submission. Changed snapshots are detected and prepared anew
#'   by the engine; call this function again to share the updated preparation.
#' @examples
#' # Prepare refs.
#' reference_values <- prepare_validation_lookups(list(stations = list(
#'   values = c("001", "002"))))
#' # Display the returned values.
#' reference_values$stations$values
#' @export
prepare_validation_lookups <- function(references, ids = names(references)) {
  form.model::require_unique_named_list(references, "references")
  if (is.null(ids)) ids <- character()
  if (!is.character(ids) || anyNA(ids) || any(!nzchar(ids))) {
    stop("ids must contain nonempty reference names", call. = FALSE)
  }
  ids <- unique(ids)
  prepared <- lapply(ids, function(id) {
    snapshot <- references[[id]]
    outcome <- tryCatch(list(exact = prepare_lookup_index_from_snapshot(id, snapshot, FALSE),
                             folded = prepare_lookup_index_from_snapshot(id, snapshot, TRUE)),
                        error = function(e) list(error = e))
    c(list(snapshot = snapshot), outcome)
  })
  attr(references, "validation_indexes") <- stats::setNames(prepared, ids)
  references
}

# Execution ---------------------------------------------------------

#' Execute a validation plan against supplied worksheet data
#'
#' Run the structure stage first. The content stage runs once the complete
#' structure stage passes. Both stages can include generated and business rules.
#' No workbook readers, network lookups, or
#' report rendering are invoked. Data, references, and configuration are caller-owned.
#' @param plan A plan from [`create_validation_plan()`][form.validation::create_validation_plan] or [`read_validation_plan_from_rulesets()`][form.validation::read_validation_plan_from_rulesets].
#'   Optional caller-owned `plan$metadata` is retained in the result unchanged.
#' @param data Named list of data frames or two-dimensional matrices, keyed by
#'   exact workbook sheet names. Retain all physical preamble rows.
#'   Column names and row names have no validation meaning. Use list columns or
#'   list matrices when a column contains mixed types; no implicit coercion is performed.
#' @param references Named list of prepared indexes from
#'   [form.model::prepare_form_catalogues()], optionally restored with [readRDS()], or lists containing `values`
#'   (string codes) and an optional `version` label. Catalogue-owned aliases
#'   are applied automatically by prepared indexes; submitted values are not rewritten.
#'   Missing lookups make affected rules incomplete; malformed catalogue values
#'   make them fail execution. Use [`prepare_validation_lookups()`][form.validation::prepare_validation_lookups] to reuse
#'   checked reference keys across submissions.
#' @param source One diagnostic label identifying the input file or submission.
#' @param config Named list of validation options.
#'   `blank_strings` defaults to `FALSE`. Set it to `TRUE` to treat `""` as absent
#'   in rules. Whitespace is preserved.
#'   `report_row_counts` defaults to `TRUE`. After structure passes, report an
#'   informational finding for each populated table and a warning for each empty
#'   table. The count uses declared data fields and excludes blank rows. Set it
#'   to `FALSE` to omit these findings.
#'   `custom` carries options for callbacks and defaults to an empty list.
#'   Unknown configuration keys are errors.
#' @param prepare_data Optional function taking `data` and returning prepared grids.
#'   Called once after structure passes, before any content check. It must preserve
#'   sheet names, order and dimensions. Errors or warnings produce a failed
#'   `data/prepare` execution record and skip content. Successful preparation adds
#'   no rule record. The default `NULL` leaves supplied values unchanged.
#' @return A `validation_result` list containing:
#'   \describe{
#'     \item{status}{`"valid"`, `"invalid"`, `"incomplete"`, or `"failed"`.
#'       Failed execution takes precedence over incomplete execution and findings.}
#'     \item{valid}{`FALSE` if any error finding exists; otherwise `NA` when
#'       execution is unfinished, or `TRUE` when all applicable checks completed.}
#'     \item{complete}{Whether execution finished without incomplete or failed rules.}
#'     \item{findings}{Data frame with `rule_id`, `severity`, `source`, `message`,
#'       `sheet`, `field`, `row`, `column`, and list columns `value` and `expected`.
#'       Coordinates are one-based physical locations; `NA` means not applicable.}
#'     \item{execution}{Data frame with `rule_id`, `stage`, `severity`, `sheet`, `field`,
#'       `status`, and `message`.
#'       Status is `completed`, `skipped`, `incomplete`, or `failed`.}
#'     \item{model}{Identity, versions, and provenance from form.model's public API.}
#'     \item{source}{Input label, also retained for submissions without findings.}
#'     \item{structure_passed}{Whether the structure gate opened for content checks.}
#'     \item{rules_version}{Version from YAML rule files, or `NA` for direct plans.}
#'     \item{metadata}{Caller metadata from the plan, or `NULL` when absent.}
#'   }
#' @details Every declared sheet is mandatory. Its absence is a validation error,
#'   while extra sheets are ignored. Empty tables have no records to
#'   check. No minimum record count or preamble extent is inferred from `start_row`.
#'   Fixed-cell worksheets are checked at their declared field addresses. Cells
#'   outside the supplied grid are treated as empty.
#'
#' Mandatory checks require a filled, non-null value. `NaN` is a type error.
#' Empty strings are values unless configured otherwise.
#' Conditional requiredness demands a filled non-null value. Nulls are ignored
#' by value constraints. Use mandatory or conditional requiredness to reject
#' empty values.
#'
#' Type failures suppress dependent value checks for that cell. Warnings and
#' errors from a rule mark execution failed. All structural checks finish, then
#' any structural error or unfinished check gates all content. Within content,
#' other checks continue, including business callbacks. Warning and
#' info findings do not make `valid` false, but incomplete execution never passes.
#' After structure passes, generated table rules report the loaded row count from
#' `start_row` as an info finding even if value preparation fails.
#' @section Errors:
#' Invalid API arguments raise errors before execution. Rule errors, warnings,
#' malformed callback results, and missing prerequisites are returned in execution
#' records rather than being confused with submitted-data validation failures.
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
#' # Prepare submission data.
#' submission_data <- list(Metadata = matrix(vector("list", 15), 5, 3),
#'              Observations = matrix(vector("list", 66), 6, 11))
#' # Set the submission identifier in its declared cell.
#' submission_data$Metadata[[2, 3]] <- "001"
#' # Set the submission date in its declared cell.
#' submission_data$Metadata[[3, 3]] <- "2026-10-03"
#' # Populate the observation header row.
#' submission_data$Observations[5, ] <- as.list(c(
#'   "STATION", "COUNT", "LENGTH", "UNIT", "ACTIVE", "OBSERVED_AT", "LATITUDE",
#'   "LONGITUDE", "OBSERVATION_ID", "QUALITY", "OBSERVER"))
#' # Populate one observation record.
#' submission_data$Observations[6, ] <- list(
#'   "001", 2L, NULL, NULL, TRUE, "2026-10-03T12:00:00Z",
#'   -20.5, 55.5, "OBS-001", 1L, "ALICE")
#' # Prepare refs.
#' reference_values <- list(
#'   "code_lists/observers/code" = list(values = "ALICE"),
#'   "code_lists/stations/code" = list(values = c("001", "002"), version = "1"))
#' # Execute validation using the prepared rules and reference values.
#' validation_result <- validate_data(
#'   validation_plan, submission_data, reference_values, source = "sample.xlsx")
#' # Display the returned values.
#' validation_result
#' # Display the validation findings.
#' validation_result$findings
#' @export
validate_data <- function(plan, data, references = list(), source = "<data>", config = list(), prepare_data = NULL) {
  if (!inherits(plan, "validation_plan") || !is.list(plan$rules) || !length(plan$rules)) {
    stop("plan must come from create_validation_plan()", call. = FALSE)
  }
  if (!is.null(prepare_data) && !is.function(prepare_data)) stop("prepare_data must be a function or NULL", call. = FALSE)
  form.model::require_unique_named_list(data, "data")
  for (name in names(data)) {
    grid <- data[[name]]
    if (!(is.data.frame(grid) || is.matrix(grid))) {
      stop("Each supplied sheet must be a data frame or matrix: ", name, call. = FALSE)
    }
  }
  form.model::require_unique_named_list(references, "references")
  form.model::require_nonempty_string(source, "source")
  config <- normalize_validation_options(config)
  sheets <- plan$sheets
  fields <- plan$fields
  rules <- plan$rules
  for (rule in rules) {
    if (rule$kind %in% names(validation_type_checks))
      fields[[rule$field]]$type <- sub("^type_", "", rule$kind)
  }
  positions <- Filter(function(rule) identical(rule$kind, "sheet_position"), rules)
  ranked <- vapply(positions, `[[`, character(1), "sheet")[order(vapply(positions, `[[`, numeric(1), "value"))]
  context <- list(expected_order = ranked[ranked %in% names(data)], actual_order = names(data)[names(data) %in% ranked],
                  model = plan$model, sheets = sheets, fields = fields, data = data,
                  references = references, config = config,
                  cache = new.env(parent = emptyenv()))
  # Expose cached field data to a callback
  # @param id Declared fully qualified field identifier.
  # @return Field metadata and prepared values from the current execution context.
  field_values <- function(id) {
    form.model::require_nonempty_string(id, "field ID")
    field <- context$fields[[id]]
    if (is.null(field)) stop("Unknown field: ", id, call. = FALSE)
    c(list(sheet = field$sheet, field = id, type = field$type), get_prepared_field_cells(field, context))
  }
  rows <- list()
  records <- list()
  structure_passed <- TRUE
  preparation_failed <- FALSE
  if (!is.null(prepare_data)) {
    if (any(vapply(rules, function(rule) rule$id == "data/prepare", logical(1)))) {
      stop("data/prepare is reserved for data preparation", call. = FALSE)
    }
    structural <- vapply(rules, function(rule) rule$stage == "structure", logical(1))
    rules <- append(rules, list(list(id = "data/prepare", kind = "prepare",
      stage = "content", severity = "error")), after = max(c(which(structural), 0L)))
  }
  for (rule in rules) {
    gated <- !identical(rule$stage, "structure") && (!structure_passed || preparation_failed)
    absent <- !rule$kind %in% c("custom", "sheet_present") && !is.null(rule$sheet) &&
      !rule$sheet %in% names(data)
    outcome <- if (gated) {
      list(status = "skipped", message = if (preparation_failed) "Data preparation failed" else
        "Structure validation did not pass", findings = NULL)
    } else if (absent) {
      list(status = "skipped", message = "Sheet is absent", findings = NULL)
    } else {
      tryCatch(withCallingHandlers({
        found <- if (identical(rule$kind, "prepare")) {
          prepared <- prepare_data(data)
          form.model::require_unique_named_list(prepared, "prepared data")
          if (!identical(names(prepared), names(data)) || any(vapply(names(data), function(name) {
            grid <- prepared[[name]]
            !(is.data.frame(grid) || is.matrix(grid)) || !identical(dim(grid), dim(data[[name]]))
          }, logical(1)))) stop("Data preparation must preserve sheet names, order and dimensions", call. = FALSE)
          data <- prepared
          context$data <- prepared
          context$cache <- new.env(parent = emptyenv())
          NULL
        } else if (identical(rule$kind, "custom")) {
          inputs <- lapply(rule$inputs, field_values)
          callback_context <- list(model = context$model, data = context$data,
            references = context$references, config = context$config, field_values = field_values)
          rule$check(inputs = inputs, context = callback_context, settings = rule$parameters)
        } else run_generated_rule(rule, context)
        list(status = "completed", message = "", findings = check_findings(found))
      }, warning = function(w) stop(conditionMessage(w), call. = FALSE)),
      validation_incomplete = function(e) list(status = "incomplete", message = conditionMessage(e),
        sheet = e$sheet, field = e$field, findings = NULL),
      error = function(e) list(status = "failed", message = conditionMessage(e), findings = NULL))
    }
    if (identical(rule$kind, "prepare")) {
      if (outcome$status %in% c("completed", "skipped")) next
      preparation_failed <- TRUE
    }
    if (identical(rule$stage, "structure") &&
        (outcome$status %in% c("incomplete", "failed") ||
         (!is.null(outcome$findings) && nrow(outcome$findings) && rule$severity == "error"))) {
      structure_passed <- FALSE
    }
    sheet <- if (is.null(outcome$sheet)) rule$sheet else outcome$sheet
    field <- if (is.null(outcome$field)) rule$field else outcome$field
    records[[length(records) + 1L]] <- data.frame(rule_id = rule$id, stage = rule$stage, severity = rule$severity,
                                                sheet = if (is.null(sheet)) NA_character_ else sheet,
                                                field = if (is.null(field)) NA_character_ else field,
                                                status = outcome$status,
                                                message = outcome$message, stringsAsFactors = FALSE)
    if (!is.null(outcome$findings) && nrow(outcome$findings)) {
      n <- nrow(outcome$findings)
      rows[[length(rows) + 1L]] <- cbind(data.frame(rule_id = rep(rule$id, n),
        severity = rep(rule$severity, n), source = rep(source, n), stringsAsFactors = FALSE), outcome$findings)
    }
  }
  if (structure_passed && config$report_row_counts)
    rows <- c(rows, table_row_count_findings(context, source))
  execution <- do.call(rbind, records)
  rownames(execution) <- NULL
  findings <- if (length(rows)) do.call(rbind, rows) else cbind(
    data.frame(rule_id = character(), severity = character(), source = character(), stringsAsFactors = FALSE),
    bind_findings(list()))
  rownames(findings) <- NULL
  complete <- all(execution$status %in% c("completed", "skipped"))
  has_errors <- any(findings$severity == "error")
  valid <- if (has_errors) FALSE else if (!complete) NA else TRUE
  status <- if (any(execution$status == "failed")) "failed" else if (!complete) "incomplete" else if (has_errors) "invalid" else "valid"
  structure(list(status = status, valid = valid, complete = complete,
                 structure_passed = structure_passed, findings = findings,
                 execution = execution, model = form.model::get_form_metadata(plan$model),
                 source = source, rules_version = plan$rules_version,
                 metadata = plan$metadata, reference_lookups = reference_evidence_definitions(plan$model), reference_provenance = attr(references, "provenance")), class = "validation_result")
}

# Findings ---------------------------------------------------------

#' Create one finding for a custom rule
#'
#' Describe one validation failure. The runner adds the rule ID, severity, and
#' source label; callbacks cannot override those fields. Combine findings with
#' `rbind()`, or return `NULL` when a rule finds no problem.
#' @param message One nonempty explanation of the problem.
#' @param sheet Workbook sheet name, or `NA_character_` for a whole-input finding.
#' @param field Model field ID, or `NA_character_` when not applicable.
#' @param row,column One-based physical coordinates, or `NA_integer_`.
#' @param value,expected Relevant actual and expected values. Stored unchanged
#'   in list columns, including `NULL`, dates, and vectors.
#' @return A one-row data frame with `message`, `sheet`, `field`, `row`, `column`,
#'   `value`, and `expected`. It is the return contract for custom rule callbacks.
#' @examples
#' # Display the returned values.
#' create_validation_finding("Count exceeds capacity", sheet = "Observations",
#'                    field = "count", row = 2, column = 3,
#'                    value = 12L, expected = 10L)
#' @export
create_validation_finding <- function(message, sheet = NA_character_, field = NA_character_,
                               row = NA_integer_, column = NA_integer_,
                               value = NULL, expected = NULL) {
  form.model::require_nonempty_string(message, "message")
  for (name in c("sheet", "field")) {
    x <- get(name)
    if (!is.character(x) || length(x) != 1L || (!is.na(x) && !nzchar(x))) {
      stop(name, " must be a name or NA_character_", call. = FALSE)
    }
  }
  for (name in c("row", "column")) {
    x <- get(name)
    if (!is.numeric(x) || length(x) != 1L ||
        (!is.na(x) && (!is.finite(x) || x < 1 || x != floor(x) || x > .Machine$integer.max))) {
      stop(name, " must be a positive integer or NA_integer_", call. = FALSE)
    }
  }
  result <- data.frame(message = message, sheet = sheet, field = field,
                       row = as.integer(row), column = as.integer(column),
                       stringsAsFactors = FALSE)
  result$value <- I(list(value))
  result$expected <- I(list(expected))
  result
}

#' Create a batch of findings without constructing individual rows
#' @param message Character messages, one or one per finding.
#' @param row Physical row numbers; their length determines the number of findings.
#' @param sheet,field Character names or `NA`, one or one per finding.
#' @param column Physical column numbers or `NA`, one or one per finding.
#' @param value,expected Lists of original values, one or one per finding.
#'   Wrap a shared vector or structured expectation in `list(...)`.
#' @return A finding data frame with the same columns as [`create_validation_finding()`][form.validation::create_validation_finding].
#'   Empty `row` produces an empty finding table. Values and order are preserved.
#' @examples
#' # Display the returned values.
#' create_validation_findings("Unknown code", row = c(6L, 9L), sheet = "Observations",
#'   field = "station", column = 1L, value = list("X", "Y"), expected = list("stations"))
#' @export
create_validation_findings <- function(message, row, sheet = NA_character_, field = NA_character_,
                                column = NA_integer_, value = list(NULL), expected = list(NULL)) {
  n <- length(row)
  # Recycle a finding column to the row count
  # @param x Vector or list of length one or the target finding count.
  # @return Unnamed values matching the finding count; other lengths raise an error.
  recycle <- function(x) {
    if (length(x) == n) return(unname(x))
    if (length(x) == 1L) return(rep(x, n))
    stop("Finding columns must have length one or length(row)", call. = FALSE)
  }
  if (!is.list(value) || !is.list(expected) || is.data.frame(value) || is.data.frame(expected)) {
    stop("value and expected must be lists", call. = FALSE)
  }
  result <- data.frame(message = recycle(message), sheet = recycle(sheet), field = recycle(field),
                       row = row, column = recycle(column), stringsAsFactors = FALSE)
  result$value <- I(recycle(value))
  result$expected <- I(recycle(expected))
  check_findings(result)
}

#' Signal that a rule lacks information needed to finish
#'
#' Use inside a custom rule when its prerequisites are unavailable. The runner
#' records incomplete execution, rather than treating unverified data as valid.
#' Ordinary errors and warnings are recorded as failed execution instead.
#' @param message One nonempty explanation of the missing prerequisite.
#' @param sheet,field Optional nonempty source identifiers locating the incomplete
#'   check. A field may identify a missing declaration, not a field in the model.
#' @return Does not return; signals a `validation_incomplete` error condition.
#' @examples
#' # Display the returned values.
#' tryCatch(signal_validation_incomplete("Reference snapshot unavailable"),
#'          validation_incomplete = function(e) conditionMessage(e))
#' @export
signal_validation_incomplete <- function(message, sheet = NULL, field = NULL) {
  form.model::require_nonempty_string(message, "message")
  if (!is.null(sheet)) form.model::require_nonempty_string(sheet, "sheet")
  if (!is.null(field)) form.model::require_nonempty_string(field, "field")
  stop(structure(list(message = message, call = NULL, sheet = sheet, field = field),
                 class = c("validation_incomplete", "error", "condition")))
}

# Result display ---------------------------------------------------------

#' Print a validation result summary
#' @param x A result from [`validate_data()`][form.validation::validate_data].
#' @param ... Additional arguments, currently ignored.
#' @return `x`, invisibly. Writes the status and finding/execution counts.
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
#' print(validate_data(create_validation_plan(reference_resolved_form_model), list()))
#' @export
print.validation_result <- function(x, ...) {
  cat("<validation_result> ", x$status, "\n", sep = "")
  cat(nrow(x$findings), "findings;", sum(x$execution$status == "completed"), "completed;",
      sum(x$execution$status == "incomplete"), "incomplete;", sum(x$execution$status == "failed"), "failed\n")
  invisible(x)
}
