#' Report the number of data rows
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/row_count` in the `content` stage.
#'
#' @param inputs `sheet` names the table worksheet.
#' @param context `data` supplies its worksheet grid. `sheets` supplies the
#'   layout and its first data row.
#' @param parameters Unused.
#' @return An informational finding with the row count after the preamble.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/row_count:
#'       severity: info
#' ```
#'
#' If the first data row is 6 and the grid ends at row 8, the rule records three
#' data rows as an informational finding.
#' @keywords internal
rule_content_row_count <- function(inputs, context, parameters) {
  grid <- context$data[[inputs$target$sheet]]
  layout <- context$sheets[[inputs$target$sheet]]$layout
  count <- max(0L, nrow(grid) - layout$start_row + 1L)
  create_validation_finding("Number of data rows in the table.", sheet = inputs$target$sheet,
    value = count)
}

#' Check primary-key uniqueness
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/primary_key_unique` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives its ordered
#'   field definitions. `kind` identifies the primary-key check.
#' @param context The worksheet data, field definitions and options prepare the
#'   key values. `cache` stores the parent lookup for later relationship checks.
#' @param parameters `value` lists the primary-key field names in key order.
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/primary_key_unique: ["station", "observation_id"]
#' ```
#'
#' If two rows share station `"001"` and observation ID `"OBS-001"`, the rule
#' reports both rows.
#' @keywords internal
rule_content_primary_key_unique <- function(inputs, context, parameters) {
  run_primary_key(c(inputs, parameters), context)
}

check_key_fields <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  check_rule_field_names(entry$value, rule$id)
  entry$key_fields <- resolve_rule_fields(entry$value, rule$sheet, context$fields, rule$id)
  entry
}

check_rule_content_primary_key_unique <- check_key_fields

#' Check unique-key uniqueness
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/unique_key` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives its ordered
#'   field definitions. `kind` identifies the unique-key check.
#' @param context The worksheet data, field definitions and options prepare the
#'   key values. `cache` stores the prepared keys.
#' @param parameters `value` lists the unique-key field names in key order.
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Notes/unique_key: ["station", "observation_id", "category"]
#' ```
#'
#' Two rows with the same station, observation ID and category produce two
#' findings. Rows with a missing category do not participate in this comparison.
#' @keywords internal
rule_content_unique_key <- function(inputs, context, parameters) {
  run_primary_key(c(inputs, parameters), context)
}

check_rule_content_unique_key <- check_key_fields

#' Check that each child key exists in its parent sheet
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/parent_key` in the `content` stage.
#'
#' @param inputs `sheet` names the child table and `key_fields` gives its
#'   ordered key field definitions.
#' @param context The worksheet data, field definitions and options prepare the
#'   child keys. `cache` holds the lookup from the parent primary-key check.
#' @param parameters `value$sheet` names the parent sheet and `value$fields`
#'   lists the child field names in key order.
#' @return Findings for complete, correctly typed child keys absent from the
#'   parent.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Samples/parent_key:
#'       value:
#'         sheet: Observations
#'         fields: [station, observation_id]
#' ```
#'
#' A sample with a complete station and observation ID receives a finding if
#' that pair is absent from the Observations primary key.
#' @keywords internal
rule_content_parent_key <- function(inputs, context, parameters) {
  run_parent_key(c(inputs, parameters), context)
}

check_rule_content_parent_key <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  form.model::require_unique_named_list(entry$value, paste(rule$id, "value"))
  parent <- entry$value[["sheet"]]
  if (is.null(parent)) stop(rule$id, ": missing value.sheet", call. = FALSE)
  form.model::require_nonempty_string(parent, paste(rule$id, "value.sheet"))
  if (!parent %in% names(context$sheets)) stop(rule$id, ": unknown parent sheet: ", parent, call. = FALSE)
  keys <- entry$value[["fields"]]
  check_rule_field_names(keys, paste(rule$id, "value.fields"))
  entry$key_fields <- resolve_rule_fields(keys, rule$sheet, context$fields, rule$id)
  entry
}

#' Check that populated rows supply a selected value
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/at_least_one` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives the field
#'   definitions to check.
#' @param context `fields` identifies all fields used to detect populated rows.
#'   The worksheet data, options and cache supply their prepared values.
#' @param parameters `value` lists the selected field names.
#' @return One finding per populated row where all selected fields are empty.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Notes/at_least_one:
#'       value: [category, count, confirmed]
#'       severity: warning
#' ```
#'
#' A populated note with no category, count or confirmation receives a warning.
#' A count of zero satisfies the check.
#' @keywords internal
rule_content_at_least_one <- function(inputs, context, parameters) {
  run_at_least_one(c(inputs, parameters), context)
}

check_rule_content_at_least_one <- check_key_fields

#' Check consecutive numbering within each group
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/sequence` in the `content` stage.
#'
#' @param inputs `field` describes the integer or text sequence field, including
#'   its pattern when declared.
#' @param context `fields` resolves the grouping fields. The worksheet data,
#'   options and cache supply the prepared group and sequence values.
#' @param parameters `value$start` is the initial number and `value$group_by`
#'   lists the grouping fields on the same sheet.
#' @return Findings at eligible cells with an unexpected sequence number.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Samples/sample_no/sequence:
#'       value:
#'         start: 1
#'         group_by: [station, observation_id]
#' ```
#'
#' Within one station and observation, sample numbers 1 and 3 produce a finding
#' on the second row because it should contain 2.
#' @keywords internal
rule_content_sequence <- function(inputs, context, parameters) {
  run_sequence(parameters, inputs$target, context)
}

check_rule_content_sequence <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  id <- rule$id
  settings <- entry$value
  form.model::require_unique_named_list(settings, paste(id, "value"))
  required <- c("start", "group_by")
  unknown <- setdiff(names(settings), c(required, "pattern"))
  if (length(unknown))
    stop(id, ": unknown sequence settings: ", paste(unknown, collapse = ", "), call. = FALSE)
  for (key in required) {
    if (is.null(settings[[key]])) stop(id, ": missing value.", key, call. = FALSE)
  }
  start <- settings$start
  if (!is.numeric(start) || length(start) != 1L || !is.finite(start) || start != trunc(start))
    stop(id, ": value.start must be an integer", call. = FALSE)
  check_rule_field_names(settings$group_by, paste(id, "value.group_by"))
  if ("pattern" %in% names(settings)) check_rule_pattern(settings$pattern, id, "value.pattern")
  if (!identical(context$sheets[[rule$sheet]]$layout$kind, "table"))
    stop(id, ": sequence requires a table layout", call. = FALSE)
  if (!context$fields[[rule$field]]$type %in% c("integer", "string"))
    stop(id, ": sequence requires an integer or string field", call. = FALSE)
  group_fields <- resolve_rule_fields(settings$group_by, rule$sheet, context$fields, paste(id, "value.group_by"))
  if (rule$field %in% names(group_fields)) stop(id, ": sequence cannot group by itself", call. = FALSE)
  entry
}

field_rule_findings <- function(inputs, bad, message, expected) {
  cells <- inputs$cells
  field <- inputs$target
  create_validation_findings(message, row = cells$rows[bad], sheet = field$sheet,
    field = field$id, column = cells$column, value = cells$original[bad], expected = list(expected))
}

#' Check that required cells contain a value
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/mandatory` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells$filled` marks supplied
#'   values and `cells` supplies physical coordinates.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings at empty required cells.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/mandatory: {}
#' ```
#'
#' An empty submission identifier receives a finding at its Excel cell.
#' @keywords internal
rule_content_mandatory <- function(inputs, context, parameters) {
  cells <- inputs$cells
  bad <- which(!cells$filled)
  problem <- "Mandatory value is empty"
  expected <- "filled"
  field_rule_findings(inputs, bad, problem, expected)
}

type_rule_findings <- function(inputs, check, expected, message = paste("Expected", expected)) {
  cells <- inputs$cells
  filled <- which(cells$filled)
  bad <- filled[!vapply(cells$original[filled], check, logical(1))]
  field_rule_findings(inputs, bad, message, expected)
}

#' Check that each supplied value is a text scalar.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_string`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/type_string: {}
#' ```
#'
#' Text `"001"` passes. The numeric value `1` produces a type finding.
#' @keywords internal
rule_content_type_string <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_string, "string")
}

#' Check that each supplied value is an email address.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_email`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Metadata/contact_email/type_email: {}
#' ```
#'
#' `"alice@example.org"` passes. `"alice"` produces a type finding.
#' @keywords internal
rule_content_type_email <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_email, "email")
}

#' Check that each supplied value is a finite number with no fractional part.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_integer`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/type_integer: {}
#' ```
#'
#' `2` passes. `2.5` produces a type finding.
#' @keywords internal
rule_content_type_integer <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_integer, "integer")
}

#' Check that each supplied value is a finite number.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_number`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/length/type_number: {}
#' ```
#'
#' `12.5` passes. The text `"12.5"` produces a type finding if supplied directly
#' to the rule.
#' @keywords internal
rule_content_type_number <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_number, "number")
}

#' Check that a field value is a latitude
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Each supplied value must be a finite number from -90 to 90, inclusive.
#' Coordinates use signed decimal degrees in WGS 84 (EPSG:4326).
#' Positive values indicate north and negative values indicate south.
#'
#' Four decimal places are recommended for reporting. The rule accepts any
#' decimal precision and checks the numeric value and its range.
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_latitude`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/latitude/type_latitude: {}
#' ```
#'
#' `-20.5` passes. `91` produces a type finding.
#' @keywords internal
rule_content_type_latitude <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_latitude, "latitude",
    "Expected latitude: a finite number between -90 and 90 decimal degrees (inclusive)")
}

#' Check that a field value is a longitude
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Each supplied value must be a finite number from -180 to 180, inclusive.
#' Coordinates use signed decimal degrees in WGS 84 (EPSG:4326).
#' Positive values indicate east and negative values indicate west.
#'
#' Four decimal places are recommended for reporting. The rule accepts any
#' decimal precision and checks the numeric value and its range.
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_longitude`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/longitude/type_longitude: {}
#' ```
#'
#' `55.5` passes. `181` produces a type finding.
#' @keywords internal
rule_content_type_longitude <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_longitude, "longitude",
    "Expected longitude: a finite number between -180 and 180 decimal degrees (inclusive)")
}

#' Check that each supplied value is a logical scalar (`TRUE` or `FALSE`).
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_boolean`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/active/type_boolean: {}
#' ```
#'
#' An R logical value `TRUE` passes. The text `"TRUE"` produces a type finding
#' if supplied directly to the rule.
#' @keywords internal
rule_content_type_boolean <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_boolean, "boolean")
}

#' Check that each supplied value is an ISO calendar date or a whole-day R
#' `Date`.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_date`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Metadata/date/type_date: {}
#' ```
#'
#' `"2026-10-02"` passes. `"2026-02-30"` produces a type finding.
#' @keywords internal
rule_content_type_date <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_date, "date")
}

#' Check that each supplied value is an ISO UTC timestamp or a finite R
#' `POSIXct` timestamp.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/type_datetime`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings for supplied values that fail the type check.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/observed_at/type_datetime: {}
#' ```
#'
#' `"2026-10-02T12:00:00Z"` passes. The timestamp without the trailing `Z`
#' produces a type finding.
#' @keywords internal
rule_content_type_datetime <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_datetime, "datetime")
}

#' Check presence when a companion field is filled
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/required_field` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` provides its presence
#'   mask and physical coordinates.
#' @param context `fields` resolves the companion on the same sheet. The
#'   worksheet data, options and cache supply its presence mask.
#' @param parameters `value` names the companion field on the same sheet.
#' @return Findings at empty cells whose companion field contains a value.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/unit/required_field: "length"
#' ```
#'
#' A row with a supplied length and an empty unit receives a finding in the unit
#' column.
#' @keywords internal
rule_content_required_field <- function(inputs, context, parameters) {
  field <- inputs$target
  cells <- inputs$cells
  value <- parameters$companion_field
  dependency <- context$fields[[paste(field$sheet, value, sep = ".")]]
  bad <- which(get_filled_field_cells(dependency, context)$filled & !cells$filled)
  problem <- "Value is required by a filled companion field"
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

check_rule_content_required_field <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  form.model::require_nonempty_string(entry$value, paste(rule$id, "companion field"))
  companion <- context$fields[[paste(rule$sheet, entry$value, sep = ".")]]
  if (!identical(companion$sheet, rule$sheet))
    stop(rule$id, ": unknown companion field on ", rule$sheet, ": ", entry$value, call. = FALSE)
  entry
}

#' Check membership in the allowed values
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/enum` in the `content` stage.
#'
#' @param inputs `field` provides the field type. `cells` provides typed
#'   comparison values, eligible positions and physical coordinates.
#' @param context Unused.
#' @param parameters `value` lists the allowed values. `ignore_case` defaults to
#'   `TRUE` for text comparisons.
#' @return Findings at eligible cells whose values are outside the enumeration.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/quality/enum: [1, 2, 3]
#' ```
#'
#' Quality code `2` passes. Quality code `4` produces a finding.
#' @keywords internal
rule_content_enum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  field <- inputs$target
  value <- parameters$allowed_values
  eligible <- cells$eligible
  values <- cells$values
  allowed <- unlist(lapply(value, comparison_value, type = field$type), use.names = FALSE)
  matches <- if (!identical(parameters$ignore_case, FALSE) && field$type %in% c("string", "email"))
    tolower(values) %in% tolower(allowed) else values %in% allowed
  bad <- eligible[!matches]
  problem <- paste("Value is not in enum; allowed values:", paste(unlist(value), collapse = ", "))
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

check_rule_content_enum <- function(entry, rule, context) {
  check_rule_options(entry, rule, "ignore_case")
  values <- entry$value
  if (!is.list(values) || !is.null(names(values)) || !length(values))
    stop(rule$id, ": expected a nonempty list of allowed values", call. = FALSE)
  for (i in seq_along(values)) {
    value <- values[[i]]
    if (!is.atomic(value) || length(value) != 1L)
      stop(rule$id, ": expected a scalar at value[", i, "]", call. = FALSE)
  }
  entry
}

#' Check the inclusive lower bound
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/minimum` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, numeric comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the inclusive numeric lower bound.
#' @return Findings at eligible cells with values below the bound.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/minimum: 0
#' ```
#'
#' A count of `0` passes. A count of `-1` produces a finding.
#' @keywords internal
rule_content_minimum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  bound <- parameters$minimum
  exclusive <- isTRUE(parameters$exclusive)
  bad <- cells$eligible[cells$values < bound | (exclusive & cells$values == bound)]
  problem <- if (exclusive) "Value must be strictly greater than minimum" else "Value is below minimum"
  field_rule_findings(inputs, bad, problem, bound)
}

check_numeric_bound <- function(entry, rule, context) {
  check_rule_options(entry, rule, "exclusive")
  value <- entry$value
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value))
    stop(rule$stage, ": expected a numeric bound: ", rule$id, call. = FALSE)
  entry
}

check_rule_content_minimum <- check_numeric_bound

#' Check the inclusive upper bound
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/maximum` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, numeric comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the inclusive numeric upper bound.
#' @return Findings at eligible cells with values above the bound.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/maximum: 1000
#' ```
#'
#' A count of `1000` passes. A count of `1001` produces a finding.
#' @keywords internal
rule_content_maximum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  bound <- parameters$maximum
  exclusive <- isTRUE(parameters$exclusive)
  bad <- cells$eligible[cells$values > bound | (exclusive & cells$values == bound)]
  problem <- if (exclusive) "Value must be strictly less than maximum" else "Value is above maximum"
  field_rule_findings(inputs, bad, problem, bound)
}

check_rule_content_maximum <- check_numeric_bound

rule_content_minimum_field <- function(inputs, context, parameters) {
  compare_companion_bound(inputs, context, parameters, lower = TRUE)
}

check_companion_bound <- function(entry, rule, context) {
  check_rule_options(entry, rule, "exclusive")
  form.model::require_nonempty_string(entry$value, rule$id)
  companion <- context$fields[[paste(rule$sheet, entry$value, sep = ".")]]
  if (is.null(companion) || !identical(companion$sheet, rule$sheet) ||
      !identical(companion$type, context$fields[[rule$field]]$type) || identical(companion$id, rule$field))
    stop("Invalid companion field for ", rule$id, call. = FALSE)
  entry
}

check_rule_content_minimum_field <- check_companion_bound

#' Compare a value with its companion field on the same row
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/maximum_field` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, comparison values and physical coordinates.
#' @param context `fields` resolves the companion field. The worksheet data,
#'   options and cache supply its prepared values.
#' @param parameters `value` names the companion that supplies the inclusive
#'   upper bound.
#' @return Findings where both values are eligible and the field exceeds its
#'   companion.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Samples/minimum_length/maximum_field: "maximum_length"
#' ```
#'
#' A row with minimum length `16` and maximum length `15` receives a finding in
#' the minimum length column.
#' @keywords internal
rule_content_maximum_field <- function(inputs, context, parameters) {
  compare_companion_bound(inputs, context, parameters, lower = FALSE)
}

check_rule_content_maximum_field <- check_companion_bound

compare_companion_bound <- function(inputs, context, parameters, lower) {
  cells <- inputs$cells
  name <- parameters$companion_field
  companion <- context$fields[[paste(inputs$target$sheet, name, sep = ".")]]
  bound <- get_prepared_field_cells(companion, context)
  rows <- intersect(cells$eligible, bound$eligible)
  values <- cells$values[match(rows, cells$eligible)]
  limits <- bound$values[match(rows, bound$eligible)]
  outside <- if (lower) values < limits else values > limits
  if (isTRUE(parameters$exclusive)) {
    outside <- outside | values == limits
    problem <- if (lower) "Value must be greater than" else "Value must be less than"
  } else {
    problem <- if (lower) "Value is below" else "Value exceeds"
  }
  field_rule_findings(inputs, rows[outside], paste(problem, name), name)
}

#' Check that values match the regular expression
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/pattern` in the `content` stage.
#'
#' @param inputs `field` provides the field type. `cells` supplies eligible
#'   positions, original values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the regular expression.
#' @return Findings at eligible cells whose values fail to match.
#' @details For datetimes, the pattern uses the original text or a UTC
#'   representation of a typed timestamp.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/pattern: "^[0-9]{3}$"
#' ```
#'
#' `"007"` passes. `"7A0"` produces a finding.
#' @keywords internal
rule_content_pattern <- function(inputs, context, parameters) {
  field <- inputs$target
  cells <- inputs$cells
  value <- parameters$pattern
  eligible <- cells$eligible
  values <- cells$values
  if (field$type == "datetime") {
    values <- vapply(cells$original[eligible], function(x) {
      if (is.character(x)) return(x)
      timestamp <- format(x, "%Y-%m-%dT%H:%M:%OS6", tz = "UTC")
      paste0(sub("\\.?0+$", "", timestamp), "Z")
    }, character(1))
  }
  bad <- eligible[!grepl(value, values, perl = TRUE)]
  problem <- "Value does not match pattern"
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

check_rule_content_pattern <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  check_rule_pattern(entry$value, rule$id, "value")
  entry
}

#' Require exactly one catalogue match
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/reference` in the `content` stage.
#'
#' @param inputs `field` identifies the field, `id` identifies the rule and
#'   `cells` supplies eligible original values and physical coordinates.
#' @param context `references` supplies the catalogue lookup and its aliases.
#'   `cache` stores the index used for matching.
#' @param parameters `value$id` identifies the lookup and `value$matching`
#'   selects the matching policy. `ignore_case` defaults to `TRUE`.
#' @return Findings for zero or multiple matches. Signals incomplete validation
#'   when a required lookup is absent.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Observations/station/reference:
#'       value:
#'         id: code_lists/stations/code
#'         matching: exact
#'       ignore_case: false
#' ```
#'
#' The rule looks up the station code in the stations catalogue. A code with
#' zero or multiple matches produces a finding.
#' @keywords internal
rule_content_reference <- function(inputs, context, parameters) {
  field <- inputs$target
  cells <- inputs$cells
  eligible <- cells$eligible
  if (!length(eligible)) return(empty_findings())
  ignore_case <- !identical(parameters$ignore_case, FALSE)
  id <- parameters$id
  snapshot <- context$references[[id]]
  if (is.null(snapshot)) signal_validation_incomplete(paste("Missing reference snapshot:", id))
  if (!is.list(snapshot) || is.null(snapshot$values) ||
      !(is.atomic(snapshot$values) || is.list(snapshot$values)))
    stop("Reference snapshot needs values: ", id, call. = FALSE)
  index <- if (identical(parameters$matching, "exact"))
    get_validation_lookup_index(id, context, ignore_case) else NULL
  if (is.null(index)) {
    cache_key <- paste0("reference/", inputs$id)
    if (exists(cache_key, context$cache, inherits = FALSE)) index <- context$cache[[cache_key]]
    else {
      index <- prepare_lookup_index_from_snapshot(id, snapshot, ignore_case, parameters$matching)
      context$cache[[cache_key]] <- index
    }
  }
  counts <- lengths(form.model::find_matching_row_indices(index, cells$original[eligible]))
  selected <- which(counts != 1L)
  bad <- eligible[selected]
  messages <- ifelse(counts[selected] == 0L,
    paste("Value not found in reference", id),
    paste("Value has", counts[selected], "matches in reference", paste0(id, "; expected exactly one")))
  return(create_validation_findings(messages, row = cells$rows[bad], sheet = field$sheet,
    field = field$id, column = cells$column, value = cells$original[bad],
    expected = list(list(reference = id, matches = 1L))))
}

check_rule_content_reference <- function(entry, rule, context) {
  check_rule_options(entry, rule, "ignore_case")
  form.model::require_unique_named_list(entry$value, paste(rule$id, "value"))
  key <- entry$value[["id"]]
  # Each part follows the form model's identifier syntax.
  lookup_id_pattern <- "\\A(?:[A-Za-z][A-Za-z0-9_.-]*/){2}[A-Za-z][A-Za-z0-9_.-]*\\z"
  if (!is.character(key) || length(key) != 1L || is.na(key) || !grepl(lookup_id_pattern, key, perl = TRUE))
    stop(rule$id, ": invalid value.id; expected catalogue/table/lookup", call. = FALSE)
  if (!"matching" %in% names(entry$value)) entry$value$matching <- "exact"
  matching <- entry$value[["matching"]]
  if (!identical(matching, "exact") && !identical(matching, "name"))
    stop(rule$id, ": value.matching must be exact or name", call. = FALSE)
  entry
}

#' Check uniqueness across the field's rows
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet / field</span>}}{\code{Stage: Content} \code{Scope: Sheet / field}}
#'
#' Generated rule ID `<sheet_name>/<field_name>/unique` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters Unused. This rule takes no value.
#' @return Findings at eligible cells that repeat an earlier value.
#' @section Example:
#' ```yaml
#' stages:
#'   content:
#'     Equipment/serial/unique: {}
#' ```
#'
#' If two rows use serial `"EQ-001"`, the later occurrence receives a finding.
#' @keywords internal
rule_content_unique <- function(inputs, context, parameters) {
  cells <- inputs$cells
  eligible <- cells$eligible
  values <- cells$values
  bad <- eligible[duplicated(values)]
  problem <- "Duplicate field value"
  expected <- "unique"
  field_rule_findings(inputs, bad, problem, expected)
}

# Keys, row constraints and sequences ---------------------------------------------------------

#' Execute an explicit primary-key or unique-key rule
#' @param rule Generated descriptor with ordered key fields and local field names.
#' @param context Validation inputs and a cache cleared after preparation.
#' @return One finding per affected physical row, or an empty finding table.
#' @details Uniqueness compares
#'   complete, correctly typed keys using length-prefixed component encoding.
#'   Primary-key lookups are shared with later parent-key checks. Unique keys use
#'   a separate cache and never require missing components. Every duplicate row is reported.
#' @keywords internal
run_primary_key <- function(rule, context) {
  key_kind <- if (rule$kind == "unique_key") "unique_key" else "primary_key"
  cache_key <- paste0(key_kind, "/", rule$target$sheet)
  if (!exists(cache_key, context$cache, inherits = FALSE)) {
    cells <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
    names(cells) <- unlist(rule$fields, use.names = FALSE)
    complete <- Reduce(`&`, lapply(cells, `[[`, "filled"))
    typed <- Reduce(`&`, lapply(cells, `[[`, "typed"))
    eligible <- which(complete & typed)
    encoded <- encode_key_rows(cells, eligible)
    lookup <- new.env(hash = TRUE, parent = emptyenv())
    if (length(encoded)) list2env(stats::setNames(rep(list(TRUE), length(unique(encoded))), unique(encoded)), lookup)
    context$cache[[cache_key]] <- list(cells = cells, rows = cells[[1L]]$rows,
      duplicates = eligible[duplicated(encoded) | duplicated(encoded, fromLast = TRUE)], lookup = lookup)
  }
  key <- context$cache[[cache_key]]
  bad <- key$duplicates
  message <- if (key_kind == "unique_key") "Unique key is not unique." else "Primary key is not unique."
  values <- lapply(bad, function(i) lapply(key$cells, function(cells) cells$original[[i]]))
  create_validation_findings(message, row = key$rows[bad], sheet = rule$target$sheet,
    value = values, expected = list(stats::setNames(list(unlist(rule$fields, use.names = FALSE)), key_kind)))
}

#' Check child keys against an earlier sheet's cached primary key
#' @param rule Generated parent-key descriptor with ordered child key fields.
#' @param context Validation inputs and primary-key caches populated in sheet order.
#' @return One finding per complete, correctly typed child key absent from the parent.
#'   Missing or invalid components are left to existing presence and type checks.
#'   Duplicate parent keys count as present and are reported by their uniqueness check.
#' @keywords internal
run_parent_key <- function(rule, context) {
  cache_key <- paste0("primary_key/", rule$sheet)
  if (!exists(cache_key, context$cache, inherits = FALSE))
    stop("Parent primary-key cache is unavailable: ", rule$sheet, call. = FALSE)
  parent <- context$cache[[cache_key]]
  cells <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
  names(cells) <- unlist(rule$fields, use.names = FALSE)
  eligible <- which(Reduce(`&`, lapply(cells, `[[`, "typed")))
  keys <- encode_key_rows(cells, eligible)
  present <- vapply(keys, exists, logical(1), envir = parent$lookup, inherits = FALSE)
  bad <- eligible[!present]
  values <- lapply(bad, function(i) lapply(cells, function(cell) cell$original[[i]]))
  create_validation_findings(paste("Parent key does not exist in", rule$sheet),
    row = cells[[1L]]$rows[bad], sheet = rule$target$sheet, value = values,
    expected = list(list(primary_key = unlist(rule$fields, use.names = FALSE),
      parent_sheet = rule$sheet, parent_key = names(parent$cells))))
}

#' Require one supplied value among selected fields on populated rows
#' @param rule Generated sheet descriptor containing selected field definitions.
#' @param context Execution inputs and prepared-value cache.
#' @return One finding per populated row with no supplied selected value.
#' @details Presence follows the configured missing-value policy after preparation.
#'   All declared fields determine whether a row is populated. Zero and false count
#'   as supplied values; type validity remains the responsibility of type checks.
#' @keywords internal
run_at_least_one <- function(rule, context) {
  fields <- Filter(function(field) identical(field$sheet, rule$target$sheet), context$fields)
  all_cells <- lapply(fields, get_prepared_field_cells, context = context)
  selected <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
  occupied <- Reduce(`|`, lapply(all_cells, `[[`, "filled"))
  supplied <- Reduce(`|`, lapply(selected, `[[`, "filled"))
  bad <- which(occupied & !supplied)
  values <- lapply(bad, function(i) stats::setNames(
    lapply(selected, function(cells) cells$original[[i]]), unlist(rule$fields, use.names = FALSE)))
  create_validation_findings("At least one of the selected fields must be supplied.",
    row = selected[[1L]]$rows[bad], sheet = rule$target$sheet, value = values,
    expected = list(list(at_least_one = unlist(rule$fields, use.names = FALSE))))
}

#' Check consecutive numbering in worksheet order within each group
#' @param rule Generated sequence descriptor with start and group_by properties.
#' @param field Effective integer or string field definition.
#' @param context Validation inputs and cached prepared field values.
#' @return Findings at cells differing from their expected sequence position.
#' @details Groups use complete, correctly typed component values and preserve
#'   worksheet order, including interleaved groups. Every row in an identifiable
#'   group occupies a sequence position. Missing, mistyped or pattern-invalid
#'   sequence values remain the responsibility of their existing field checks.
#'   Grouping and position assignment are linear in the number of rows.
#' @keywords internal
run_sequence <- function(sequence, field, context) {
  cells <- get_prepared_field_cells(field, context)
  group_ids <- paste(field$sheet, unlist(sequence$group_by, use.names = FALSE), sep = ".")
  groups <- lapply(context$fields[group_ids], get_prepared_field_cells, context = context)
  rows <- which(Reduce(`&`, lapply(groups, `[[`, "typed")))
  if (!length(rows)) return(NULL)
  keys <- encode_key_rows(groups, rows)
  expected <- rep(NA_real_, length(cells$rows))
  group_ids <- match(keys, unique(keys))
  groups <- factor(group_ids, levels = seq_len(max(group_ids)))
  for (positions in split(rows, groups))
    expected[positions] <- sequence$start + seq_along(positions) - 1
  eligible <- intersect(rows, cells$eligible)
  values <- cells$values[match(eligible, cells$eligible)]
  if (!is.null(sequence$pattern)) {
    valid <- grepl(sequence$pattern, values, perl = TRUE)
    eligible <- eligible[valid]
    values <- values[valid]
  }
  if (field$type == "string") {
    # Decimal integer text only; leading zeroes do not change its sequence value.
    valid <- grepl("^-?[0-9]+$", values)
    numbers <- rep(NA_real_, length(values))
    numbers[valid] <- suppressWarnings(as.numeric(values[valid]))
  } else numbers <- values
  bad <- eligible[!is.finite(numbers) | numbers != expected[eligible]]
  create_validation_findings("Value is out of sequence within its group",
    row = cells$rows[bad], sheet = field$sheet, field = field$id,
    column = cells$column, value = cells$original[bad],
    expected = as.list(expected[bad]))
}
