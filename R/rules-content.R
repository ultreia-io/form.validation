#' Check primary-key uniqueness
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/primary_key_unique: [<field_name>, ...]`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs
#' +-- target
#' |   `-- sheet   Worksheet name from the YAML rule ID
#' +-- key_fields   Primary-key fields in declaration order
#' |   `-- [[i]]   One field definition
#' |       `-- id   Full field ID (sheet.field)
#' `-- kind         Control name (primary_key_unique)}}{\preformatted{inputs
#' ├── target
#' │   └── sheet   Worksheet name from the YAML rule ID
#' ├── key_fields   Primary-key fields in declaration order
#' │   └── [[i]]   One field definition
#' │       └── id   Full field ID (sheet.field)
#' └── kind         Control name (primary_key_unique)}}
#' @param context [validate_data()] supplies the worksheet data and key fields. The primary
#'   keys stored in `cache` are also used by child sheets.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `fields` | Yes | — | Primary-key field names in key order. |
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @section In the validation YAML:
#' This entry checks that each complete station and observation ID pair occurs
#' only once in `Observations`.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/primary_key_unique: ["station", "observation_id"]
#' ```
#'
#' If two rows share station `"001"` and observation ID `"OBS-001"`, the rule
#' reports both rows.
#' @keywords internal
rule_content_primary_key_unique <- function(inputs, context, settings) {
  run_primary_key(c(inputs, settings), context)
}

check_key_fields <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  check_rule_field_names(entry$value, rule$id)
  entry$key_fields <- resolve_rule_fields(entry$value, rule$sheet, context$fields, rule$id)
  entry
}

check_rule_content_primary_key_unique <- check_key_fields

#' Check for duplicate unique keys
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/unique_key: [<field_name>, ...]`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs
#' +-- target
#' |   `-- sheet   Worksheet name from the YAML rule ID
#' +-- key_fields   Unique-key fields in declaration order
#' |   `-- [[i]]   One field definition
#' |       `-- id   Full field ID (sheet.field)
#' `-- kind         Control name (unique_key)}}{\preformatted{inputs
#' ├── target
#' │   └── sheet   Worksheet name from the YAML rule ID
#' ├── key_fields   Unique-key fields in declaration order
#' │   └── [[i]]   One field definition
#' │       └── id   Full field ID (sheet.field)
#' └── kind         Control name (unique_key)}}
#' @param context [validate_data()] supplies the worksheet data, field definitions and
#'   `cache` used to compare keys.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `fields` | Yes | — | Unique-key field names in key order. |
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @section In the validation YAML:
#' This entry checks that each complete station, observation ID and category
#' combination occurs only once in `Notes`.
#'
#' ```yaml
#' stages:
#'   content:
#'     Notes/unique_key: ["station", "observation_id", "category"]
#' ```
#'
#' Two rows with the same station, observation ID and category each produce a finding
#' when all three fields are filled.
#' @keywords internal
rule_content_unique_key <- function(inputs, context, settings) {
  run_primary_key(c(inputs, settings), context)
}

check_rule_content_unique_key <- check_key_fields

#' Check that each child key exists in its parent sheet
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Content} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/parent_key: {value: {sheet: <parent_sheet_name>, fields: [<child_field_name>, ...]}}`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs
#' +-- target
#' |   `-- sheet   Worksheet name from the YAML rule ID
#' `-- key_fields   Child key fields in declaration order
#'     `-- [[i]]   One field definition
#'         `-- id   Full field ID (sheet.field)}}{\preformatted{inputs
#' ├── target
#' │   └── sheet   Worksheet name from the YAML rule ID
#' └── key_fields   Child key fields in declaration order
#'     └── [[i]]   One field definition
#'         └── id   Full field ID (sheet.field)}}
#' @param context [validate_data()] supplies the child worksheet data and the parent keys.
#'   For a direct call, run the parent primary-key check first with the same `cache`.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `sheet` | Yes | — | Parent worksheet name. |
#' | `fields` | Yes | — | Child field names, in the order of the corresponding parent key fields. |
#' @return Findings for complete, correctly typed child keys absent from the
#'   parent.
#' @section In the validation YAML:
#' This entry checks that each complete station and observation ID pair in
#' `Samples` matches an observation.
#'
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
rule_content_parent_key <- function(inputs, context, settings) {
  run_parent_key(c(inputs, settings), context)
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
#' **Rule format:** `<sheet_name>/at_least_one: [<field_name>, ...]`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs
#' +-- target
#' |   `-- sheet   Worksheet name from the YAML rule ID
#' `-- key_fields   Selected fields in declaration order
#'     `-- [[i]]   One field definition
#'         `-- id   Full field ID (sheet.field)}}{\preformatted{inputs
#' ├── target
#' │   └── sheet   Worksheet name from the YAML rule ID
#' └── key_fields   Selected fields in declaration order
#'     └── [[i]]   One field definition
#'         └── id   Full field ID (sheet.field)}}
#' @param context [validate_data()] supplies the worksheet data and field definitions.
#'   A row is populated if any declared field contains a value.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `fields` | Yes | — | Fields to check. At least one must be filled on each populated row. |
#' @return One finding per populated row where all selected fields are empty.
#' @section In the validation YAML:
#' This entry warns when a populated row in `Notes` leaves category, count and
#' confirmation empty.
#'
#' ```yaml
#' stages:
#'   content:
#'     Notes/at_least_one:
#'       value: [category, count, confirmed]
#'       severity: warning
#' ```
#'
#' A populated note receives a warning when category, count and confirmation are all
#' missing, while a count of zero satisfies the rule.
#' @keywords internal
rule_content_at_least_one <- function(inputs, context, settings) {
  run_at_least_one(c(inputs, settings), context)
}

check_rule_content_at_least_one <- check_key_fields

#' Check consecutive numbering within each group
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/sequence: {value: {start: <first_number>, group_by: [<group_field_name>, ...]}}`
#'
#' @param inputs \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id        Full field ID (sheet.field)
#' +-- sheet     Worksheet name
#' `-- type      Declared field type}}{\preformatted{inputs$target
#' ├── id        Full field ID (sheet.field)
#' ├── sheet     Worksheet name
#' └── type      Declared field type}}
#' @param context [validate_data()] supplies the worksheet data and the definitions
#'   of the numbered field and its grouping fields.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `start` | Yes | — | First number in each group. |
#' | `group_by` | Yes | — | Field names that define each group. |
#' | `pattern` | No | `NULL` | Check the sequence number only when the value matches this regular expression. |
#' @return Findings at eligible cells with an unexpected sequence number.
#' @section In the validation YAML:
#' This entry checks that four-digit item numbers run consecutively from 1
#' within each batch.
#'
#' ```yaml
#' stages:
#'   content:
#'     Items/item/sequence:
#'       value:
#'         start: 1
#'         group_by: [batch]
#'         pattern: '^[0-9]{4}$'
#' ```
#'
#' For `"0001"`, `"X"` and `"0004"` in the same batch, the rule skips `"X"` but counts
#' its position, so it reports `"0004"` on the third row and expects `3`.
#' @keywords internal
rule_content_sequence <- function(inputs, context, settings) {
  run_sequence(settings, inputs$target, context)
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
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/mandatory: {}`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings at empty required cells.
#' @section In the validation YAML:
#' This entry requires a submission identifier in `Metadata`.
#'
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/mandatory: {}
#' ```
#'
#' An empty submission identifier receives a finding at its Excel cell.
#' @keywords internal
rule_content_mandatory <- function(inputs, context, settings) {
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

#' Check that each supplied value is text
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_string: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that the supplied submission identifier is text.
#'
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/type_string: {}
#' ```
#'
#' The text `"001"` passes, while the numeric value `1` produces a type finding.
#' @keywords internal
rule_content_type_string <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_string, "string")
}

#' Check that each supplied value is an email address.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_email: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that the supplied contact email has a valid email address
#' format.
#'
#' ```yaml
#' stages:
#'   content:
#'     Metadata/contact_email/type_email: {}
#' ```
#'
#' `"alice@example.org"` passes, while `"alice"` produces a type finding.
#' @keywords internal
rule_content_type_email <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_email, "email")
}

#' Check that each supplied value is a finite number with no fractional part.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_integer: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that each supplied count is a finite number with no
#' fractional part.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/type_integer: {}
#' ```
#'
#' `2` passes, while `2.5` produces a type finding.
#' @keywords internal
rule_content_type_integer <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_integer, "integer")
}

#' Check that each supplied value is a finite number.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_number: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that each supplied length is a finite number.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/length/type_number: {}
#' ```
#'
#' The rule accepts the number `12.5` and reports a type finding if it receives the text
#' `"12.5"`.
#' @keywords internal
rule_content_type_number <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_number, "number")
}

#' Check that a field value is a latitude
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' Each supplied value must be a finite number from -90 to 90, inclusive.
#' Coordinates use signed decimal degrees in WGS 84 (EPSG:4326).
#' Positive values indicate north and negative values indicate south.
#'
#' Four decimal places are recommended for reporting. The rule accepts any
#' decimal precision and checks the numeric value and its range.
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_latitude: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that supplied latitudes are between −90 and 90 signed
#' decimal degrees.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/latitude/type_latitude: {}
#' ```
#'
#' `-20.5` passes, while `91` produces a type finding.
#' @keywords internal
rule_content_type_latitude <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_latitude, "latitude",
    "Expected latitude: a finite number between -90 and 90 decimal degrees (inclusive)")
}

#' Check that a field value is a longitude
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' Each supplied value must be a finite number from -180 to 180, inclusive.
#' Coordinates use signed decimal degrees in WGS 84 (EPSG:4326).
#' Positive values indicate east and negative values indicate west.
#'
#' Four decimal places are recommended for reporting. The rule accepts any
#' decimal precision and checks the numeric value and its range.
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_longitude: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that supplied longitudes are between −180 and 180 signed
#' decimal degrees.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/longitude/type_longitude: {}
#' ```
#'
#' `55.5` passes, while `181` produces a type finding.
#' @keywords internal
rule_content_type_longitude <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_longitude, "longitude",
    "Expected longitude: a finite number between -180 and 180 decimal degrees (inclusive)")
}

#' Check that each supplied value is TRUE or FALSE
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_boolean: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that supplied values of `active` are logical values.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/active/type_boolean: {}
#' ```
#'
#' The rule accepts the logical value `TRUE` and reports a type finding if it receives
#' the text `"TRUE"`.
#' @keywords internal
rule_content_type_boolean <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_boolean, "boolean")
}

#' Check that each supplied value is an ISO calendar date or a whole-day R
#' `Date`.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_date: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that the supplied date is an ISO calendar date or a
#' whole-day R `Date`.
#'
#' ```yaml
#' stages:
#'   content:
#'     Metadata/date/type_date: {}
#' ```
#'
#' `"2026-10-02"` passes, while the invalid date `"2026-02-30"` produces a type finding.
#' @keywords internal
rule_content_type_date <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_date, "date")
}

#' Check that each supplied value is an ISO UTC timestamp or a finite R
#' `POSIXct` timestamp.
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/type_datetime: {}`
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings for supplied values that fail the type check.
#' @section In the validation YAML:
#' This entry checks that supplied observation times are ISO UTC timestamps or
#' finite R `POSIXct` values.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/observed_at/type_datetime: {}
#' ```
#'
#' `"2026-10-02T12:00:00Z"` passes, while `"2026-10-02T12:00:00"` produces a type
#' finding.
#' @keywords internal
rule_content_type_datetime <- function(inputs, context, settings) {
  type_rule_findings(inputs, validation_type_checks$type_datetime, "datetime")
}

#' Check presence when a companion field is filled
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/required_field: <companion_field_name>`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- filled     TRUE for each supplied value
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── filled     TRUE for each supplied value
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context [validate_data()] supplies the companion field in `fields` and its
#'   values from the same worksheet.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `companion_field` | Yes | — | When this field is filled, the target field is required on the same row. |
#' @return Findings at empty cells whose companion field contains a value.
#' @section In the validation YAML:
#' This entry requires a unit on each row that supplies a length.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/unit/required_field: "length"
#' ```
#'
#' A row with a supplied length and an empty unit receives a finding in the unit
#' column.
#' @keywords internal
rule_content_required_field <- function(inputs, context, settings) {
  field <- inputs$target
  cells <- inputs$cells
  value <- settings$companion_field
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

#' Check that each value is in the allowed list
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/enum: [<allowed_value>, ...]`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' +-- sheet   Worksheet name
#' `-- type    Declared field type}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' ├── sheet   Worksheet name
#' └── type    Declared field type}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `allowed_values` | Yes | — | Allowed values. |
#' | `ignore_case` | No | `TRUE` | Ignore case when comparing text. |
#' @return Findings at eligible cells whose values are outside the enumeration.
#' @section In the validation YAML:
#' This entry restricts supplied quality codes to 1, 2 or 3.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/quality/enum: [1, 2, 3]
#' ```
#'
#' Quality code `2` passes, while code `4` produces a finding.
#' @keywords internal
rule_content_enum <- function(inputs, context, settings) {
  cells <- inputs$cells
  field <- inputs$target
  value <- settings$allowed_values
  eligible <- cells$eligible
  values <- cells$values
  allowed <- unlist(lapply(value, comparison_value, type = field$type), use.names = FALSE)
  matches <- if (!identical(settings$ignore_case, FALSE) && field$type %in% c("string", "email"))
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

#' Check the lower bound
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/minimum: <minimum_value>`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `minimum` | Yes | — | Lower limit for the field value. |
#' | `exclusive` | No | `FALSE` | Reject values equal to the bound. |
#' @return Findings at eligible cells that violate the bound.
#' @section In the validation YAML:
#' This entry requires each supplied count to be at least zero.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/minimum: 0
#' ```
#'
#' A count of `0` passes, while `-1` produces a finding.
#' @keywords internal
rule_content_minimum <- function(inputs, context, settings) {
  cells <- inputs$cells
  bound <- settings$minimum
  exclusive <- isTRUE(settings$exclusive)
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

#' Check the upper bound
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/maximum: <maximum_value>`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `maximum` | Yes | — | Upper limit for the field value. |
#' | `exclusive` | No | `FALSE` | Reject values equal to the bound. |
#' @return Findings at eligible cells that violate the bound.
#' @section In the validation YAML:
#' This entry requires each supplied count to be at most 1000.
#'
#' ```yaml
#' stages:
#'   content:
#'     Observations/count/maximum: 1000
#' ```
#'
#' A count of `1000` passes, while `1001` produces a finding.
#' @keywords internal
rule_content_maximum <- function(inputs, context, settings) {
  cells <- inputs$cells
  bound <- settings$maximum
  exclusive <- isTRUE(settings$exclusive)
  bad <- cells$eligible[cells$values > bound | (exclusive & cells$values == bound)]
  problem <- if (exclusive) "Value must be strictly less than maximum" else "Value is above maximum"
  field_rule_findings(inputs, bad, problem, bound)
}

check_rule_content_maximum <- check_numeric_bound

#' Check a lower bound supplied by another field
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/minimum_field: <lower_bound_field_name>`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context [validate_data()] supplies the companion field in `fields` and its
#'   values from the same worksheet.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `companion_field` | Yes | — | Field on the same sheet that supplies the lower bound. |
#' | `exclusive` | No | `FALSE` | Reject values equal to the bound. |
#' @return Findings for eligible pairs of values that violate the bound.
#' @section In the validation YAML:
#' This entry requires the maximum length to exceed the minimum length on the
#' same row.
#'
#' ```yaml
#' stages:
#'   content:
#'     Samples/maximum_length/minimum_field: {value: minimum_length, exclusive: true}
#' ```
#'
#' With `exclusive: true`, equal minimum and maximum lengths of `15` produce a finding
#' on the maximum length.
#' @keywords internal
rule_content_minimum_field <- function(inputs, context, settings) {
  compare_companion_bound(inputs, context, settings, lower = TRUE)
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

#' Check an upper bound supplied by another field
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/maximum_field: <upper_bound_field_name>`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context [validate_data()] supplies the companion field in `fields` and its
#'   values from the same worksheet.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `companion_field` | Yes | — | Field on the same sheet that supplies the upper bound. |
#' | `exclusive` | No | `FALSE` | Reject values equal to the bound. |
#' @return Findings for eligible pairs of values that violate the bound.
#' @section In the validation YAML:
#' This entry requires the minimum length to be at most the maximum length on
#' the same row.
#'
#' ```yaml
#' stages:
#'   content:
#'     Samples/minimum_length/maximum_field: "maximum_length"
#' ```
#'
#' A row with minimum length `16` and maximum length `15` receives a finding in
#' the minimum length column.
#' @keywords internal
rule_content_maximum_field <- function(inputs, context, settings) {
  compare_companion_bound(inputs, context, settings, lower = FALSE)
}

check_rule_content_maximum_field <- check_companion_bound

compare_companion_bound <- function(inputs, context, settings, lower) {
  cells <- inputs$cells
  name <- settings$companion_field
  companion <- context$fields[[paste(inputs$target$sheet, name, sep = ".")]]
  bound <- get_prepared_field_cells(companion, context)
  rows <- intersect(cells$eligible, bound$eligible)
  values <- cells$values[match(rows, cells$eligible)]
  limits <- bound$values[match(rows, bound$eligible)]
  outside <- if (lower) values < limits else values > limits
  if (isTRUE(settings$exclusive)) {
    outside <- outside | values == limits
    problem <- if (lower) "Value must be greater than" else "Value must be less than"
  } else {
    problem <- if (lower) "Value is below" else "Value exceeds"
  }
  field_rule_findings(inputs, rows[outside], paste(problem, name), name)
}

#' Check that values match the regular expression
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/pattern: '<regular_expression>'`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' +-- sheet   Worksheet name
#' `-- type    Declared field type}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' ├── sheet   Worksheet name
#' └── type    Declared field type}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `pattern` | Yes | — | Regular expression the submitted text must match. |
#' @return Findings at eligible cells whose values fail to match.
#' @details For datetimes, the pattern uses the original text or a UTC
#'   representation of a typed timestamp.
#' @section In the validation YAML:
#' This entry checks that the submission identifier consists of exactly three
#' digits.
#'
#' ```yaml
#' stages:
#'   content:
#'     Metadata/submission/pattern: "^[0-9]{3}$"
#' ```
#'
#' `"007"` passes, while `"7A0"` produces a finding.
#'
#' A model declaration with `pattern: {value: ..., severity: warning}` generates
#' a warning rule. A business YAML file can declare the same rule with
#' `severity: warning`. The loader checks the regular expression when it reads
#' the plan.
#' @keywords internal
rule_content_pattern <- function(inputs, context, settings) {
  field <- inputs$target
  cells <- inputs$cells
  value <- settings$pattern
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
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/reference: {value: {id: <catalogue>/<table>/<lookup>, matching: <matching_method>}}`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#'
#' `inputs$id` is the full rule ID from the YAML.
#' @param context `references` contains the catalogue lookups. For a direct call, supply
#'   the lookup named in `id` and a `cache` environment.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `id` | Yes | — | Catalogue lookup to search, in the form `catalogue/table/lookup`. |
#' | `matching` | No | `"exact"` | Use `"exact"` for whole values or `"name"` to match words in a different order. |
#' | `ignore_case` | No | `TRUE` | Ignore case when comparing text. |
#' @return Findings for zero or multiple matches. Signals incomplete validation
#'   when a required lookup is absent.
#' @section In the validation YAML:
#' This entry checks that each supplied station code matches exactly one
#' catalogue record using case-sensitive matching.
#'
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
#' A station code produces a finding if it matches zero or multiple records in the
#' stations table.
#' @keywords internal
rule_content_reference <- function(inputs, context, settings) {
  field <- inputs$target
  cells <- inputs$cells
  eligible <- cells$eligible
  if (!length(eligible)) return(empty_findings())
  ignore_case <- !identical(settings$ignore_case, FALSE)
  id <- settings$id
  snapshot <- context$references[[id]]
  if (is.null(snapshot)) signal_validation_incomplete(paste("Missing reference snapshot:", id))
  if (!is.list(snapshot) || is.null(snapshot$values) ||
      !(is.atomic(snapshot$values) || is.list(snapshot$values)))
    stop("Reference snapshot needs values: ", id, call. = FALSE)
  index <- if (identical(settings$matching, "exact"))
    get_validation_lookup_index(id, context, ignore_case) else NULL
  if (is.null(index)) {
    cache_key <- paste0("reference/", inputs$id)
    if (exists(cache_key, context$cache, inherits = FALSE)) index <- context$cache[[cache_key]]
    else {
      index <- prepare_lookup_index_from_snapshot(id, snapshot, ignore_case, settings$matching)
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
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Content</span> <span class="badge text-bg-secondary">Scope: Field</span>}}{\code{Stage: Content} \code{Scope: Field}}
#'
#' **Rule format:** `<sheet_name>/<field_name>/unique: {}`
#'
#' @param inputs
#' \enumerate{
#' \item \code{inputs$target} identifies the field declared in the form model.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' +-- id      Full field ID (sheet.field)
#' `-- sheet   Worksheet name}}{\preformatted{inputs$target
#' ├── id      Full field ID (sheet.field)
#' └── sheet   Worksheet name}}
#'
#' \item \code{inputs$cells} contains the values read from the submitted
#' worksheet for that field and their row and column positions.
#'
#' \ifelse{latex}{\preformatted{inputs$cells
#' +-- original   Submitted values in worksheet order
#' +-- eligible   Positions of supplied, correctly typed cells in original
#' +-- values     Comparison values in eligible-cell order
#' +-- rows       One-based worksheet row numbers
#' `-- column     One-based worksheet column number}}{\preformatted{inputs$cells
#' ├── original   Submitted values in worksheet order
#' ├── eligible   Positions of supplied, correctly typed cells in original
#' ├── values     Comparison values in eligible-cell order
#' ├── rows       One-based worksheet row numbers
#' └── column     One-based worksheet column number}}
#' }
#' @param context Unused by this rule. Pass `list()` when calling it directly.
#' @param settings This rule takes no settings.
#' @return Findings at eligible cells that repeat an earlier value.
#' @section In the validation YAML:
#' This entry checks that supplied serial numbers are distinct across
#' equipment rows.
#'
#' ```yaml
#' stages:
#'   content:
#'     Equipment/serial/unique: {}
#' ```
#'
#' If two rows use serial `"EQ-001"`, the later occurrence receives a finding.
#' @keywords internal
rule_content_unique <- function(inputs, context, settings) {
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
#' @param sequence Sequence settings: start, group_by and optional pattern.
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
