#' Check that the worksheet is present
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/sheet_present: {}`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' `-- sheet   Worksheet name from the YAML rule ID}}{\preformatted{inputs$target
#' └── sheet   Worksheet name from the YAML rule ID}}
#' @param context `data` contains the submitted worksheets, indexed by name.
#' @param settings This rule takes no settings.
#' @return A finding for an absent sheet, or `NULL`.
#' @section In the validation YAML:
#' This entry checks that the `Metadata` worksheet is present.
#'
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_present: {}
#' ```
#'
#' A missing Metadata sheet produces a finding.
#' @keywords internal
rule_structure_sheet_present <- function(inputs, context, settings) {
  if (inputs$target$sheet %in% names(context$data)) return(NULL)
  create_validation_finding("Mandatory sheet is absent", sheet = inputs$target$sheet,
    value = FALSE, expected = TRUE)
}

#' Check the relative order of the worksheet
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/sheet_position: <required_position>`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' `-- sheet   Worksheet name from the YAML rule ID}}{\preformatted{inputs$target
#' └── sheet   Worksheet name from the YAML rule ID}}
#' @param context `actual_order` and `expected_order` list the submitted and expected
#'   order of the declared worksheets present in the workbook.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `position` | Yes | — | Expected worksheet position, starting at 1. |
#' @return A finding with the actual and expected relative positions, or `NULL`.
#' @section In the validation YAML:
#' This entry places `Observations` second in the expected worksheet order.
#'
#' ```yaml
#' stages:
#'   structure:
#'     Observations/sheet_position: 2
#' ```
#'
#' With Metadata first and Observations second in the model, placing
#' Observations before Metadata produces a finding.
#' @keywords internal
rule_structure_sheet_position <- function(inputs, context, settings) {
  actual <- match(inputs$target$sheet, context$actual_order)
  expected <- match(inputs$target$sheet, context$expected_order)
  if (actual == expected) return(NULL)
  create_validation_finding("Sheet is out of definition order", sheet = inputs$target$sheet,
    value = actual, expected = expected)
}

check_sheet_dimension <- function(entry, rule, context) {
  check_rule_options(entry, rule)
  value <- entry$value
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value < 1 || value != trunc(value))
    stop("Expected a positive dimension or position for ", rule$id, call. = FALSE)
  entry
}

check_rule_structure_sheet_position <- check_sheet_dimension

#' Check the number of worksheet columns
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/sheet_column_count: <expected_column_count>`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' `-- sheet   Worksheet name from the YAML rule ID}}{\preformatted{inputs$target
#' └── sheet   Worksheet name from the YAML rule ID}}
#' @param context `data` contains the submitted worksheets, indexed by name.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `column_count` | Yes | — | Expected number of worksheet columns. |
#' @return A finding if the column count differs, or `NULL`.
#' @section In the validation YAML:
#' This entry requires exactly 11 columns in `Observations`.
#'
#' ```yaml
#' stages:
#'   structure:
#'     Observations/sheet_column_count: 11
#' ```
#'
#' An Observations sheet with 10 columns receives a finding because the rule
#' expects exactly 11.
#' @keywords internal
rule_structure_sheet_column_count <- function(inputs, context, settings) {
  columns <- ncol(context$data[[inputs$target$sheet]])
  if (columns == settings$column_count) return(NULL)
  message <- sprintf("Expected column count: %s; found: %s", settings$column_count, columns)
  create_validation_finding(message, sheet = inputs$target$sheet,
    value = columns, expected = settings$column_count)
}

check_rule_structure_sheet_column_count <- check_sheet_dimension

minimum_dimension_finding <- function(sheet, actual, expected, dimension) {
  if (actual >= expected) return(NULL)
  create_validation_finding(sprintf("Expected at least %d %s; found: %d", expected,
    dimension, actual), sheet = sheet, value = actual, expected = expected)
}

#' Check the minimum number of worksheet rows
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/sheet_minimum_row_count: <minimum_row_count>`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' `-- sheet   Worksheet name from the YAML rule ID}}{\preformatted{inputs$target
#' └── sheet   Worksheet name from the YAML rule ID}}
#' @param context `data` contains the submitted worksheets, indexed by name.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `minimum_row_count` | Yes | — | Minimum number of worksheet rows. |
#' @return A finding if the worksheet has too few rows, or `NULL`.
#' @section In the validation YAML:
#' This entry requires at least five rows in `Metadata`.
#'
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_minimum_row_count: 5
#' ```
#'
#' A Metadata sheet with four rows produces a finding because five rows are required.
#' @keywords internal
rule_structure_sheet_minimum_row_count <- function(inputs, context, settings) {
  minimum_dimension_finding(inputs$target$sheet, nrow(context$data[[inputs$target$sheet]]), settings$minimum_row_count, "rows")
}

check_rule_structure_sheet_minimum_row_count <- check_sheet_dimension

#' Check the minimum number of worksheet columns
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' **Rule format:** `<sheet_name>/sheet_minimum_column_count: <minimum_column_count>`
#'
#' @param inputs The rule reads these inputs.
#'
#' \ifelse{latex}{\preformatted{inputs$target
#' `-- sheet   Worksheet name from the YAML rule ID}}{\preformatted{inputs$target
#' └── sheet   Worksheet name from the YAML rule ID}}
#' @param context `data` contains the submitted worksheets, indexed by name.
#' @param settings
#' | Setting | Required | Default | Description |
#' | --- | --- | --- | --- |
#' | `minimum_column_count` | Yes | — | Minimum number of worksheet columns. |
#' @return A finding if the worksheet has too few columns, or `NULL`.
#' @section In the validation YAML:
#' This entry requires at least three columns in `Metadata`.
#'
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_minimum_column_count: 3
#' ```
#'
#' A Metadata sheet ending at column B produces a finding because the model declares
#' cells through column C.
#' @keywords internal
rule_structure_sheet_minimum_column_count <- function(inputs, context, settings) {
  minimum_dimension_finding(inputs$target$sheet, ncol(context$data[[inputs$target$sheet]]), settings$minimum_column_count, "columns")
}

check_rule_structure_sheet_minimum_column_count <- check_sheet_dimension
