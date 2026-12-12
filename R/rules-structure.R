#' Check that the worksheet is present
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/sheet_present` in the `structure` stage.
#'
#' @param inputs `sheet` names the required worksheet.
#' @param context `data` is the named list of supplied worksheet grids.
#' @param parameters Unused. This rule takes no value.
#' @return A finding for an absent sheet, or `NULL`.
#' @section Example:
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_present: {}
#' ```
#'
#' An input that omits the Metadata sheet receives a finding.
#' @keywords internal
rule_structure_sheet_present <- function(inputs, context, parameters) {
  if (inputs$target$sheet %in% names(context$data)) return(NULL)
  create_validation_finding("Mandatory sheet is absent", sheet = inputs$target$sheet,
    value = FALSE, expected = TRUE)
}

#' Check the relative order of the worksheet
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/sheet_position` in the `structure` stage.
#' The first segment is the name of the worksheet being checked.
#'
#' @param inputs `sheet` names the worksheet.
#' @param context `actual_order` and `expected_order` give the actual and
#'   expected order of the supplied declared sheets.
#' @param parameters The declaration supplies its one-based rank in `value`. The
#'   executor uses the ranks to prepare the expected order.
#' @return A finding with the actual and expected relative positions, or `NULL`.
#' @section Example:
#' ```yaml
#' stages:
#'   structure:
#'     Observations/sheet_position: 2
#' ```
#'
#' When all declared sheets are present, Observations comes second. The check
#' compares the order of declared sheets that are present.
#' @keywords internal
rule_structure_sheet_position <- function(inputs, context, parameters) {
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

#' Check the exact worksheet width
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/sheet_column_count` in the `structure` stage.
#'
#' @param inputs `sheet` names the worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the expected number of columns.
#' @return A finding if the width differs, or `NULL`.
#' @section Example:
#' ```yaml
#' stages:
#'   structure:
#'     Observations/sheet_column_count: 11
#' ```
#'
#' An Observations sheet with 10 columns receives a finding because the rule
#' expects exactly 11.
#' @keywords internal
rule_structure_sheet_column_count <- function(inputs, context, parameters) {
  columns <- ncol(context$data[[inputs$target$sheet]])
  if (columns == parameters$column_count) return(NULL)
  message <- sprintf("Expected column count: %s; found: %s", parameters$column_count, columns)
  create_validation_finding(message, sheet = inputs$target$sheet,
    value = columns, expected = parameters$column_count)
}

check_rule_structure_sheet_column_count <- check_sheet_dimension

minimum_dimension_finding <- function(sheet, actual, expected, dimension) {
  if (actual >= expected) return(NULL)
  create_validation_finding(sprintf("Expected at least %d %s; found: %d", expected,
    dimension, actual), sheet = sheet, value = actual, expected = expected)
}

#' Check the minimum worksheet height
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/sheet_minimum_row_count` in the `structure` stage.
#'
#' @param inputs `sheet` names the fixed-cell worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the minimum number of rows.
#' @return A finding if the grid has too few rows, or `NULL`.
#' @section Example:
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_minimum_row_count: 5
#' ```
#'
#' A Metadata grid with four rows receives a finding. A grid with five or more
#' rows meets the minimum.
#' @keywords internal
rule_structure_sheet_minimum_row_count <- function(inputs, context, parameters) {
  minimum_dimension_finding(inputs$target$sheet, nrow(context$data[[inputs$target$sheet]]), parameters$minimum_row_count, "rows")
}

check_rule_structure_sheet_minimum_row_count <- check_sheet_dimension

#' Check the minimum worksheet width
#'
#' @description \ifelse{html}{\out{<span class="badge text-bg-primary">Stage: Structure</span> <span class="badge text-bg-secondary">Scope: Sheet</span>}}{\code{Stage: Structure} \code{Scope: Sheet}}
#'
#' Generated rule ID `<sheet_name>/sheet_minimum_column_count` in the `structure`
#'   stage.
#'
#' @param inputs `sheet` names the fixed-cell worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the minimum number of columns.
#' @return A finding if the grid has too few columns, or `NULL`.
#' @section Example:
#' ```yaml
#' stages:
#'   structure:
#'     Metadata/sheet_minimum_column_count: 3
#' ```
#'
#' A Metadata grid that ends at column B receives a finding. The model declares
#' cells through column C.
#' @keywords internal
rule_structure_sheet_minimum_column_count <- function(inputs, context, parameters) {
  minimum_dimension_finding(inputs$target$sheet, ncol(context$data[[inputs$target$sheet]]), parameters$minimum_column_count, "columns")
}

check_rule_structure_sheet_minimum_column_count <- check_sheet_dimension
