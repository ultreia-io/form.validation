#' Check that the worksheet is present
#'
#' Generated rule ID `<sheet>/sheet_present` in the `structure` stage.
#'
#' @param inputs `sheet` names the required worksheet.
#' @param context `data` is the named list of supplied worksheet grids.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return A finding for an absent sheet, or `NULL`.
#' @keywords internal
rule_structure_sheet_present <- function(inputs, context, parameters) {
  if (inputs$sheet %in% names(context$data)) return(NULL)
  create_validation_finding("Mandatory sheet is absent", sheet = inputs$sheet,
    value = FALSE, expected = TRUE)
}

#' Check the relative order of the worksheet
#'
#' Generated rule ID `<sheet>/sheet_position` in the `structure` stage.
#'
#' @param inputs `sheet` names the worksheet.
#' @param context `actual_order` and `expected_order` give the actual and
#'   expected order of the supplied declared sheets.
#' @param parameters The declaration supplies its one-based rank in `value`. The
#'   executor uses the ranks to prepare the expected order.
#' @return A finding with the actual and expected relative positions, or `NULL`.
#' @keywords internal
rule_structure_sheet_position <- function(inputs, context, parameters) {
  actual <- match(inputs$sheet, context$actual_order)
  expected <- match(inputs$sheet, context$expected_order)
  if (actual == expected) return(NULL)
  create_validation_finding("Sheet is out of definition order", sheet = inputs$sheet,
    value = actual, expected = expected)
}

#' Check the exact worksheet width
#'
#' Generated rule ID `<sheet>/sheet_column_count` in the `structure` stage.
#'
#' @param inputs `sheet` names the worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the expected number of columns.
#' @return A finding if the width differs, or `NULL`.
#' @keywords internal
rule_structure_sheet_column_count <- function(inputs, context, parameters) {
  columns <- ncol(context$data[[inputs$sheet]])
  if (columns == parameters$value) return(NULL)
  message <- sprintf("Expected column count: %s; found: %s", parameters$value, columns)
  create_validation_finding(message, sheet = inputs$sheet,
    value = columns, expected = parameters$value)
}

minimum_dimension_finding <- function(sheet, actual, expected, dimension) {
  if (actual >= expected) return(NULL)
  create_validation_finding(sprintf("Expected at least %d %s; found: %d", expected,
    dimension, actual), sheet = sheet, value = actual, expected = expected)
}

#' Check the minimum worksheet height
#'
#' Generated rule ID `<sheet>/sheet_minimum_row_count` in the `structure` stage.
#'
#' @param inputs `sheet` names the fixed-cell worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the minimum number of rows.
#' @return A finding if the grid has too few rows, or `NULL`.
#' @keywords internal
rule_structure_sheet_minimum_row_count <- function(inputs, context, parameters) {
  minimum_dimension_finding(inputs$sheet, nrow(context$data[[inputs$sheet]]), parameters$value, "rows")
}

#' Check the minimum worksheet width
#'
#' Generated rule ID `<sheet>/sheet_minimum_column_count` in the `structure`
#'   stage.
#'
#' @param inputs `sheet` names the fixed-cell worksheet.
#' @param context `data` supplies its worksheet grid.
#' @param parameters `value` is the minimum number of columns.
#' @return A finding if the grid has too few columns, or `NULL`.
#' @keywords internal
rule_structure_sheet_minimum_column_count <- function(inputs, context, parameters) {
  minimum_dimension_finding(inputs$sheet, ncol(context$data[[inputs$sheet]]), parameters$value, "columns")
}
