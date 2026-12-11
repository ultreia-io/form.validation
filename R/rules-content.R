#' Report the number of data rows
#'
#' Generated rule ID `<sheet>/row_count` in the `content` stage.
#'
#' @param inputs `sheet` names the table worksheet.
#' @param context `data` supplies its worksheet grid. `sheets` supplies the
#'   layout and its first data row.
#' @param parameters Unused.
#' @return An informational finding with the row count after the preamble.
#' @keywords internal
rule_content_row_count <- function(inputs, context, parameters) {
  grid <- context$data[[inputs$sheet]]
  layout <- context$sheets[[inputs$sheet]]$layout
  count <- max(0L, nrow(grid) - layout$start_row + 1L)
  create_validation_finding("Number of data rows in the table.", sheet = inputs$sheet,
    value = count)
}

#' Check primary-key uniqueness
#'
#' Generated rule ID `<sheet>/primary_key_unique` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives its ordered
#'   field definitions. `kind` identifies the primary-key check.
#' @param context The worksheet data, field definitions and options prepare the
#'   key values. `cache` stores the parent lookup for later relationship checks.
#' @param parameters `value` lists the primary-key field names in key order.
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @keywords internal
rule_content_primary_key_unique <- function(inputs, context, parameters) {
  run_primary_key(c(inputs, parameters), context)
}

#' Check unique-key uniqueness
#'
#' Generated rule ID `<sheet>/unique_key` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives its ordered
#'   field definitions. `kind` identifies the unique-key check.
#' @param context The worksheet data, field definitions and options prepare the
#'   key values. `cache` stores the prepared keys.
#' @param parameters `value` lists the unique-key field names in key order.
#' @return A finding for every row with a duplicate complete, correctly typed
#'   key.
#' @keywords internal
rule_content_unique_key <- function(inputs, context, parameters) {
  run_primary_key(c(inputs, parameters), context)
}

#' Check that each child key exists in its parent sheet
#'
#' Generated rule ID `<sheet>/parent_key` in the `content` stage.
#'
#' @param inputs `sheet` names the child table and `key_fields` gives its
#'   ordered key field definitions.
#' @param context The worksheet data, field definitions and options prepare the
#'   child keys. `cache` holds the lookup from the parent primary-key check.
#' @param parameters `value$sheet` names the parent sheet and `value$fields`
#'   lists the child field names in key order.
#' @return Findings for complete, correctly typed child keys absent from the
#'   parent.
#' @keywords internal
rule_content_parent_key <- function(inputs, context, parameters) {
  run_parent_key(c(inputs, parameters), context)
}

#' Check that populated rows supply a selected value
#'
#' Generated rule ID `<sheet>/at_least_one` in the `content` stage.
#'
#' @param inputs `sheet` names the table and `key_fields` gives the field
#'   definitions to check.
#' @param context `fields` identifies all fields used to detect populated rows.
#'   The worksheet data, options and cache supply their prepared values.
#' @param parameters `value` lists the selected field names.
#' @return One finding per populated row where all selected fields are empty.
#' @keywords internal
rule_content_at_least_one <- function(inputs, context, parameters) {
  run_at_least_one(c(inputs, parameters), context)
}

#' Check consecutive numbering within each group
#'
#' Generated rule ID `<sheet>/<field>/sequence` in the `content` stage.
#'
#' @param inputs `field` describes the integer or text sequence field, including
#'   its pattern when declared.
#' @param context `fields` resolves the grouping fields. The worksheet data,
#'   options and cache supply the prepared group and sequence values.
#' @param parameters `value$start` is the initial number and `value$group_by`
#'   lists the grouping fields on the same sheet.
#' @return Findings at eligible cells with an unexpected sequence number.
#' @keywords internal
rule_content_sequence <- function(inputs, context, parameters) {
  run_sequence(list(value = parameters$value), inputs$field, context)
}

field_rule_findings <- function(inputs, bad, message, expected) {
  cells <- inputs$cells
  field <- inputs$field
  create_validation_findings(message, row = cells$rows[bad], sheet = field$sheet,
    field = field$id, column = cells$column, value = cells$original[bad], expected = list(expected))
}

#' Check that required cells contain a value
#'
#' Generated rule ID `<sheet>/<field>/mandatory` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells$filled` marks supplied
#'   values and `cells` supplies physical coordinates.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings at empty required cells.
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
#' Generated rule ID `<sheet>/<field>/type_string`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_string <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_string, "string")
}

#' Check that each supplied value is an email address.
#'
#' Generated rule ID `<sheet>/<field>/type_email`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_email <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_email, "email")
}

#' Check that each supplied value is a finite number with no fractional part.
#'
#' Generated rule ID `<sheet>/<field>/type_integer`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_integer <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_integer, "integer")
}

#' Check that each supplied value is a finite number.
#'
#' Generated rule ID `<sheet>/<field>/type_number`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_number <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_number, "number")
}

#' Check that each supplied value is a finite number between -90 and 90 decimal
#' degrees, inclusive.
#'
#' Generated rule ID `<sheet>/<field>/type_latitude`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_latitude <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_latitude, "latitude",
    "Expected latitude: a finite number between -90 and 90 decimal degrees (inclusive)")
}

#' Check that each supplied value is a finite number between -180 and 180
#' decimal degrees, inclusive.
#'
#' Generated rule ID `<sheet>/<field>/type_longitude`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_longitude <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_longitude, "longitude",
    "Expected longitude: a finite number between -180 and 180 decimal degrees (inclusive)")
}

#' Check that each supplied value is a logical scalar (`TRUE` or `FALSE`).
#'
#' Generated rule ID `<sheet>/<field>/type_boolean`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_boolean <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_boolean, "boolean")
}

#' Check that each supplied value is an ISO calendar date or a whole-day R
#' `Date`.
#'
#' Generated rule ID `<sheet>/<field>/type_date`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_date <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_date, "date")
}

#' Check that each supplied value is an ISO UTC timestamp or a finite R
#' `POSIXct` timestamp.
#'
#' Generated rule ID `<sheet>/<field>/type_datetime`.
#' @param inputs `field` identifies the field. `cells` supplies the original
#'   values, their physical coordinates and the mask of filled cells.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings for supplied values that fail the type check.
#' @keywords internal
rule_content_type_datetime <- function(inputs, context, parameters) {
  type_rule_findings(inputs, validation_type_checks$type_datetime, "datetime")
}

#' Check presence when a companion field is filled
#'
#' Generated rule ID `<sheet>/<field>/required_field` in the `fields`
#'   stage.
#'
#' @param inputs `field` identifies the field. `cells` provides its presence
#'   mask and physical coordinates.
#' @param context `fields` resolves the companion on the same sheet. The
#'   worksheet data, options and cache supply its presence mask.
#' @param parameters `value` names the companion field on the same sheet.
#' @return Findings at empty cells whose companion field contains a value.
#' @keywords internal
rule_content_required_field <- function(inputs, context, parameters) {
  field <- inputs$field
  cells <- inputs$cells
  value <- parameters$value
  dependency <- context$fields[[paste(field$sheet, value, sep = ".")]]
  bad <- which(get_filled_field_cells(dependency, context)$filled & !cells$filled)
  problem <- "Value is required by a filled companion field"
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

#' Check membership in the allowed values
#'
#' Generated rule ID `<sheet>/<field>/enum` in the `content` stage.
#'
#' @param inputs `field` provides the field type. `cells` provides typed
#'   comparison values, eligible positions and physical coordinates.
#' @param context Unused.
#' @param parameters `value` lists the allowed values. `ignore_case` defaults to
#'   `TRUE` for text comparisons.
#' @return Findings at eligible cells whose values are outside the enumeration.
#' @keywords internal
rule_content_enum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  field <- inputs$field
  value <- parameters$value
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

#' Check the inclusive lower bound
#'
#' Generated rule ID `<sheet>/<field>/minimum` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, numeric comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the inclusive numeric lower bound.
#' @return Findings at eligible cells with values below the bound.
#' @keywords internal
rule_content_minimum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  value <- parameters$value
  eligible <- cells$eligible
  values <- cells$values
  bad <- eligible[values < value]
  problem <- "Value is below minimum"
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

#' Check the inclusive upper bound
#'
#' Generated rule ID `<sheet>/<field>/maximum` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, numeric comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the inclusive numeric upper bound.
#' @return Findings at eligible cells with values above the bound.
#' @keywords internal
rule_content_maximum <- function(inputs, context, parameters) {
  cells <- inputs$cells
  value <- parameters$value
  eligible <- cells$eligible
  values <- cells$values
  bad <- eligible[values > value]
  problem <- "Value is above maximum"
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

#' Compare a value with its companion field on the same row
#'
#' Generated rule ID `<sheet>/<field>/maximum_field` in the `fields`
#'   stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   positions, comparison values and physical coordinates.
#' @param context `fields` resolves the companion field. The worksheet data,
#'   options and cache supply its prepared values.
#' @param parameters `value` names the companion that supplies the inclusive
#'   upper bound.
#' @return Findings where both values are eligible and the field exceeds its
#'   companion.
#' @keywords internal
rule_content_maximum_field <- function(inputs, context, parameters) {
  cells <- inputs$cells
  field <- inputs$field
  value <- parameters$value
  eligible <- cells$eligible
  values <- cells$values
  companion <- context$fields[[paste(field$sheet, value, sep = ".")]]
  upper <- get_prepared_field_cells(companion, context)
  rows <- intersect(eligible, upper$eligible)
  bad <- rows[values[match(rows, eligible)] > upper$values[match(rows, upper$eligible)]]
  problem <- paste("Value exceeds", value)
  expected <- value
  field_rule_findings(inputs, bad, problem, expected)
}

#' Check that values match the regular expression
#'
#' Generated rule ID `<sheet>/<field>/pattern` in the `content` stage.
#'
#' @param inputs `field` provides the field type. `cells` supplies eligible
#'   positions, original values and physical coordinates.
#' @param context Unused.
#' @param parameters `value` is the regular expression.
#' @return Findings at eligible cells whose values fail to match.
#' @details For datetimes, the pattern uses the original text or a UTC
#'   representation of a typed timestamp.
#' @keywords internal
rule_content_pattern <- function(inputs, context, parameters) {
  field <- inputs$field
  cells <- inputs$cells
  value <- parameters$value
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

#' Require exactly one catalogue match
#'
#' Generated rule ID `<sheet>/<field>/reference` in the `content` stage.
#'
#' @param inputs `field` identifies the field, `id` identifies the rule and
#'   `cells` supplies eligible original values and physical coordinates.
#' @param context `references` supplies the catalogue lookup and its aliases.
#'   `cache` stores the index used for matching.
#' @param parameters `value$id` identifies the lookup and `value$matching`
#'   selects the matching policy. `ignore_case` defaults to `TRUE`.
#' @return Findings for zero or multiple matches. Signals incomplete validation
#'   when a required lookup is absent.
#' @keywords internal
rule_content_reference <- function(inputs, context, parameters) {
  field <- inputs$field
  cells <- inputs$cells
  value <- parameters$value
  eligible <- cells$eligible
  if (!length(eligible)) return(empty_findings())
  ignore_case <- !identical(parameters$ignore_case, FALSE)
  id <- value$id
  snapshot <- context$references[[id]]
  if (is.null(snapshot)) signal_validation_incomplete(paste("Missing reference snapshot:", id))
  if (!is.list(snapshot) || is.null(snapshot$values) ||
      !(is.atomic(snapshot$values) || is.list(snapshot$values)))
    stop("Reference snapshot needs values: ", id, call. = FALSE)
  index <- if (identical(value$matching, "exact"))
    get_validation_lookup_index(id, context, ignore_case) else NULL
  if (is.null(index)) {
    cache_key <- paste0("reference/", inputs$id)
    if (exists(cache_key, context$cache, inherits = FALSE)) index <- context$cache[[cache_key]]
    else {
      index <- prepare_lookup_index_from_snapshot(id, snapshot, ignore_case, value$matching)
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

#' Check uniqueness across the field's rows
#'
#' Generated rule ID `<sheet>/<field>/unique` in the `content` stage.
#'
#' @param inputs `field` identifies the field. `cells` supplies eligible
#'   comparison values and physical coordinates.
#' @param context Unused.
#' @param parameters Unused. The generated declaration sets `value` to `TRUE`.
#' @return Findings at eligible cells that repeat an earlier value.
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
  cache_key <- paste0(key_kind, "/", rule$sheet)
  if (!exists(cache_key, context$cache, inherits = FALSE)) {
    cells <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
    names(cells) <- unlist(rule$value, use.names = FALSE)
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
  create_validation_findings(message, row = key$rows[bad], sheet = rule$sheet,
    value = values, expected = list(stats::setNames(list(unlist(rule$value, use.names = FALSE)), key_kind)))
}

#' Check child keys against an earlier sheet's cached primary key
#' @param rule Generated parent-key descriptor with ordered child key fields.
#' @param context Validation inputs and primary-key caches populated in sheet order.
#' @return One finding per complete, correctly typed child key absent from the parent.
#'   Missing or invalid components are left to existing presence and type checks.
#'   Duplicate parent keys count as present and are reported by their uniqueness check.
#' @keywords internal
run_parent_key <- function(rule, context) {
  cache_key <- paste0("primary_key/", rule$value$sheet)
  if (!exists(cache_key, context$cache, inherits = FALSE))
    stop("Parent primary-key cache is unavailable: ", rule$value$sheet, call. = FALSE)
  parent <- context$cache[[cache_key]]
  cells <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
  names(cells) <- unlist(rule$value$fields, use.names = FALSE)
  eligible <- which(Reduce(`&`, lapply(cells, `[[`, "typed")))
  keys <- encode_key_rows(cells, eligible)
  present <- vapply(keys, exists, logical(1), envir = parent$lookup, inherits = FALSE)
  bad <- eligible[!present]
  values <- lapply(bad, function(i) lapply(cells, function(cell) cell$original[[i]]))
  create_validation_findings(paste("Parent key does not exist in", rule$value$sheet),
    row = cells[[1L]]$rows[bad], sheet = rule$sheet, value = values,
    expected = list(list(primary_key = unlist(rule$value$fields, use.names = FALSE),
      parent_sheet = rule$value$sheet, parent_key = names(parent$cells))))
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
  fields <- Filter(function(field) identical(field$sheet, rule$sheet), context$fields)
  all_cells <- lapply(fields, get_prepared_field_cells, context = context)
  selected <- lapply(rule$key_fields, get_prepared_field_cells, context = context)
  occupied <- Reduce(`|`, lapply(all_cells, `[[`, "filled"))
  supplied <- Reduce(`|`, lapply(selected, `[[`, "filled"))
  bad <- which(occupied & !supplied)
  values <- lapply(bad, function(i) stats::setNames(
    lapply(selected, function(cells) cells$original[[i]]), unlist(rule$value, use.names = FALSE)))
  create_validation_findings("At least one of the selected fields must be supplied.",
    row = selected[[1L]]$rows[bad], sheet = rule$sheet, value = values,
    expected = list(list(at_least_one = unlist(rule$value, use.names = FALSE))))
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
run_sequence <- function(rule, field, context) {
  cells <- get_prepared_field_cells(field, context)
  group_ids <- paste(field$sheet, unlist(rule$value$group_by, use.names = FALSE), sep = ".")
  groups <- lapply(context$fields[group_ids], get_prepared_field_cells, context = context)
  rows <- which(Reduce(`&`, lapply(groups, `[[`, "typed")))
  if (!length(rows)) return(NULL)
  keys <- encode_key_rows(groups, rows)
  expected <- rep(NA_real_, length(cells$rows))
  group_ids <- match(keys, unique(keys))
  groups <- factor(group_ids, levels = seq_len(max(group_ids)))
  for (positions in split(rows, groups))
    expected[positions] <- rule$value$start + seq_along(positions) - 1
  eligible <- intersect(rows, cells$eligible)
  values <- cells$values[match(eligible, cells$eligible)]
  if (!is.null(field$pattern)) {
    valid <- grepl(field$pattern, values, perl = TRUE)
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
