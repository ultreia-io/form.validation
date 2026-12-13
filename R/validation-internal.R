# Internal helpers ---------------------------------------------------------

# Arguments and execution configuration ---------------------------------------------------------

#' Normalize explicit execution options
#' @param config Named list of supported options.
#' @return A list with defaults for all supported execution options.
#' @keywords internal
normalize_validation_options <- function(config) {
  form.model::require_unique_named_list(config, "config")
  result <- list(blank_strings = FALSE, report_row_counts = TRUE, custom = list())
  if (length(setdiff(names(config), names(result)))) stop("Unsupported configuration keys", call. = FALSE)
  for (key in names(config)) result[key] <- config[key]
  if (!is.logical(result$blank_strings) || length(result$blank_strings) != 1L || is.na(result$blank_strings))
    stop("blank_strings must be TRUE or FALSE", call. = FALSE)
  if (!is.logical(result$report_row_counts) || length(result$report_row_counts) != 1L || is.na(result$report_row_counts))
    stop("report_row_counts must be TRUE or FALSE", call. = FALSE)
  form.model::require_unique_named_list(result$custom, "config$custom")
  result
}

# Add one observation per supplied table, using its declared data rows and fields.
table_row_count_findings <- function(context, source) {
  tables <- Filter(function(sheet) sheet$layout$kind == "table", context$sheets)
  lapply(intersect(names(tables), names(context$data)), function(sheet) {
    fields <- Filter(function(field) field$sheet == sheet, context$fields)
    cells <- lapply(fields, get_filled_field_cells, context = context)
    occupied <- lapply(cells, function(column) {
      empty <- vapply(column$original, identical, logical(1), y = "")
      column$filled & !empty
    })
    count <- sum(Reduce(`|`, occupied))
    finding <- create_validation_finding(
      if (count > 0L) "Number of populated data rows in the table." else "The table contains no populated data rows.",
      sheet = sheet, value = count)
    cbind(data.frame(rule_id = paste(sheet, "row_count", sep = "/"),
      severity = if (count > 0L) "info" else "warning", source = source,
      stringsAsFactors = FALSE), finding)
  })
}

# Generated callbacks ------------------------------------------------------

validation_callback_name <- function(stage, control) {
  paste("rule", stage, control, sep = "_")
}

resolve_generated_callback <- function(stage, control) {
  name <- validation_callback_name(stage, control)
  get(name, envir = environment(validation_callback_name), mode = "function", inherits = FALSE)
}

# Translate the saved YAML value to the argument names used by the R callback.
generated_rule_settings <- function(rule) {
  value <- rule$value
  settings <- switch(rule$kind,
    sequence =, parent_key =, reference = value,
    sheet_position = list(position = value),
    sheet_column_count = list(column_count = value),
    sheet_minimum_row_count = list(minimum_row_count = value),
    sheet_minimum_column_count = list(minimum_column_count = value),
    primary_key_unique =, unique_key =, at_least_one = list(fields = value),
    required_field =, minimum_field =, maximum_field = list(companion_field = value),
    enum = list(allowed_values = value),
    minimum = list(minimum = value),
    maximum = list(maximum = value),
    pattern = list(pattern = value),
    list()
  )
  settings$ignore_case <- rule$ignore_case
  settings$exclusive <- rule$exclusive
  settings
}

run_generated_rule <- function(rule, context) {
  settings <- generated_rule_settings(rule)
  inputs <- rule[setdiff(names(rule), c("check", "sheet", "field", "value", "ignore_case", "exclusive"))]
  if (!is.null(rule$field)) {
    field <- context$fields[[rule$field]]
    inputs$target <- list(sheet = field$sheet,
                          field = field$name,
                          id = field$id,
                          type = field$type)
    inputs$cells <- if (rule$kind %in% c(names(validation_type_checks), "mandatory", "required_field"))
      get_filled_field_cells(field, context) else get_prepared_field_cells(field, context)
  } else {
    inputs$target <- list(sheet = rule$sheet)
  }
  rule$check(inputs, context, settings)
}

get_filled_field_cells <- function(field, context) {
  key <- paste0("cells/", field$id)
  if (exists(key, context$cache, inherits = FALSE)) return(context$cache[[key]])
  cells <- extract_field_cells(field, context$sheets[[field$sheet]], context$data, context$config)
  cells$null <- vapply(cells$original, null_value, logical(1))
  cells$filled <- cells$present & !cells$null
  context$cache[[key]] <- cells
  cells
}

#' Cache field values for one validation run
#' @param field Effective field definition.
#' @param context Explicit execution inputs and a run-local cache.
#' @return Original values, physical coordinates, and filled/type masks.
#' @keywords internal
get_prepared_field_cells <- function(field, context) {
  field <- context$fields[[field$id]]
  key <- paste0("field/", field$id)
  if (exists(key, context$cache, inherits = FALSE)) return(context$cache[[key]])
  cells <- get_filled_field_cells(field, context)
  cells$typed <- rep(FALSE, length(cells$rows))
  cells$typed[cells$filled] <- vapply(cells$original[cells$filled], value_type, logical(1), type = field$type)
  cells$eligible <- which(cells$typed)
  cells$values <- unlist(lapply(cells$original[cells$eligible], comparison_value, type = field$type), use.names = FALSE)
  context$cache[[key]] <- cells
  cells
}

#' Identify explicit null cells
#' @param x One cell value.
#' @return `TRUE` for `NULL` or a scalar `NA`; `NaN` is an invalid number, not null.
#' @keywords internal
null_value <- function(x) {
  is.null(x) || (is.atomic(x) && length(x) == 1L && is.na(x) && !is.nan(x))
}

# The same predicates are used by type callbacks and by constraints that
# compare correctly typed values.
validation_type_checks <- list(
  type_string = function(x) form.model::form_value_matches_type(unname(x), "string"),
  type_email = function(x) form.model::form_value_matches_type(unname(x), "email"),
  type_integer = function(x) form.model::form_value_matches_type(unname(x), "integer"),
  type_number = function(x) form.model::form_value_matches_type(unname(x), "number"),
  type_latitude = function(x) form.model::form_value_matches_type(unname(x), "latitude"),
  type_longitude = function(x) form.model::form_value_matches_type(unname(x), "longitude"),
  type_boolean = function(x) form.model::form_value_matches_type(unname(x), "boolean"),
  type_date = function(x) {
    if (inherits(x, "Date"))
      return(length(x) == 1L && is.finite(unclass(x)) && unclass(x) == floor(unclass(x)))
    form.model::form_value_matches_type(unname(x), "date")
  },
  type_datetime = function(x) {
    if (inherits(x, "POSIXct")) return(length(x) == 1L && is.finite(unclass(x)))
    form.model::form_value_matches_type(unname(x), "datetime")
  }
)

value_type <- function(x, type) {
  validation_type_checks[[paste0("type_", type)]](x)
}

#' Normalize a typed value for comparisons
#' @param x A scalar already accepted by the field type predicate.
#' @param type Declared type.
#' @return A comparison scalar; dates become ISO strings and datetimes UTC seconds.
#' @keywords internal
comparison_value <- function(x, type) {
  if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
  if (type == "datetime") {
    if (inherits(x, "POSIXct")) return(as.numeric(x))
    return(as.numeric(as.POSIXct(strptime(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))))
  }
  unname(x)
}

#' Compare two compatible declared values
#' @param x,y Scalars, including explicit nulls.
#' @param type Declared type for temporal normalization.
#' @return Logical equality. Numeric comparison is exact, without rounding tolerance.
#' @keywords internal
equal_value <- function(x, y, type) {
  if (null_value(x) || null_value(y)) return(null_value(x) && null_value(y))
  isTRUE(comparison_value(x, type) == comparison_value(y, type))
}

# Reference lookups ---------------------------------------------------------

#' Get a shared lookup using the active reference rule policy
#' @param id Reference identifier.
#' @param context Execution inputs and run-local cache.
#' @param ignore_case Compare codes and aliases without case distinctions.
#' @return A shared reference index, or an incomplete/failed execution condition.
#' @keywords internal
get_validation_lookup_index <- function(id, context, ignore_case = TRUE) {
  key <- paste0("reference/", id, if (ignore_case) "/ignore-case" else "/exact")
  if (exists(key, context$cache, inherits = FALSE)) return(context$cache[[key]])
  snapshot <- context$references[[id]]
  prepared <- attr(context$references, "validation_indexes", exact = TRUE)[[id]]
  if (!is.null(prepared) && identical(prepared$snapshot, snapshot)) {
    if (!is.null(prepared$error)) stop(prepared$error)
    index <- if (ignore_case) prepared$folded else prepared$exact
  } else index <- prepare_lookup_index_from_snapshot(id, snapshot, ignore_case)
  context$cache[[key]] <- index
  index
}

#' Check a reference snapshot and prepare its shared lookup
#' @param id Reference identifier.
#' @param snapshot Prepared reference index or supplied reference values.
#' @param matching Lookup matching policy.
#' @param ignore_case Compare keys without case distinctions.
#' @return A shared index; a missing snapshot signals incomplete validation.
#' @keywords internal
prepare_lookup_index_from_snapshot <- function(id, snapshot, ignore_case = TRUE, matching = "exact") {
  if (is.null(snapshot)) signal_validation_incomplete(paste("Missing reference snapshot:", id))
  if (inherits(snapshot, "lookup_index")) {
    if (identical(snapshot$matching, matching) &&
        identical(snapshot$ignore_case, ignore_case)) return(snapshot)
    return(form.model::build_lookup_index(snapshot$data, snapshot$column,
      matching = matching, ignore_case = ignore_case))
  }
  if (is.object(snapshot) || !is.list(snapshot) || is.null(names(snapshot)) || anyDuplicated(names(snapshot)) ||
      any(!names(snapshot) %in% c("values", "version")) || !"values" %in% names(snapshot)) {
    stop("Reference ", id, " must be a prepared reference index or contain values and optional version", call. = FALSE)
  }
  values <- snapshot$values
  if (!(is.atomic(values) || is.list(values)) || is.data.frame(values) || !is.null(dim(values))) {
    stop("Reference values must be a vector or list of scalar keys: ", id, call. = FALSE)
  }
  keys <- lapply(seq_along(values), function(i) values[[i]])
  if (any(!vapply(keys, value_type, logical(1), type = "string"))) {
    stop("Reference keys must be strings: ", id, call. = FALSE)
  }
  form.model::build_lookup_index(values, matching = matching, ignore_case = ignore_case)
}

#' Encode complete key rows without separator collisions
#' @param cells Ordered prepared field values, with compatible types on both sides.
#' @param rows Local positions whose components are present and correctly typed.
#' @return Character keys with byte-length-prefixed UTF-8 components. Numeric
#'   values use 17 significant digits and normalize signed zero.
#' @keywords internal
encode_key_rows <- function(cells, rows) {
  if (!length(rows)) return(character())
  parts <- lapply(cells, function(cell) {
    values <- cell$values[match(rows, cell$eligible)]
    text <- if (is.numeric(values)) sprintf("%.17g", ifelse(values == 0, 0, values)) else as.character(values)
    text <- enc2utf8(text)
    paste0(nchar(text, type = "bytes"), ":", text)
  })
  do.call(paste0, parts)
}

# Finding validation and assembly ---------------------------------------------------------

#' Verify a custom callback's finding contract
#' @param x Callback return value: `NULL` or a finding data frame.
#' @return A normalized finding data frame, or an error caught by the runner.
#' @keywords internal
check_findings <- function(x) {
  if (is.null(x)) return(empty_findings())
  columns <- c("message", "sheet", "field", "row", "column", "value", "expected")
  if (!is.data.frame(x) || !identical(names(x), columns) ||
      !is.list(x$value) || !is.list(x$expected)) {
    stop("Custom rules must return NULL or rows from create_validation_finding()", call. = FALSE)
  }
  if (!nrow(x)) return(empty_findings())
  if (any(vapply(x[columns[1:5]], function(column) !is.null(dim(column)), logical(1)))) {
    stop("Finding metadata must be vectors", call. = FALSE)
  }
  if (!is.character(x$message) || anyNA(x$message) || any(!nzchar(x$message))) {
    stop("message must contain nonempty strings", call. = FALSE)
  }
  for (name in c("sheet", "field")) {
    values <- x[[name]]
    if (!is.character(values) || any(!is.na(values) & !nzchar(values))) {
      stop(name, " must contain names or NA_character_", call. = FALSE)
    }
  }
  for (name in c("row", "column")) {
    values <- x[[name]]
    if (!is.numeric(values) || any(!is.na(values) &
        (!is.finite(values) | values < 1 | values != floor(values) | values > .Machine$integer.max))) {
      stop(name, " must contain positive integers or NA", call. = FALSE)
    }
    x[[name]] <- as.integer(values)
  }
  x$value <- I(unname(x$value))
  x$expected <- I(unname(x$expected))
  class(x) <- "data.frame"
  rownames(x) <- NULL
  x
}

#' Create an empty finding table
#' @return Zero-row finding data frame, with list columns for values and expectations.
#' @keywords internal
empty_findings <- function() {
  structure(list(message = character(), sheet = character(), field = character(),
    row = integer(), column = integer(), value = I(list()), expected = I(list())),
    class = "data.frame", row.names = integer())
}

#' Combine finding tables
#' @param rows List of finding data frames, possibly empty.
#' @return A finding data frame, with list columns preserved.
#' @keywords internal
bind_findings <- function(rows) {
  if (!length(rows)) return(empty_findings())
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}
