#' Save an individual validation report as a ZIP file
#'
#' Reuse the prepared report to create linked standalone HTML pages. Extract
#' the entire ZIP and open `report/index.html` in a browser. The pages include
#' submitted values and CSV downloads. Share only with authorised recipients.
#' @inheritParams write_validation_report
#' @param path Destination ZIP filename. Missing parent directories are created.
#' @param overwrite Replace an existing ZIP file? Defaults to `FALSE`.
#' @return The normalized ZIP path, invisibly.
#' @export
write_validation_report_zip <- function(report, path, overwrite = FALSE,
                                        title = "Validation report", author = NULL,
                                        stylesheet = NULL, logo = NULL) {
  write_offline_zip(path, overwrite, "report", function(directory) {
    write_validation_report(report, file.path(directory, "index.html"),
      title = title, author = author, stylesheet = stylesheet, logo = logo, standalone = TRUE)
  })
}

#' Save a complete batch publication as a ZIP file
#'
#' Run [write_validation_batch_reports()] first. The ZIP includes the batch
#' summary, groups, workbook reports and evidence pages. Extract the entire ZIP
#' and open `publication/index.html`. The existing publication is left untouched.
#' @inheritParams prepare_validation_batch_publication
#' @inheritParams write_validation_report_zip
#' @param prepare Publication function called with `plan`, `output`,
#'   `standalone = TRUE` and any extra arguments. Packages can supply their
#'   own publication function to retain their navigation and branding.
#' @param ... Additional arguments to `prepare`, such as `workers` or `title`.
#' @return The normalized ZIP path, invisibly.
#' @export
write_validation_batch_publication_zip <- function(plan, path, overwrite = FALSE, ...,
                                                   prepare = prepare_validation_batch_publication) {
  write_offline_zip(path, overwrite, "publication", function(directory) {
    prepare(plan = plan, output = directory, report_filename = "index.html",
      standalone = TRUE, ...)
  })
}

# Only generated pages inside the new directory belong in the archive.
# The publication manifest and the portable plan stay outside that directory.
write_offline_zip <- function(path, overwrite, folder, render) {
  form.model::require_nonempty_string(path, "path")
  if (!grepl("[.]zip$", path, ignore.case = TRUE) || dir.exists(path))
    stop("path must name a .zip file", call. = FALSE)
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite))
    stop("overwrite must be TRUE or FALSE", call. = FALSE)
  if (file.exists(path) && !overwrite)
    stop("ZIP already exists; use overwrite = TRUE", call. = FALSE)

  root <- tempfile("zip-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  directory <- file.path(root, folder)
  render(directory)
  pages <- list.files(directory, pattern = "[.]html$", recursive = TRUE)
  if (!"index.html" %in% pages) stop("Missing report index.html", call. = FALSE)

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(".report-", tmpdir = normalizePath(dirname(path), mustWork = TRUE),
    fileext = ".zip")
  on.exit(unlink(temporary), add = TRUE)
  zip::zip(temporary, file.path(folder, pages), root = root, include_directories = FALSE)
  if (!file.rename(temporary, path)) stop("Cannot save ZIP file: ", path, call. = FALSE)
  invisible(normalizePath(path, mustWork = TRUE))
}
