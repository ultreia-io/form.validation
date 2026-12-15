test_that("report grouping matches single-input summaries without losing details", {
  data <- fixture_data()
  data$Observations$amount <- c(-1, -1)
  data$Observations$unit <- c("cm", "cm")
  data$Cover[1, 1] <- NA_character_
  result <- validate_fixture(data)
  report <- prepare_validation_report_data(result, fixture_model())
  expect_identical(report$summary$errors, 3L)
  expect_identical(vapply(report$sheets, `[[`, character(1), "name"), c("Cover", "Observations"))
  expect_identical(names(report$sheets[[1]]$summary), c("severity", "stage", "meta_name", "meta_value", "message"))
  expect_equal(nrow(report$sheets[[1]]$details), 1L)
  expect_identical(report$sheets[[1]]$details$stage, "Content")
  observations <- report$sheets[[2]]
  row_count <- is.na(observations$summary$column_name)
  expect_identical(observations$summary$count[row_count], 1L)
  expect_identical(observations$summary$value[row_count], "2")
  expect_identical(observations$summary$column_name[!row_count], "amount")
  expect_identical(observations$summary$count[!row_count], 2L)
  expect_identical(observations$summary$value[!row_count], "-1")
  expect_identical(observations$details$row[observations$details$severity == "error"], c(1L, 2L))
  expect_identical(observations$details$row[observations$details$severity == "info"], NA_integer_)
  directory <- tempfile()
  on.exit(unlink(directory, recursive = TRUE))
  paths <- write_validation_results_csv(result, directory)
  expect_identical(utils::read.csv(paths[["summary"]])$errors, 3L)
  expect_equal(nrow(utils::read.csv(paths[["findings"]])), 4)
  expect_error(prepare_validation_report_data(result, upstream_model()), "differs")
})

test_that("reports retain the structure gate and incomplete or failed execution", {
  blocked <- validate_fixture(data = list())
  report <- prepare_validation_report_data(blocked, fixture_model())
  expect_false(report$structure_passed)
  expect_equal(nrow(report$execution), 0L)
  missing <- prepare_validation_report_data(validate_fixture(references = list()), fixture_model())
  expect_identical(missing$summary$status, "incomplete")
  expect_identical(missing$summary$errors, 0L)
  expect_identical(missing$summary$incomplete, 1L)
  broken <- create_validation_rule("test/failure", function(...) stop("Cannot finish"))
  whole <- create_validation_rule("test/workbook", function(...) create_validation_finding("Review workbook"), "info")
  failed <- prepare_validation_report_data(validate_fixture(rules = list(broken, whole)), fixture_model())
  expect_identical(failed$sheets[[2]]$name, "Form")
  expect_identical(failed$summary$status, "failed")
  expect_true("Cannot finish" %in% failed$execution$message)
  valid <- prepare_validation_report_data(validate_fixture(), fixture_model())
  expect_length(valid$sheets, 1)
  expect_identical(valid$summary$status, "valid")
})

test_that("HTML reports link local CSV and assets and escape page metadata", {
  directory <- tempfile()
  on.exit(unlink(directory, recursive = TRUE))
  rule <- create_validation_rule("review/text", function(...) create_validation_finding(
    "<script>alert(1)</script>", "Observations", "Observations.id", 1, 1, "001"), "warning")
  report <- prepare_validation_report_data(validate_fixture(rules = list(rule)), fixture_model())
  path <- file.path(directory, "report.html")
  write_validation_report(report, standalone = FALSE, path, title = "<Title & review>", author = 'A "quoted" author')
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(html, "&lt;Title &amp; review&gt;", fixed = TRUE)
  expect_match(html, "A &quot;quoted&quot; author", fixed = TRUE)
  links <- regmatches(html, gregexpr('(?:href|src)="[^"]+"', html, perl = TRUE))[[1]]
  targets <- sub('^[^=]+="(.*)"$', "\\1", links)
  expect_true(all(c("summary.csv", "findings.csv") %in% targets))
  expect_true(any(grepl("\\.js$", targets)))
  expect_true(any(grepl("\\.css$", targets)))
  expect_true(all(file.exists(file.path(directory, targets))))
  details <- utils::read.csv(file.path(directory, "findings.csv"), colClasses = "character")
  details <- details[details$rule_id == "review/text", ]
  expect_identical(details$message, "<script>alert(1)</script>")
  expect_identical(details$value, "001")
  expect_error(write_validation_report(report, standalone = FALSE, path), "already exists")
})

test_that("summary grouping retains stage and messages include fixed-cell defects", {
  finding <- function(...) create_validation_finding("Review value", "Observations", "Observations.id", 1, 1, "S01")
  result <- validate_fixture(rules = list(
    create_validation_rule("review/structure", finding, "warning", stage = "structure"),
    create_validation_rule("review/business", finding, "warning")))
  before <- result
  report <- prepare_validation_report_data(result, fixture_model())
  expect_identical(report$sheets[[1]]$summary$stage, c("Structure", "Content", "Content"))
  expect_identical(report$sheets[[1]]$summary$count, c(1L, 1L, 1L))
  expect_identical(names(report$sheets[[1]]$details)[1:2], c("severity", "stage"))
  expect_identical(result, before)
  data <- fixture_data(); data$Cover <- matrix(character(), 0, 0)
  report <- prepare_validation_report_data(validate_fixture(data), fixture_model())
  expect_identical(report$sheets[[1]]$details$stage, rep("Structure", 2L))
  expect_true(all(grepl("Expected at least", report$sheets[[1]]$details$message)))
})

test_that("individual and aggregate reports retain informational counts and cards", {
  directory <- tempfile()
  on.exit(unlink(directory, recursive = TRUE))
  report <- prepare_validation_report_data(validate_fixture(), fixture_model())
  expect_identical(report$summary$infos, 1L)
  expect_identical(report$sheets[[1]]$infos, 1L)
  single <- write_validation_report(report, standalone = FALSE, file.path(directory, "form", "index.html"))
  write_aggregate_validation_reports(data.frame(directory = "form", report = "index.html"),
    directory, group_columns = character())
  aggregate_html <- paste(readLines(file.path(directory, "index.html")), collapse = "\n")
  expect_match(aggregate_html, 'data-total="infos" data-value="1">1</strong>', fixed = TRUE)
  expect_match(aggregate_html, 'data-total="errors" data-value="0">0</strong>', fixed = TRUE)
  for (path in c(single, file.path(directory, "index.html"))) {
    html <- paste(readLines(path, warn = FALSE), collapse = "\n")
    expect_match(html, "Information findings", fixed = TRUE)
    expect_match(html, 'data-(count|total)="infos"')
  }
})

test_that("aggregate reports validate group paths and individual filenames before rendering", {
  directory <- withr::local_tempdir()
  descriptors <- data.frame(directory = "2024/form.xlsx", report = "index.html", year = "2025")
  render <- function(rows) write_aggregate_validation_reports(
    descriptors = rows, directory = directory, group_columns = "year", identity_columns = "year")
  expect_error(render(descriptors), "differs from grouping metadata")
  descriptors$year <- ".."
  expect_error(render(descriptors), "Invalid grouping directory component")
  descriptors$year <- "2024"
  descriptors$report <- "../index.html"
  expect_error(render(descriptors), "Invalid individual report filename")
})

test_that("HTML generation reuses matching CSVs and protects edited results", {
  directory <- withr::local_tempdir()
  report <- prepare_validation_report_data(validate_fixture(), fixture_model())
  paths <- write_validation_results_csv(report, directory)
  index <- file.path(directory, "index.html")
  write_validation_report(report, standalone = FALSE, index)
  expect_true(file.exists(index))

  writeLines("edited summary", paths[["summary"]])
  second <- file.path(directory, "second.html")
  expect_error(write_validation_report(report, standalone = FALSE, second), "Existing CSV files differ")
  expect_identical(readLines(paths[["summary"]]), "edited summary")
  expect_false(file.exists(second))
  write_validation_report(report, standalone = FALSE, index, overwrite = TRUE)
  expect_identical(utils::read.csv(paths[["summary"]], fileEncoding = "UTF-8-BOM")$status, "valid")
})

test_that("deep evidence pages use short filesystem paths for shared assets", {
  root <- withr::local_tempdir()
  folder <- file.path(root, "2024", "country", "LL", "v3.3.0",
    paste0(strrep("w", max(1L, 145L - nchar(root))), ".xlsx"), "reference-registries-evidence")
  dir.create(folder, recursive = TRUE)
  assets <- file.path(folder, strrep("../", 6), "report-assets")
  source <- file.path(root, "style.css")
  writeLines("body {}", source)

  # Simulate a Windows rename subject to MAX_PATH on every test platform.
  copy_assets <- copy_report_assets
  environment(copy_assets) <- list2env(list(file.rename = function(from, to) {
    if (nchar(to) >= 260L) return(FALSE)
    base::file.rename(from, to)
  }), parent = environment(copy_assets))
  filename <- copy_assets(c(style = source), assets)
  expect_equal(readLines(file.path(root, "report-assets", filename)), "body {}")
})

test_that("standalone reports embed the original CSV bytes and all local assets", {
  root <- withr::local_tempdir()
  report <- prepare_validation_report_data(validate_fixture(), fixture_model())
  csv <- write_validation_results_csv(report, file.path(root, "standard"))
  folder <- file.path(root, "offline")
  path <- file.path(folder, "index.html")
  expect_error(write_validation_report(report, path, standalone = NA), "standalone")
  expect_error(write_validation_report(report, path, standalone = TRUE,
    parent_report = "parent.html"), "parent report")
  write_validation_report(report, path)
  expect_identical(list.files(folder, recursive = TRUE), "index.html")
  page <- readLines(path, encoding = "UTF-8")
  expect_true(any(startsWith(trimws(page), '<script defer src="data:text/javascript;base64,')))
  expect_true(any(grepl('href="data:text/css;base64,', page, fixed = TRUE)))
  expect_false(any(grepl("report-assets/", page, fixed = TRUE)))
  for (file in csv) {
    link <- page[grepl(paste0('download="', basename(file), '"'), page, fixed = TRUE)]
    encoded <- sub('".*', '', sub('.*base64,', '', link))
    expect_identical(jsonlite::base64_dec(encoded), readBin(file, "raw", file.size(file)))
  }
  expect_error(write_validation_report(report, path, standalone = TRUE), "already exists")
  write_validation_report(report, path, standalone = TRUE, overwrite = TRUE)
})

test_that("a report ZIP is self-contained and protects existing files", {
  root <- withr::local_tempdir()
  report <- prepare_validation_report_data(validate_fixture(), fixture_model())
  path <- file.path(root, "nested", "result.zip")
  expect_error(write_validation_report_zip(report, root), "zip file")
  expect_error(write_validation_report_zip(report, path, NA), "overwrite")
  saved <- write_validation_report_zip(report, path)
  expect_identical(saved, normalizePath(path))
  expect_error(write_validation_report_zip(report, path), "already exists")
  write_validation_report_zip(report, path, overwrite = TRUE, title = "New title")
  pages <- utils::unzip(path, list = TRUE)$Name
  expect_true("report/index.html" %in% pages)
  expect_true(all(startsWith(pages, "report/") & endsWith(pages, ".html")))
  utils::unzip(path, exdir = root)
  html <- readLines(file.path(root, "report", "index.html"))
  expect_true(any(grepl("New title", html, fixed = TRUE)))
  expect_true(any(grepl("data:text/csv;base64,", html, fixed = TRUE)))
})
