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
  write_validation_report(report, path, title = "<Title & review>", author = 'A "quoted" author')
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
  expect_error(write_validation_report(report, path), "already exists")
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
  single <- write_validation_report(report, file.path(directory, "form", "index.html"))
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
  write_validation_report(report, index)
  expect_true(file.exists(index))

  writeLines("edited summary", paths[["summary"]])
  second <- file.path(directory, "second.html")
  expect_error(write_validation_report(report, second), "Existing CSV files differ")
  expect_identical(readLines(paths[["summary"]]), "edited summary")
  expect_false(file.exists(second))
  write_validation_report(report, index, overwrite = TRUE)
  expect_identical(utils::read.csv(paths[["summary"]], fileEncoding = "UTF-8-BOM")$status, "valid")
})
