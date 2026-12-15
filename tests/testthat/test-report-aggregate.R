test_that("group reports count repeated issues and link to the contributing forms", {
  root <- withr::local_tempdir()
  groups <- c("Group A", "Group B")
  descriptors <- data.frame(directory = file.path(groups, "survey"), report = "index.html",
                            region = groups)
  data <- fixture_data()
  data$Observations$amount <- c(-1, -1)
  data$Observations$unit <- c("cm", "cm")
  report <- prepare_validation_report_data(validate_fixture(data), fixture_model())

  render <- function(workers) {
    directory <- file.path(root, paste0("workers-", workers))
    for (form in descriptors$directory) {
      write_validation_report(report, standalone = FALSE, file.path(directory, form, "index.html"))
    }
    pages <- write_aggregate_validation_reports(descriptors, directory, group_columns = "region",
      identity_columns = character(), workers = workers, notes = "Regional submissions")
    expect_setequal(as.character(pages), c("index.html", file.path(groups, "index.html")))
    expect_true(all(file.exists(file.path(directory, pages))))
    html <- paste(readLines(file.path(directory, "index.html")), collapse = "\n")
    expect_match(html, "Group%20A/index.html", fixed = TRUE)
    expect_match(html, "Regional submissions", fixed = TRUE)
    for (scope in c("", groups)) {
      folder <- file.path(directory, scope)
      issues <- utils::read.csv(file.path(folder, "issues.csv"))
      minimum <- issues[issues$rule_id == "Observations/amount/minimum", ]
      forms <- if (nzchar(scope)) 1L else 2L
      expect_equal(minimum$occurrences, 2L * forms)
      expect_equal(minimum$affected_files, forms)
      files <- utils::read.csv(file.path(folder, "files.csv"))
      expect_equal(nrow(files), forms)
      expect_true(all(file.exists(file.path(folder, files$report))))
    }
  }
  render(1L)
  render(2L)
})

test_that("aggregate generation rejects invalid saved report tables", {
  directory <- withr::local_tempdir()
  descriptors <- data.frame(directory = "survey", report = "index.html")
  report <- prepare_validation_report_data(validate_fixture(), fixture_model())
  output <- file.path(directory, "survey")
  write_validation_report(report, standalone = FALSE, file.path(output, "index.html"))
  render <- function() write_aggregate_validation_reports(descriptors, directory, character())
  summary_path <- file.path(output, "summary.csv")
  details_path <- file.path(output, "findings.csv")
  writeLines(c("status", "valid", "invalid"), summary_path)
  expect_error(render(), "Expected one summary row")
  writeLines(c("status", "valid"), summary_path)
  expect_error(render(), "Incomplete summary schema")
  write_validation_results_csv(report, output, overwrite = TRUE)
  writeLines(c("kind", "validation"), details_path)
  expect_error(render(), "Incomplete findings schema")
  details <- report$tables$details
  details$kind <- "unknown"
  utils::write.csv(details, details_path, row.names = FALSE)
  expect_error(render(), "Unknown finding kind")
  expect_false(file.exists(file.path(directory, "index.html")))
})

test_that("aggregate evidence retains each form's unmatched codes and unconverted values", {
  directory <- withr::local_tempdir()
  descriptors <- data.frame(directory = c("first", "second"), report = "index.html")
  rules_path <- file.path(directory, "generated.yaml")
  write_validation_rules(fixture_model(), rules_path, version = "1")
  plan <- read_validation_plan_from_rulesets(rules_path, fixture_model())
  lookup <- "code_lists/sites/code"
  checksum <- strrep("a", 64)
  provenance <- setNames(list(list(status = "available", sha256 = checksum)), lookup)
  for (form in descriptors$directory) {
    data <- fixture_data()
    rows <- if (form == "first") 1:2 else 1L
    data$Observations$site[rows] <- "unknown"
    data$Observations$amount[rows] <- "unreadable"
    result <- validate_data(plan, data, fixture_references(),
      source = form, prepare_data = function(data) convert_form_field_values(data, fixture_model()))
    report <- prepare_validation_report_data(result, fixture_model(), reference_provenance = provenance)
    output <- file.path(directory, form)
    report_path <- file.path(output, "index.html")
    evidence_folder <- "reference-code_lists-evidence"
    write_validation_report(report, standalone = FALSE, report_path)
    expect_true(file.exists(file.path(output, evidence_folder, "index.html")))
    expect_match(paste(readLines(report_path), collapse = "\n"),
      paste0(evidence_folder, "/index.html"), fixed = TRUE)

    if (form == "first") {
      stale_file <- file.path(output, evidence_folder, "stale.csv")
      writeLines("stale", stale_file)
      write_validation_report(report, standalone = FALSE, report_path, overwrite = TRUE)
      expect_false(file.exists(stale_file))
      expect_true(file.exists(file.path(output, evidence_folder, "index.html")))
    }
  }

  pages <- write_aggregate_validation_reports(descriptors, directory, group_columns = character())
  expect_identical(unname(attr(pages, "reference_report")), "reference-code_lists-evidence/index.html")
  html <- paste(readLines(file.path(directory, "index.html")), collapse = "\n")
  evidence <- function(kind) {
    page <- attr(pages, kind)
    expect_length(page, 1L)
    expect_true(file.exists(file.path(directory, page)))
    expect_match(html, page, fixed = TRUE)
    rows <- utils::read.csv(file.path(directory, dirname(page), "evidence.csv"), check.names = FALSE)
    expect_setequal(rows[["Reporting form"]], descriptors$directory)
    rows <- rows[match(descriptors$directory, rows[["Reporting form"]]), ]
    expect_equal(rows$Occurrences, c(2L, 1L))
    rows
  }
  refs <- evidence("reference_report")
  expect_identical(refs[["Submitted value"]], rep("unknown", 2))
  expect_identical(refs$Cells, c("D1:D2", "D1"))
  expect_identical(refs[["Snapshot sha256"]], rep(checksum, 2))
  conversions <- evidence("conversion_report")
  expect_identical(conversions[["Submitted value"]], rep("unreadable", 2))
  expect_identical(conversions[["Expected type"]], rep("number", 2))
  expect_identical(conversions$Cells, c("B1:B2", "B1"))
})

test_that("conversion reports aggregate saved evidence from an unversioned R plan", {
  directory <- withr::local_tempdir()
  model <- field_model("integer")
  plan <- create_validation_plan(model)
  data <- list(Values = data.frame(value = c("unknown", "unknown")))
  result <- validate_data(plan, data, source = "survey")
  report <- prepare_validation_report_data(result, model)
  write_validation_report(report, standalone = FALSE, file.path(directory, "survey", "index.html"))

  descriptors <- data.frame(directory = "survey", report = "index.html")
  pages <- write_aggregate_validation_reports(descriptors, directory, group_columns = character())
  page <- attr(pages, "conversion_report")
  expect_length(page, 1L)
  expect_true(file.exists(file.path(directory, page)))
  evidence <- utils::read.csv(file.path(directory, dirname(page), "evidence.csv"), check.names = FALSE)
  expect_identical(evidence[["Submitted value"]], "unknown")
  expect_identical(evidence[["Expected type"]], "integer")
  expect_identical(evidence$Cells, "A1:A2")
  expect_equal(evidence$Occurrences, 2L)
})

test_that("reference evidence folder names use the catalogue ID", {
  ids <- c("code_lists", "registries", "Meta-v1.local")
  lookups <- lapply(ids, function(id) list(catalogue = id))
  catalogues <- reference_catalogues(lookups)
  folders <- check_reference_evidence_folders(catalogues)

  expect_identical(unname(folders), paste0("reference-", ids, "-evidence"))
  expect_true(all(is_reference_evidence_folder(folders)))
  expect_error(reference_evidence_folder("../outside"), "Invalid catalogue ID")

  ambiguous <- reference_catalogues(list(list(catalogue = "Code_lists"), list(catalogue = "code_lists")))
  expect_error(check_reference_evidence_folders(ambiguous), "unique regardless of case")
})
