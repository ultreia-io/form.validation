test_that('a saved survey batch can bind its generated callbacks and prepare reports', {
  root <- withr::local_tempdir()
  input_dir <- file.path(root, 'input')
  dir.create(input_dir)
  source <- file.path(input_dir, 'survey.xlsx')
  file.copy(form.model::resolve_package_resource_path('examples/survey/form.xlsx', 'form.model'), source)
  model <- upstream_model()
  references <- list("code_lists/stations/code" = list(values = 'unmatched-station'),
    "code_lists/observers/code" = list(values = c('observer-1', 'observer-2')),
    'registries/contacts/email' = list(values = 'survey@example.org'))
  attr(references, "provenance") <- lapply(references, function(.) {
    list(status = "available", sha256 = strrep("a", 64))
  })
  files <- data.frame(path = source, relative = '2026/survey.xlsx', job = 'survey', year = '2026')
  jobs <- data.frame(id = 'survey', resource = 'survey', plan = 'survey')
  survey_plan <- create_validation_plan(model)
  survey_plan$rules <- lapply(survey_plan$rules, function(rule) {
    rule$check <- NULL
    rule
  })
  bundles <- list(survey = list(plans = list(survey = survey_plan), references = references))
  reserved <- transform(files, relative = "2026/reference-code_lists-evidence/survey.xlsx",
    country = "reference-code_lists-evidence")
  expect_error(write_validation_batch_plan(reserved, jobs, bundles, file.path(root, "reserved"),
    group_columns = c("year", "country")), "reserved publication directory")
  plan <- write_validation_batch_plan(files, jobs, bundles, file.path(root, 'batch'),
    group_columns = 'year', metadata = list(private_note = 'private-test-value'))
  state <- validate_batch(plan)
  expect_true(state$complete)
  expect_identical(state$outcomes[['2026/survey.xlsx']]$status, 'invalid')
  saved <- readRDS(file.path(plan$directory, plan$files$result[[1]]))$result
  expect_true(saved$structure_passed)
  expect_true(saved$complete)
  expect_true('Samples/sample_no/mandatory' %in% saved$findings$rule_id)
  reports <- write_validation_batch_reports(plan)
  expect_true(dir.exists(reports))
  publication <- prepare_validation_batch_publication(plan, comment = 'Survey batch')
  expect_true(file.exists(file.path(publication, 'index.html')))
  expect_true(file.exists(file.path(publication, '2026', 'survey.xlsx', 'index.html')))
  manifest <- jsonlite::read_json(paste0(publication, '.json'), simplifyVector = TRUE)
  expect_identical(manifest$comment, 'Survey batch')
  expect_identical(manifest$catalogue_reports$code_lists$folder, "reference-code_lists-evidence")
  expect_true(file.exists(file.path(publication, "reference-code_lists-evidence", "index.html")))
  expect_true(file.exists(file.path(publication, "2026", "survey.xlsx",
    "reference-code_lists-evidence", "index.html")))
  expect_false(grepl('private-test-value', paste(readLines(file.path(publication, 'index.html')), collapse = '')))
  plan_path <- file.path(plan$directory, "plan.rds")
  expect_identical(read_validation_batch_plan(plan_path)$id, plan$id)
  reloaded_directory <- read_validation_batch_plan(plan$directory)$directory
  expect_identical(
    normalizePath(reloaded_directory, winslash = "/", mustWork = TRUE),
    normalizePath(plan$directory, winslash = "/", mustWork = TRUE)
  )
  expect_error(validate_batch(plan, resume = FALSE), "already started")
  expect_error(write_validation_batch_reports(plan), "Reports already exist")
  expect_error(write_validation_batch_reports(plan, reference_context_columns = "absent"),
               "must name public input columns")
  unlink(source)
  expect_true(validate_batch(plan)$complete)
  writeLines("changed", file.path(plan$directory, plan$files$result[[1]]))
  expect_error(validate_batch(plan), "Saved validation result is missing or changed")
})

test_that('a changed planned workbook is rejected before validation', {
  root <- withr::local_tempdir()
  input_dir <- file.path(root, 'input'); dir.create(input_dir)
  source <- file.path(input_dir, 'survey.xlsx')
  file.copy(form.model::resolve_package_resource_path('examples/survey/form.xlsx', 'form.model'), source)
  model <- upstream_model()
  files <- data.frame(path = source, relative = 'survey.xlsx', job = 'survey')
  jobs <- data.frame(id = 'survey', resource = 'survey', plan = 'survey')
  bundle <- list(survey = list(plans = list(survey = create_validation_plan(model)), references = list()))
  plan <- write_validation_batch_plan(files, jobs, bundle, file.path(root, 'batch'))
  writeLines('changed', source)
  expect_error(validate_batch(plan), 'input is missing or changed')
})

test_that("two validation workers save each workbook's own result", {
  skip_if_not_installed("openxlsx")
  root <- withr::local_tempdir()
  inputs <- file.path(root, "inputs")
  dir.create(inputs)
  filenames <- c("valid.xlsx", "invalid.xlsx")
  paths <- file.path(inputs, filenames)
  openxlsx::write.xlsx(list(Values = data.frame(value = 17L)), paths[1], colNames = FALSE)
  openxlsx::write.xlsx(list(Values = data.frame(value = "unknown")), paths[2], colNames = FALSE)
  files <- data.frame(path = paths, relative = filenames, job = "values")
  jobs <- data.frame(id = "values", resource = "values", plan = "values")
  resources <- list(values = list(plans = list(values = create_validation_plan(field_model("integer"))),
                                  references = list()))
  plan <- write_validation_batch_plan(files, jobs, resources, file.path(root, "batch"))
  state <- validate_batch(plan, workers = 2L)
  expect_true(state$complete)
  expect_setequal(names(state$outcomes), filenames)
  for (i in seq_along(filenames)) {
    outcome <- state$outcomes[[filenames[i]]]
    expect_identical(outcome$status, c("valid", "invalid")[i])
    saved <- readRDS(file.path(plan$directory, outcome$result))
    expect_identical(saved$input, filenames[i])
    expect_identical(saved$result$source, filenames[i])
    expect_identical(saved$input_sha256, form.model::compute_file_sha256(paths[i]))
    expect_identical(saved$result$status, outcome$status)
    expect_identical("Values/value/type_integer" %in% saved$result$findings$rule_id, i == 2L)
  }
})

batch_guard_plan <- function(root) {
  source <- test_path("fixtures", "stored-values.xlsx")
  inputs <- data.frame(path = source, relative = basename(source), job = "values")
  jobs <- data.frame(id = "values", resource = "values", plan = "values")
  resources <- list(values = list(plans = list(values = create_validation_plan(field_model("integer"))),
                                  references = list()))
  write_validation_batch_plan(inputs, jobs, resources, file.path(root, "batch"))
}

test_that("validation preserves a batch lock held by another host", {
  plan <- batch_guard_plan(withr::local_tempdir())
  lock <- file.path(plan$directory, ".pipeline-lock")
  dir.create(lock)
  owner <- list(pid = 1L, host = paste0(Sys.info()[["nodename"]], "-other"))
  owner_path <- file.path(lock, "owner.rds")
  saveRDS(owner, owner_path)

  expect_error(validate_batch(plan), "Another stage owns the batch lock")
  expect_identical(readRDS(owner_path), owner)
  expect_false(file.exists(file.path(plan$directory, "validation.rds")))
})

test_that("validation rejects a changed resource bundle before processing its workbook", {
  plan <- batch_guard_plan(withr::local_tempdir())
  path <- file.path(plan$directory, plan$resources$values$file)
  bundle <- readRDS(path)
  bundle$references <- list(changed = list(values = "new code"))
  saveRDS(bundle, path)

  expect_error(validate_batch(plan), "Frozen validation resources changed: values", fixed = TRUE)
  expect_false(file.exists(file.path(plan$directory, plan$files$result)))
  expect_false(dir.exists(file.path(plan$directory, ".pipeline-lock")))
})

test_that("batch reports require a completed validation stage", {
  plan <- batch_guard_plan(withr::local_tempdir())
  expect_error(write_validation_batch_reports(plan), "Run the validation stage first")
  saveRDS(list(plan_id = plan$id, complete = FALSE), file.path(plan$directory, "validation.rds"))
  expect_error(write_validation_batch_reports(plan), "validation stage is incomplete")
  expect_false(dir.exists(file.path(plan$directory, "reports")))
})

test_that("a batch plan rejects ambiguous jobs, paths and grouping metadata", {
  directory <- file.path(withr::local_tempdir(), "batch")
  source <- test_path("fixtures", "stored-values.xlsx")
  files <- data.frame(path = source, relative = "2025/survey.xlsx", job = "survey", year = "2025")
  jobs <- data.frame(id = "survey", resource = "values", plan = "values")
  resources <- list(values = list(plans = list(values = create_validation_plan(field_model("integer"))),
                                  references = list()))
  plan <- function(inputs = files, definitions = jobs) {
    write_validation_batch_plan(inputs, definitions, resources, directory, group_columns = "year")
  }

  expect_error(plan(files[names(files) != "year"]), "Missing batch input columns")
  expect_error(plan(definitions = jobs["id"]), "Missing batch job columns")
  expect_error(plan(definitions = transform(jobs, id = "")), "Invalid job column: id")
  expect_error(plan(transform(files, job = "unknown")), "Each input must identify one unique job")
  expect_error(plan(rbind(files, files)), "Duplicate input path")
  expect_error(plan(transform(files, year = 2025L)), "Grouping and identity columns must contain text")
  expect_error(plan(transform(files, year = "2024")), "Input path differs from grouping metadata")
  expect_error(plan(transform(files, relative = "logs/survey.xlsx", year = "logs")),
               "reserved publication directory")
  expect_error(plan(definitions = transform(jobs, resource = "missing")), "Missing resource bundle")
  expect_error(plan(definitions = transform(jobs, plan = "missing")), "Missing rule plan for job")
  expect_false(dir.exists(directory))
})

test_that("publication rejects altered reports and stale validation results", {
  root <- withr::local_tempdir()
  plan <- batch_guard_plan(root)
  validate_batch(plan)
  reports <- write_validation_batch_reports(plan)
  summary <- file.path(reports, plan$files$relative, "summary.csv")
  read_summary <- function(path) {
    data <- utils::read.csv(path, fileEncoding = "UTF-8-BOM")
    data$generated_at <- NULL
    data
  }
  original <- read_summary(summary)
  writeLines("edited report", summary)
  output <- file.path(root, "public")
  expect_error(prepare_validation_batch_publication(plan, output = output),
               "Report artifact is missing or changed")
  expect_false(file.exists(output))

  write_validation_batch_reports(plan, overwrite = TRUE)
  expect_identical(read_summary(summary), original)
  prepare_validation_batch_publication(plan, output = output)
  expect_true(file.exists(file.path(output, "index.html")))
  expect_error(prepare_validation_batch_publication(plan, output = output),
               "Publication output already exists")

  state_path <- file.path(plan$directory, "validation.rds")
  state <- readRDS(state_path)
  state$finished_at <- "2025-01-01T00:00:00Z"
  saveRDS(state, state_path)
  other <- file.path(root, "other")
  expect_error(prepare_validation_batch_publication(plan, output = other),
               "Validation results changed")
  expect_false(file.exists(other))
})

test_that("workbook and publication formats are independent", {
  root <- withr::local_tempdir()
  plan <- batch_guard_plan(root)
  validate_batch(plan)
  expect_error(write_validation_batch_reports(plan, standalone = NA), "standalone")
  expect_error(prepare_validation_batch_publication(plan, standalone = 1), "standalone")
  for (offline in c(FALSE, TRUE)) {
    dir <- write_validation_batch_reports(plan, standalone = offline, overwrite = TRUE)
    expect_identical(all(endsWith(list.files(dir, recursive = TRUE), ".html")), offline)
    for (publish_offline in c(FALSE, TRUE)) {
      output <- file.path(root, paste("publication", offline, publish_offline))
      prepare_validation_batch_publication(plan, output, standalone = publish_offline)
      files <- list.files(output, recursive = TRUE)
      expect_true("index.html" %in% files)
      expect_identical(all(endsWith(files, ".html")), publish_offline)
      page <- readLines(file.path(output, "index.html"))
      expect_identical(any(grepl('download="files.csv"', page, fixed = TRUE)), publish_offline)
      expect_identical(any(grepl("report-assets/", page, fixed = TRUE)), !publish_offline)
    }
  }
})

test_that("a publication ZIP includes only linked offline pages from saved reports", {
  root <- withr::local_tempdir()
  plan <- batch_guard_plan(root)
  validate_batch(plan)
  reports <- write_validation_batch_reports(plan)
  before <- list.files(reports, recursive = TRUE)
  path <- write_validation_batch_publication_zip(plan, file.path(root, "review.zip"))
  pages <- utils::unzip(path, list = TRUE)$Name
  expect_true("publication/index.html" %in% pages)
  expect_true(any(grepl("^publication/.+/index.html$", pages)))
  expect_true(all(startsWith(pages, "publication/") & endsWith(pages, ".html")))
  expect_identical(list.files(reports, recursive = TRUE), before)
  utils::unzip(path, exdir = root)
  html <- readLines(file.path(root, "publication", "index.html"))
  expect_true(any(grepl('download="files.csv"', html, fixed = TRUE)))
  expect_false(any(grepl("report-assets/", html, fixed = TRUE)))
})
