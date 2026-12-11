test_that('a survey batch freezes inputs and prepares reports from saved results', {
  root <- withr::local_tempdir()
  input_dir <- file.path(root, 'input')
  dir.create(input_dir)
  source <- file.path(input_dir, 'survey.xlsx')
  file.copy(form.model::resolve_package_resource_path('examples/survey/form.xlsx', 'form.model'), source)
  model <- upstream_model()
  references <- list("code_lists/stations/code" = list(values = c('ST01', 'ST02')),
    "code_lists/observers/code" = list(values = c('observer-1', 'observer-2')),
    'registries/contacts/email' = list(values = 'survey@example.org'))
  files <- data.frame(path = source, relative = '2026/survey.xlsx', job = 'survey', year = '2026')
  jobs <- data.frame(id = 'survey', resource = 'survey', plan = 'survey')
  bundles <- list(survey = list(plans = list(survey = create_validation_plan(model)), references = references))
  plan <- write_validation_batch_plan(files, jobs, bundles, file.path(root, 'batch'),
    group_columns = 'year', metadata = list(private_note = 'private-test-value'))
  state <- validate_batch(plan)
  expect_true(state$complete)
  expect_identical(state$outcomes[['2026/survey.xlsx']]$status, 'invalid')
  saved <- readRDS(file.path(plan$directory, plan$files$result[[1]]))$result
  expect_true(saved$structure_passed)
  expect_true(saved$complete)
  expect_true('field/Samples.sample_no/mandatory' %in% saved$findings$rule_id)
  reports <- write_validation_batch_reports(plan)
  expect_true(dir.exists(reports))
  publication <- prepare_validation_batch_publication(plan, comment = 'Survey batch')
  expect_true(file.exists(file.path(publication, 'index.html')))
  expect_true(file.exists(file.path(publication, '2026', 'survey.xlsx', 'index.html')))
  manifest <- jsonlite::read_json(paste0(publication, '.json'), simplifyVector = TRUE)
  expect_identical(manifest$comment, 'Survey batch')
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
    expect_identical("field/Values.value/type" %in% saved$result$findings$rule_id, i == 2L)
  }
})
