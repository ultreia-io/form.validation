test_that("plans expose stable rule identities and preserve declared severity", {
  model <- fixture_model()
  before <- form.model::form_definition(model)
  plan <- create_validation_plan(model)
  ids <- vapply(plan$rules, function(rule) rule$id, character(1))
  expect_true(all(c("sheet/Cover/present", "field/Observations.unit/enum",
                    "field/Observations.unit/required_field",
                    "field/Observations.id/unique", "field/Observations.site/reference") %in% ids))
  expect_false(anyDuplicated(ids) > 0L)
  expect_identical(plan$rules[[match("field/Observations.site/reference", ids)]]$severity, "warning")
  expect_identical(form.model::form_definition(model), before)
  expect_identical(ids, vapply(create_validation_plan(model)$rules, function(rule) rule$id, character(1)))
})

test_that("unsupported declarations and rule collisions fail explicitly", {
  model <- fixture_model()
  model$sheets$Cover$fields$title$unique <- TRUE
  expect_error(create_validation_plan(model), "unique: true requires a table layout",
               class = "model_form_error")
  d <- fixture_definition()
  d$sheets[[2]]$fields[[2]]$unknown <- TRUE
  model <- fixture_model()
  model$sheets <- d$sheets
  expect_error(create_validation_plan(model), "unsupported property")
  duplicate <- create_validation_rule("field/Observations.id/type", function(...) NULL)
  expect_error(create_validation_plan(fixture_model(), list(duplicate)), "Duplicate rule IDs")
  expect_error(create_validation_plan(fixture_model(), list(list(id = "fake"))), "validation_rule")
})
