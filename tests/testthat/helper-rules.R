rule_paths <- function() {
  directory <- tempfile()
  dir.create(directory)
  write_validation_rules(fixture_model(), file.path(directory, "generated-validation.yaml"), version = "1")
}
change_rules <- function(path, change) {
  document <- form.validation:::read_rules_yaml(path)
  yaml::write_yaml(change(document), path)
}
business_path <- function() {
  path <- tempfile(fileext = ".yaml")
  yaml::write_yaml(list(schema_version = "1.0.0", rules_version = "1",
    model = list(id = "fixture", version = "1"), stages = list(content = list(`Observations/total_amount` = list(severity = "warning", maximum = 10)))), path)
  path
}
limit_check <- function(inputs, context, parameters) {
  stopifnot(context$config$custom$caller == "test")
  values <- context$data$Observations$amount
  bad <- which(values > parameters$maximum)
  if (length(bad)) do.call(rbind, lapply(bad, function(row) {
    create_validation_finding("Amount exceeds review limit", "Observations", "amount", row, 2,
      values[[row]], parameters$maximum)
  }))
}
