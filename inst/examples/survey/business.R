# Business rule Observations/total_count in stages.content.
# inputs$count contains the prepared count field and its Excel coordinates.
# context is unused. parameters$maximum is the permitted total.
# Return a finding above the maximum or NULL when the total is within it.
# Signal incomplete validation when a supplied count cannot be summed.
rule_content_total_count <- function(inputs, context, parameters) {
  field <- inputs$count
  if (any(field$filled & !field$typed)) {
    form.validation::signal_validation_incomplete("Total count needs numeric observations")
  }
  maximum <- parameters$maximum
  if (!is.numeric(maximum) || length(maximum) != 1L || !is.finite(maximum)) {
    stop("Business parameter maximum must be one finite number")
  }
  total <- sum(field$values)
  if (total > maximum) {
    form.validation::create_validation_finding("Total count exceeds the budget",
      sheet = field$sheet, field = field$field, column = field$column,
      value = total, expected = maximum)
  }
}
