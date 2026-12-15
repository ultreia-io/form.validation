# form.validation 0.14.0

* [feature] Save offline HTML reports with `write_validation_report_zip()` and `write_validation_batch_publication_zip()`.
* [feature] Open individual HTML reports offline by default. Use `standalone = FALSE` for HTTP serving.
* [feature] Enable offline workbook reports and complete batch publications independently with `standalone = TRUE`.
* [feature] Highlight the local report URL in the R console when starting a preview.
* [fix] Resolve relative paths before writing shared report assets to avoid Windows path length errors in nested batch reports.

# form.validation 0.13.0

* [feature] Use catalogue IDs in reference evidence folder names.
* [feature] Let `preview_validation_report()` open a report directory.

# form.validation 0.12.0

* [dependencies] Require form.model 0.14.0.
* [feature] Rename the callback argument `parameters` to `settings`.
* [feature] Resolve generated callbacks and check rule settings at plan load.
* [feature] Allow business rules to define a settings checker.
* [feature] Reuse the built-in `pattern` in business rules.
* [feature] Support `minimum_field` and exclusive bounds.
* [feature] Use model severities for patterns, enumerations, bounds and sequences.
* [feature] Move table row counts out of generated rules. Set `report_row_counts = FALSE` to omit them.
* [docs] Add the validation engine guide and the built-in rule reference.
* [ci] Reuse the checked package across platforms, site builds and releases.

# form.validation 0.11.0

* [dependencies] Require form.model 0.12.0 or later.
* [feature] Remove support for legacy `reference_index` objects.
* [feature] Standardize rule IDs and callback signatures for generated and business rules.
* [feature] Use `{}` for generated rules without parameters.
* [fix] Include conversion evidence in aggregate reports for unversioned plans.
* [docs] Map model declarations to generated rules in the validation specification.
* [docs] Document all 29 built-in rules with their stage, scope and YAML examples.
* [docs] Add a guide to writing a custom rule that checks two fields.
* [docs] Show how to save and reuse prepared catalogues in RDS files.

# form.validation 0.10.1

* [dependencies] Install form.model from its 0.11.0 GitHub release.

# form.validation 0.10.0

* [dependencies] Require form.model 0.10.0.
* [feature] Load generated and optional business rules directly from their YAML files.
* [feature] Run all structure rules before field rules.
* [feature] Group generated rules by sheet and check fixed-cell dimensions separately.
* [feature] Report one mandatory finding per missing primary-key component.
* [feature] Apply date-time patterns to text.

# form.validation 0.9.0

* [feature] Validate fixed-cell worksheets at their declared field addresses. Cells outside the supplied grid are treated as empty.
* [feature] Record fixed-cell extents as `cell_rows` and `cell_columns` in structure rules. Regenerate rulesets that use `min_rows`.
* [dependencies] Require form.model 0.9.0 from its GitHub tag.

# form.validation 0.8.0

* [feature] Clarify the public function names for reading workbooks, loading rules, preparing data and publishing reports. Recreate saved batch plans that call the former names.
* [feature] Use separate catalogue configuration and source files through form.model.
* [docs] Update the validation guides and publish only public help on the website.
* [dependencies] Require form.model 0.8.0 from its GitHub release.
* [build] Show archive creation and R CMD check as separate CI steps.

# form.validation 0.7.0

* [feature] Rename public functions to clarify their actions; remove the former API names.
* [feature] Generate reference rules from catalogue lookups, preserving explicit case-matching overrides.
* [feature] Use form.model for reference matching and report reference evidence by catalogue.
* [feature] Validate row-level information requirements with at-least-one rules.
* [feature] Open individual and batch validation reports in a local browser with optional servr support.
* [docs] Clarify terminology and add runnable survey and local report examples.
* [dependencies] Require form.model >= 0.7.0 for form models and catalogue lookups.
* [build] Run routine Linux checks and Codecov, then verify all four environments before opening a release PR.
* [build] Publish the checked archive and enable CRAN submission with SUBMIT_TO_CRAN.
* [build] Use standard pkgdown builds with prepared download assets.

# form.validation 0.6.0

* Remove legacy `reference` rules; use `code_list` instead.
* Match enums case-insensitively by default; use YAML `ignore_case: false` for strict matching.
* Match code lists case-insensitively by default; use YAML `ignore_case: false` for strict matching.
* Match registries case-insensitively by default; use YAML `ignore_case: false` for strict matching.

# form.validation 0.5.0

* Validate parent keys, grouped sequences, and field-to-field numeric maximums.
* Publish JSON-free aggregate and evidence reports with source forms and locations.
* Handle primary-key evidence from validation plans without a rules version.
* Update form.model from 0.4.0 to 0.5.1 and form.references from 0.1.0 to 0.2.1.
* Exercise the enriched survey and batch publication in the test suite.

# form.validation 0.4.0

* Validate table primary keys and report missing or duplicate keys as evidence.
* Generate code-list and registry checks from model declarations.
* Run batch validation, individual reports and aggregate publication in parallel when requested.
* Update `form.model` from 0.3.1 to 0.4.0.
* Use `form.references` to load verified reference data in the survey example.
* Clarify internal validation and report documentation.

# form.validation 0.3.0

* Add table row counts, internal blank-row warnings and Information findings cards.
* Add contextual evidence reports for individual forms and aggregates, reusing prepared evidence.
* Update dependency from `form.model` 0.3.0 to 0.3.1.
* Prepare for CRAN submission: include generated help and the vignette index, and update maintainer details.
* Improve website branding, documentation links and coverage reporting.
* Update Linux CI containers and website dependency caching.

# form.validation 0.2.1

* Install `form.model` from its release archive, including generated documentation.

# form.validation 0.2.0

* Rename package `model.validation` to `form.validation`.
* Update dependency to `form.model` 0.3.0.
* Add optional value conversion, whitespace trimming and missing-value handling.
* Separate batch validation, report generation and publication preparation; support resuming interrupted batches.
* Add aggregate reports and evidence reports for code lists, registries and conversion errors.
* Improve report navigation, filtering and performance for large batches.
* Simplify documentation and automate releases.

# model.validation 0.1.0

* Generate versioned structural and field rules from model.form definitions and reject stale rule files.
* Validate worksheet grids in stages, running content checks only after structural checks pass.
* Apply field types and constraints, code-list references, and explicitly registered custom rules.
* Return findings with source coordinates and distinguish validation errors from unfinished or failed checks.
* Support reusable reference snapshots, registry matching helpers, and optional data preparation.
* Read Excel workbooks while retaining cell positions and individual value types.
* Export summary and findings CSV files and interactive HTML reports that load them over HTTP.
* Share local report assets and support custom stylesheets and logos.
* Include an end-to-end survey validation example.
