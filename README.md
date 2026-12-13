# form.validation

[![Build](https://img.shields.io/github/actions/workflow/status/ultreia-io/form.validation/R-CMD-check-linux-release.yaml?branch=develop&label=Build&logo=githubactions&logoColor=white)](https://github.com/ultreia-io/form.validation/actions/workflows/R-CMD-check-linux-release.yaml?query=branch%3Adevelop)
[![Website](https://img.shields.io/badge/website-documentation-blue?logo=readthedocs&logoColor=white)](https://ultreia-io.github.io/form.validation/index.html)
[![License](https://img.shields.io/badge/license-LGPL--2.1-blue?logo=gnu&logoColor=white)](https://github.com/ultreia-io/form.validation/blob/main/LICENSE)

[![Latest release](https://img.shields.io/github/v/release/ultreia-io/form.validation?sort=date&label=Latest%20release&color=blue&logo=github&logoColor=white)](https://github.com/ultreia-io/form.validation/releases/latest)
[![CRAN release](https://img.shields.io/badge/dynamic/json?url=https%3A%2F%2Fcrandb.r-pkg.org%2Fform.validation&query=%24.Version&label=CRAN%20release&color=brightgreen&logo=r&logoColor=white)](https://CRAN.R-project.org/package=form.validation)

[![Coverage develop](https://img.shields.io/codecov/c/github/ultreia-io/form.validation/develop?label=coverage%20develop&logo=codecov)](https://app.codecov.io/gh/ultreia-io/form.validation/tree/develop)
[![Coverage main](https://img.shields.io/codecov/c/github/ultreia-io/form.validation/main?label=coverage%20main&logo=codecov)](https://app.codecov.io/gh/ultreia-io/form.validation/tree/main)

## About this project

> `form.validation` checks submitted forms against their form models and produces findings with precise locations.

It prepares validation rules from form models and accepts explicit reference values and custom business checks.

The `structure` stage runs first. The `content` stage runs once the structure stage passes. Both stages can include generated and business rules.

Consumers can validate an Excel form or supply worksheet data directly, then inspect findings or produce reports.

Batch operations reuse prepared validation plans and references, and reports can be rebuilt from saved results.

## Installation

The first CRAN submission is pending. Once available, install the latest version from CRAN:

``` r
# Install form.validation from CRAN.
install.packages("form.validation")
```

Alternatively, install the latest GitHub release:

``` r
# Install the package installer once.
install.packages("pak")
# Install the latest released form.validation package.
pak::pak("ultreia-io/form.validation@*release")
```

`pak` downloads the package and installs its dependencies automatically.

For the development version:

``` r
# Install form.validation from the development branch.
pak::pak("ultreia-io/form.validation@develop")
```

## Documentation

### Reference

- [Terminology](https://ultreia-io.github.io/form.validation/terminology.html) — definitions used in validation plans, findings and reports.
- [Validation specification](https://ultreia-io.github.io/form.validation/validation-specification.html) — YAML rule syntax, validation stages and results.
- [Validation rule reference](https://ultreia-io.github.io/form.validation/validation-rule-reference.html) — built-in checks by stage and scope.
- [Validation engine](https://ultreia-io.github.io/form.validation/validation-engine.html) — plan loading, worksheet values and callback arguments.
- [Validation reports](https://ultreia-io.github.io/form.validation/articles/validation-reports.html) — report contents and the evidence behind each finding.
- [R API reference](https://ultreia-io.github.io/form.validation/reference/index.html) — functions and rule callbacks, with their arguments and return values.

### Guides

- [Getting started](https://ultreia-io.github.io/form.validation/articles/form.validation.html) — validate the bundled survey workbook and inspect its findings.
- [Authoring validation rules](https://ultreia-io.github.io/form.validation/articles/rules-authoring.html) — generate rules from a model and add a business rule.
- [Write a rule for two fields](https://ultreia-io.github.io/form.validation/articles/write-business-rule.html) — declare the inputs in YAML and check them together in an R callback.
- [Using validation in your package](https://ultreia-io.github.io/form.validation/articles/downstream-packages.html) — bundle validation rules and use them to check submissions.

### For developers

- [Contributing](https://ultreia-io.github.io/form.validation/CONTRIBUTING.html) — prepare and submit a change.
- [Maintainer guide](https://ultreia-io.github.io/form.validation/DEVELOPMENT.html) — run local checks and prepare a release.
- [CI workflows](https://ultreia-io.github.io/form.validation/CI.html) — follow the platform checks, site deployment and release workflows.

## Related packages

- [form.model](https://github.com/ultreia-io/form.model) defines forms and prepares their reference lookups.
- [form.tools](https://github.com/ultreia-io/form.tools) writes and splits forms using their layouts and keys.
