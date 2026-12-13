# Validation specification

A form model describes the workbook’s structure and the constraints on its data.

Two kinds of YAML files describe the rules.

- **Generated rules** translate the model’s declarations into checks.
- **Business rules** add checks for the form’s specific needs. This file is optional.

The engine loads these rules into a plan that can be reused across workbooks.

For each workbook, the result reports what the checks found and which checks completed.

## 1. Validation principles {#validation-principles}

### 1.1 Stages {#structure-ruleset}

The stage determines when a rule runs. The engine executes the stages in order:

1. **Structure** checks the workbook layout, including sheet presence, order and dimensions. The engine runs every structure rule, including business rules.
2. **Content** checks the data in those sheets, including field values, keys and relationships between rows. It starts only after the structure stage passes.

**If a structure check reports an error, fails to execute or is incomplete, the engine skips the entire content stage.**

### 1.2 Scope {#rule-scope}

The scope identifies what the rule checks:

- **Sheet** — The target is a worksheet. Checking a sheet’s position is a structure rule. Checking that its primary key is unique across rows is a content rule. Both have sheet scope.
- **Field** — The target is a named field on a worksheet. A rule may read a companion field, for example when a unit is required whenever a length is supplied.

### 1.3 Severity {#severity}

A rule’s severity determines how its findings affect the validation result. Every finding from the rule inherits that severity.

| Severity | Meaning | Effect on validation |
| --- | --- | --- |
| `error` (default) | The workbook violates a requirement. | Any error finding makes the workbook invalid. A structure error also blocks the content stage. |
| `warning` | The workbook contains something to review. | Validation continues. The workbook can pass with warnings. |
| `info` | The finding records an observation about the workbook. | Validation continues. The observation has no effect on validity. |

Severity applies to findings. If a callback fails or cannot complete its check, the engine records that separately in the [execution results](#result-fields).

## 2. Validation files (YAML) {#organize-the-validation-files}

The YAML puts the validation principles into practice. Each rule sits under its
stage, names its target in its ID and can set the severity of its findings. The
survey files show how the generated and business rules fit together.

| File                                                                        | Purpose                                              |
| --------------------------------------------------------------------------- | ---------------------------------------------------- |
| [`generated-validation.yaml`](https://ultreia-io.github.io/form.validation/examples/survey/generated-validation.yaml) | Lists the structure and content checks derived from the form model. |
| [`business-validation.yaml`](https://ultreia-io.github.io/form.validation/examples/survey/business-validation.yaml)   | Declares the survey’s custom business check.         |
| [`business.R`](https://ultreia-io.github.io/form.validation/examples/survey/business.R)                               | Implements the R callback for that check.            |

### 2.1 Shared header and stages {#document-header}

Both rule files use the same header. The top-level `stages` mapping contains the rules to run. This excerpt shows one entry from each stage of the survey’s generated file:

```yaml
schema_version: "1.0.0"
rules_version: "1"
model: {id: survey, version: "1.0.0"}
stages:
  structure:
    Observations/sheet_present: {}
  content:
    Observations/count/type_integer: {}
```

| Header property | Required value |
| --- | --- |
| `schema_version` | The format version as a string, currently `"1.0.0"`. |
| `rules_version` | The same non-empty version string in every ruleset loaded together. |
| `model` | The `id` and `version` of the form model supplied when loading the plan. |

### 2.2 Rule declarations {#read-a-rule}

A rule ID identifies the target and the check name.

| Scope | Rule ID format | Target | Check name |
| --- | --- | --- | --- |
| Sheet | `<sheet_name>/<control>` | `<sheet_name>` | `<control>` |
| Field | `<sheet_name>/<field_name>/<control>` | `<sheet_name>/<field_name>` | `<control>` |

The value to the right of the ID supplies the rule settings. Use `{}` for a rule with no settings. A scalar or sequence is shorthand for its `value`. A mapping can carry named settings and an explicit [`severity`](#severity).

> **Convention over configuration**
>
> Omit `severity` to report an error. For model constraints with configurable
> severity, the generator writes `severity` on the generated rule only when
> the model selects `warning` or `info`. Business YAML can also omit
> `severity` when the default is suitable.

The generator translates model declarations into checks and groups them by sheet within each stage. One declaration can produce several checks. The saved YAML determines which checks a plan executes. Regenerate it when the model constraints change. See the [Validation rule reference](validation-rule-reference.html) for the rules available in each stage.

### 2.3 Business rule settings {#custom-rules}

A business rule uses the same stages and ID format. Its YAML entry can declare
a built-in `pattern` check for a field in the content stage. Supply the regular
expression as `value` and use `severity: warning` to warn about mismatches.
The loader verifies the expression when it reads the plan. [Pattern rule](reference/rule_content_pattern.html)

For a caller-supplied R callback, use the following properties.

| Property | Purpose |
| --- | --- |
| `inputs` | Maps a name chosen by the author to a fully qualified model field ID (`sheet.field`). |
| `description` | Describes the check. Defaults to the rule ID. |
| `severity` | Sets the severity of any findings. |
| Other keys | Supply named settings for this callback. |

### 2.4 Files loaded together {#validation-process}

For a named form, `load_named_validation_plan()` reads the generated file first,
then the business file if present. Within each stage, the generated rules come
first and the business files follow in the order supplied.

[Download the validation schema (YAML)](https://ultreia-io.github.io/form.validation/schema/validation-1.0.0.yaml){download="validation-1.0.0.yaml"}

## 3. From rules to a validation plan {#how-the-engine-calls-a-rule}

The engine reads the validation rules, resolves their targets against the form
model and prepares a plan. The same plan can be used to check multiple workbooks.

For each workbook, the engine runs the structure checks first. If structure
passes, it runs the content checks and records the findings and execution status.

The engine reference describes cell preparation, callback arguments and how to
add a model constraint. [Validation engine](validation-engine.html)

## 4. Execution and results {#interpret-the-result}

The result answers two questions. What did the checks find? Which checks could the engine complete?

### 4.1 Result fields {#result-fields}

Table: Validation results

| Result             | Meaning                                         |
| ------------------ | ----------------------------------------------- |
| `result$findings`  | Findings and their source locations.            |
| `result$execution` | Rules completed, skipped, unfinished or failed. |
| `result$complete`  | Whether all required validation completed.      |
| `result$valid`     | Whether the submission passed validation.       |

When structure prevents content checks from running, those checks appear in `result$execution` with status `skipped`. A submission passes when `result$complete` and `isTRUE(result$valid)` are both true.

### 4.2 Table row counts {#table-row-counts}

After the structure stage passes, the engine reports one finding per table. A
table with data gets an informational finding with its populated row count. An
empty table gets a warning. A row counts when it contains a value in a declared
data field. Headers and rows with only missing cells or empty strings are
excluded.

Set `config = list(report_row_counts = FALSE)` when validating a workbook or
writing a batch plan to omit these findings. The engine records row counts in
`result$findings` and includes them in reports. Regenerate any YAML rule file
that still declares `row_count` before loading it with this version.

### 4.3 Reuse plans and references {#reuse-plans-and-references}

Validation plans and prepared lookups can be reused across submissions with the same model, rules and catalogue data. Missing references make a dependent check incomplete. Malformed reference values can make it fail. These cases affect execution when the check has an eligible value to look up.
