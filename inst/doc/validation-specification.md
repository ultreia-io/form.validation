# Validation specification

The validation files describe which checks to run against a form model and in what order. The form model supplies the declarations used to generate checks. Custom checks are supplied as R callbacks.

Validation currently runs rules in two stages, in this order:

1. **`structure`** checks the layout of the input, including which sheets are present, their order and their dimensions.
2. **`content`** checks the data in those sheets, including individual field values, keys and relationships between rows.

## 1 Schema validation {#schema-validation}

The schema describes generated and business rule files. When loading a plan, `form.validation` checks their structure, model identity and rules version. A structural check with an expected value records it in the rule. Loading a plan reads the ordered structure and content rules directly from YAML.

[Download the validation schema (YAML)](https://ultreia-io.github.io/form.validation/schema/validation-1.0.0.yaml){download="validation-1.0.0.yaml"}

## 2 Validation files at a glance {#organize-the-validation-files}

The survey example includes these rule files and callbacks.

Table: Survey validation files

| File                                                                        | Purpose                                              |
| --------------------------------------------------------------------------- | ---------------------------------------------------- |
| [`generated-validation.yaml`](https://ultreia-io.github.io/form.validation/examples/survey/generated-validation.yaml) | Lists the structure and content checks derived from the form model. |
| [`business-validation.yaml`](https://ultreia-io.github.io/form.validation/examples/survey/business-validation.yaml)   | Declares the survey’s custom business check.         |
| [`business.R`](https://ultreia-io.github.io/form.validation/examples/survey/business.R)                               | Implements the R callback for that check.            |

## 3 Shared document header {#document-header}

Each generated or business ruleset identifies the format, the rules version and the form model it applies to.

Table: Syntax of the shared header

| Property                   | Required | Purpose                             |
| -------------------------- | -------- | ----------------------------------- |
| `schema_version`           | Yes      | Selects the validation YAML format. |
| `rules_version`            | Yes      | Identifies a revision of the rules. |
| [`model`](#model-identity) | Yes      | Identifies the expected form model. |

### 3.1 Schema and rules versions {#schema-and-rules-versions}

Use the string `"1.0.0"` for `schema_version`. Use the same non-empty `rules_version` string in every rule file loaded together.

The survey uses rules version `"1"` for form model version `"1.0.0"`.

```yaml
schema_version: "1.0.0"
rules_version: "1"
model:
  id: survey
  version: "1.0.0"
```

### 3.2 Model identity (`model`) {#model-identity}

The two properties must match the identity of the model supplied to the reader.

Table: Syntax of `model`

| Property  | Required | Purpose                           |
| --------- | -------- | --------------------------------- |
| `id`      | Yes      | Matches the form model’s ID.      |
| `version` | Yes      | Matches the form model’s version. |

## 4 Loading rule files {#validation-process}

Load the generated rules first. For a named form, `load_named_validation_plan()` then loads the matching business file if it exists. Additional business files run in the order supplied within each stage.

## 5 Structural checks {#structure-ruleset}

Both files can contribute rules to a stage. The validator runs every rule under `stages.structure`, in file order. A structural error or an unfinished structural rule blocks the entire content stage. Structural warnings can be reported while validation continues.

The survey expects six sheets. Metadata uses fixed cells and must reach row 5 and column 3. Observations is a table with exactly eleven columns. These are some of its generated checks.

```yaml
stages:
  structure:
    Metadata/sheet_present: {}
    Metadata/sheet_position: 1
    Metadata/sheet_minimum_row_count: 5
    Metadata/sheet_minimum_column_count: 3
    Observations/sheet_present: {}
    Observations/sheet_position: 2
    Observations/sheet_column_count: 11
```

Each sheet has its own presence, relative position and dimension checks. Position checks compare only declared sheets present in the input. The validator ignores additional sheets. Fixed-cell minima allow larger sheets.

Content rules follow the same sheet order. Each table’s block starts with its informational row count. The comment above each sheet counts its declared rules by severity for that stage.

## 6 Generated rules {#read-a-rule}

The generated ruleset records the checks derived from the form model. The supplied form model locates fields in the input. The YAML specifies the checks to execute. The first segment of a rule ID is the worksheet name. In a field rule ID, the second segment is the field name. Use `<sheet_name>/<check>` for a worksheet and `<sheet_name>/<field_name>/<check>` for one of its fields.

In a generated callback, `inputs$target$sheet` is the worksheet name. For a field rule, `inputs$target$field` is the field name within that sheet and `inputs$target$id` is its full model ID. The executor supplies the submitted values and their worksheet coordinates separately in `inputs$cells`.

In R, the callback receives its settings directly in `parameters`. For example, an enumeration reads `parameters$allowed_values`, and a sequence reads `parameters$start`, `parameters$group_by` and the optional `parameters$pattern`. The R reference lists the parameter names for each rule.

Table: Syntax of a generated rule entry

| Property      | Required | Purpose                                                       |
| ------------- | -------- | ------------------------------------------------------------- |
| `value`       | Conditional | Carries the parameter when the rule needs one.               |
| `severity`    | No       | Records the generated severity. The default is `error`.       |
| `ignore_case` | No       | Records case-sensitive matching from the model or catalogue lookup. |
| `exclusive`   | No       | Rejects equality for numeric and companion-field bounds when `true`. The default is `false`. |

The generated YAML records the rule IDs, order, values, severities and case settings used at execution. After changing a constraint, change its model declaration and regenerate the rules. See [Reference matching](#reference-matching) for how case settings are resolved.

> **Convention over configuration**
>
> Use `{}` for a rule with no parameter, such as `mandatory` or `type_latitude`. The entry itself declares the check. If you need to set its severity, supply just `severity` in the mapping.
>
> A scalar or sequence directly under a rule ID is shorthand for its `value`. Use a mapping to write `value` alongside other properties.

### 6.1 From model declarations to validation rules {#from-model-declarations-to-validation-rules}

Start with a declaration in the left column to find its rule ID in the generated YAML. Each rule ID links to the R callback that executes it. In the IDs below, `S` stands for the sheet name and `F` for the field name.

Table: Sheet structure — generated under `stages.structure`

| Model declaration | Generated rule ID | What it checks |
| --- | --- | --- |
| An entry under `sheets` | [`S/sheet_present`](reference/rule_structure_sheet_present.html) | The declared sheet exists. |
| Order of entries under `sheets` | [`S/sheet_position`](reference/rule_structure_sheet_position.html) | The sheet appears in the declared order relative to other present, declared sheets. |
| `layout.kind: cells` and field locations | [`S/sheet_minimum_row_count`](reference/rule_structure_sheet_minimum_row_count.html) | The sheet reaches the largest declared row. |
| `layout.kind: cells` and field locations | [`S/sheet_minimum_column_count`](reference/rule_structure_sheet_minimum_column_count.html) | The sheet reaches the largest declared column. |
| `layout.kind: table` and the entries under `fields` | [`S/sheet_column_count`](reference/rule_structure_sheet_column_count.html) | The column count equals the number of declared fields. |

For table sheets, `layout.start_row` locates the first data row. The generator also emits [`S/row_count`](reference/rule_content_row_count.html) under `stages.content`. This informational rule reports how many rows were loaded. It requires no expected count in the model.

Table: Table keys and row constraints — generated under `stages.content`

| Model declaration | Generated rule ID | What it checks |
| --- | --- | --- |
| `primary_key: [station, observation_id]` | [`S/station/mandatory`](reference/rule_content_mandatory.html), [`S/observation_id/mandatory`](reference/rule_content_mandatory.html) | Each component has a value. A component also marked `mandatory: true` gets this check only once. |
| Same `primary_key` | [`S/primary_key_unique`](reference/rule_content_primary_key_unique.html) | Complete, correctly typed keys are unique across rows. |
| `parent_key` | [`S/parent_key`](reference/rule_content_parent_key.html) | A complete, correctly typed child key matches a parent primary key. Omitting `fields` uses the parent’s key field names. |
| `unique_key` | [`S/unique_key`](reference/rule_content_unique_key.html) | Complete, correctly typed combinations are unique. Rows with a missing component are allowed. |
| `at_least_one.fields` | [`S/at_least_one`](reference/rule_content_at_least_one.html) | Each populated row supplies at least one listed field. The declaration can set the finding’s severity. |

Table: Field types and constraints — generated under `stages.content`

| Model declaration | Generated rule ID | What it checks |
| --- | --- | --- |
| `type` | [`S/F/type_<type>`](#field-type-checks) | A supplied value conforms to the field’s declared type. |
| `mandatory: true` | [`S/F/mandatory`](reference/rule_content_mandatory.html) | The field has a value. |
| `required_field` | [`S/F/required_field`](reference/rule_content_required_field.html) | The field has a value when the named field is filled. |
| `unique: true` | [`S/F/unique`](reference/rule_content_unique.html) | Supplied values are distinct across table rows. |
| `enum` | [`S/F/enum`](reference/rule_content_enum.html) | The value belongs to the allowed list. The rule carries the effective case setting for text. |
| `reference` | [`S/F/reference`](reference/rule_content_reference.html) | The value matches a catalogue record using the resolved lookup’s matching and case settings. The binding supplies the severity. |
| `minimum` | [`S/F/minimum`](reference/rule_content_minimum.html) | The value is greater than or equal to the lower bound. |
| `maximum` | [`S/F/maximum`](reference/rule_content_maximum.html) | The value is less than or equal to the upper bound. |
| `minimum_field` | [`S/F/minimum_field`](reference/rule_content_minimum_field.html) | The value is greater than or equal to the named field’s value in the same record. |
| `maximum_field` | [`S/F/maximum_field`](reference/rule_content_maximum_field.html) | The value is less than or equal to the named field’s value in the same record. |
| `pattern` | [`S/F/pattern`](reference/rule_content_pattern.html) | The text matches the regular expression. |
| `sequence` | [`S/F/sequence`](reference/rule_content_sequence.html) | Numbering starts at `start` and advances by one in sheet order within each `group_by` combination. |

Bounds include equality by default. The generated rule carries `exclusive: true` when the model requires a strict comparison. For a field bound, `value` names the companion field on the same sheet.

```yaml
stages:
  content:
    Samples/minimum_length/minimum: {value: 0, exclusive: true}
    Samples/maximum_length/minimum_field: {value: minimum_length, exclusive: true}
```

### 6.2 Content checks {#generated-field-checks}

The content stage covers checks on fields and checks on rows or keys. Field rule IDs follow `<sheet_name>/<field_name>/<check>`. The check names follow the model declarations for `mandatory`, `required_field`, `enum`, `minimum`, `maximum`, `minimum_field`, `maximum_field`, `pattern`, `unique`, `sequence` and `reference`.

#### Type checks {#field-type-checks}

The field type selects a dedicated rule. For example, an integer field generates `type_integer: {}`. Each callback checks the supplied cell value. Presence is checked by the applicable presence rule.

| Field type | Generated rule ID |
| ---------- | ----------------- |
| `string` | [`S/F/type_string`](reference/rule_content_type_string.html) |
| `email` | [`S/F/type_email`](reference/rule_content_type_email.html) |
| `integer` | [`S/F/type_integer`](reference/rule_content_type_integer.html) |
| `number` | [`S/F/type_number`](reference/rule_content_type_number.html) |
| `latitude` | [`S/F/type_latitude`](reference/rule_content_type_latitude.html) |
| `longitude` | [`S/F/type_longitude`](reference/rule_content_type_longitude.html) |
| `boolean` | [`S/F/type_boolean`](reference/rule_content_type_boolean.html) |
| `date` | [`S/F/type_date`](reference/rule_content_type_date.html) |
| `datetime` | [`S/F/type_datetime`](reference/rule_content_type_datetime.html) |

This extract from the survey requires an integer count from zero through 1000 and allows the listed units.

```yaml
content:
  Observations/count/mandatory: {}
  Observations/count/type_integer: {}
  Observations/count/minimum: 0
  Observations/count/maximum: 1000
  Observations/unit/enum: [cm, m]
```

### 6.3 Primary and parent keys {#primary-keys}

A primary key generates a mandatory check for each field in the key and a sheet-level uniqueness check. Each missing component produces one field finding. Uniqueness reports every row sharing a complete, correctly typed key. Type checks report incorrectly typed components separately.

A parent key compares the complete, correctly typed child values with the parent sheet’s primary key, using the declared field order. Key findings keep their physical row numbers and the involved values.

These survey rules identify observations and link samples to their parent observations.

```yaml
content:
  Observations/station/mandatory: {}
  Observations/observation_id/mandatory: {}
  Observations/primary_key_unique: [station, observation_id]
  Samples/parent_key:
    value:
      sheet: Observations
      fields: [station, observation_id]
```

### 6.4 Unique keys and row completeness {#optional-composite-keys-and-row-completeness}

A unique key checks complete, correctly typed combinations and reports every occurrence of a duplicate. A sheet can declare both primary and unique keys. Each is checked independently, and parent relationships use the primary key.

A row completeness rule checks populated rows after preparation. Zero and `false` count as supplied values. A row is populated when any declared field has a supplied value. The rule uses the severity declared by `at_least_one`, with `error` as the default.

The survey’s notes use three fields as a unique key and report a warning when a populated row supplies none of the selected details.

```yaml
content:
  Notes/unique_key: [station, observation_id, category]
  Notes/at_least_one:
    value: [category, count, confirmed]
    severity: warning
```

### 6.5 Consecutive numbering (`sequence`) {#sequences}

A sequence check follows sheet order within each group, including when groups are interleaved. Findings give the expected number and cell location. Leading zeros in text identifiers are preserved.

In the survey, numbers start at 1 for the samples of each station and observation.

```yaml
content:
  Samples/sample_no/sequence:
    value:
      start: 1
      group_by: [station, observation_id]
```

When a text field declares a pattern, the generator also writes it into the sequence settings. For example, a four-digit item number generates:

```yaml
content:
  Items/item/sequence:
    value:
      start: 1
      group_by: [batch]
      pattern: '^[0-9]{4}$'
```

The sequence compares only values that match its pattern. A row still occupies its position in the group if its value fails the pattern. The separate `Items/item/pattern` rule reports the format issue. Omitting `value.pattern` disables this filter for the sequence.

### 6.6 Generated table observations {#table-observations}

Each table sheet gets a `row_count` observation. It reports the number of loaded data rows, including blank rows, as information.

The survey includes the following observation for its `Observations` sheet.

```yaml
content:
  Observations/row_count: {severity: info}
```

## 7 Custom rules {#custom-rules}

Put custom callbacks in the business file under `stages.structure` or `stages.content`. Declare only the stages you use. Within a stage, business rules run after generated rules.

Business and generated rules use the same ID format. Use `<sheet_name>/<control>` for a sheet or `<sheet_name>/<field_name>/<control>` for one field. The scope determines which model target the loader checks. The caller registers the function as `rule_<stage>_<control>`.

Table: Syntax of a custom rule entry

| Property      | Required | Purpose                                                               |
| ------------- | -------- | --------------------------------------------------------------------- |
| `severity`    | No       | Selects `error`, `warning` or `info`.                                 |
| `description` | No       | Gives the rule a human-readable description.                          |
| `inputs`      | No       | Maps input names to fully qualified model field IDs.                  |
| Other keys    | No       | Supply static values in the callback’s `parameters` argument.        |

The engine passes the target sheet as `parameters$sheet`. A field rule also receives its target field as `parameters$field`. An empty mapping adds no rule-specific parameters. A scalar or sequence supplies a parameter named `value`.

Declare `inputs`, `context` and `parameters` as named arguments in the callback signature. The loader rejects `...`. The plan loader reports the callback name, the YAML rule ID and any missing arguments. The context contains the model, worksheet data, prepared catalogues and validation options.

In the survey, `Observations/total_count` calls `rule_content_total_count()` with the prepared count field and a maximum total. See [Write a rule for two fields](https://ultreia-io.github.io/form.validation/articles/write-business-rule.html) for a callback that checks coordinates together.

```yaml
schema_version: "1.0.0"
rules_version: "1"
model:
  id: survey
  version: "1.0.0"
stages:
  content:
    Observations/total_count:
      inputs:
        count: Observations.count
      severity: warning
      description: Check the total count across observations.
      maximum: 1000
```

> **Convention over configuration**
>
> You can omit `severity` to report an error or omit `description` to use the rule ID as its description.

## 8 Reference and enum matching {#reference-matching}

A reference rule contains a catalogue/table/lookup ID and a matching mode. Each eligible value must match exactly one reference row. A zero-match result and an ambiguous match both produce findings at the rule’s severity.

The survey’s contact email binding generates the following rule.

```yaml
content:
  Metadata/contact_email/reference:
    value:
      id: registries/contacts/email
      matching: exact
    severity: warning
```

### 8.1 Case matching and aliases {#accept-alternate-reference-codes}

Declare case sensitivity for a text `enum` in the form model. For a reference check, set it in the catalogue lookup. The generated rules use `ignore_case: false` when the comparison is case-sensitive and omit the property for case-insensitive matching.

For example, the survey station lookup is case-sensitive, so the generated station rule records `ignore_case: false`.

Catalogue-owned aliases apply during matching, including the selected case policy. Alias targets must correspond to catalogue values. Comparisons preserve submitted values.

For example, the survey observer-code catalogue accepts `OLD-OBSERVER` as an alias for `ALICE`.

### 8.2 Name matching {#match-reference-names}

Catalogue matching starts with exact matches, then tries aliases, followed by normalized name matching when configured. The case policy also applies to the name fallback. Multiple matching rows remain ambiguous.

For example, the survey contact name lookup finds `Alice Example` when the input is `Example Alice`.

## 9 Execution and results {#interpret-the-result}

Use the result to distinguish findings in the submitted data from rules that could not complete.

### 9.1 Result fields {#result-fields}

Table: Validation results

| Result             | Meaning                                         |
| ------------------ | ----------------------------------------------- |
| `result$findings`  | Findings and their source locations.            |
| `result$execution` | Rules completed, skipped, unfinished or failed. |
| `result$complete`  | Whether all required validation completed.      |
| `result$valid`     | Whether the submission passed validation.       |

A submission passes when `result$complete` and `isTRUE(result$valid)` are both true.

### 9.2 Reuse plans and references {#reuse-plans-and-references}

Validation plans and prepared lookups can be reused across submissions with the same model, rules and catalogue data. Missing references make a dependent check incomplete. Malformed reference values can make it fail. These cases affect execution when the check has an eligible value to look up.

## 10 What’s next? {#read-next}

Follow [Authoring validation rules](https://ultreia-io.github.io/form.validation/articles/rules-authoring.html) to generate the rules and register a custom callback. See the [function reference](https://ultreia-io.github.io/form.validation/reference/index.html) for the R API.
