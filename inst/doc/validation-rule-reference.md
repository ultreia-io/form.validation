# Validation rule reference

The rules below are generated from form model declarations. Select a model declaration to see the YAML it generates. Select a rule name for its R help page. The [Validation specification](validation-specification.html) describes the stages and execution order.

## 1. Validation rules {#validation-rules}

The **stage** determines when a rule runs. The engine checks the workbook layout in the structure stage before checking its data in the content stage.

The **scope** identifies the target named in the rule ID:

- **Sheet** — The rule checks a worksheet. It can check the layout or a relationship across rows, such as the uniqueness of a primary key.
- **Field** — The rule checks a named field on a worksheet. It can also read a companion field, for example to require a unit whenever a length is supplied.

### 1.1 Structure {#structure}

<span class="badge text-bg-primary">Stage: Structure</span>

| Rule | Scope | Model declaration | What it checks |
| --- | --- | --- | --- |
| [`sheet_present`](reference/rule_structure_sheet_present.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [Sheet declaration](#sheet-layout) | The declared sheet is present. |
| [`sheet_position`](reference/rule_structure_sheet_position.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [Order under `sheets`](#sheet-layout) | The sheet appears in the expected order among the declared sheets that are present. |
| [`sheet_column_count`](reference/rule_structure_sheet_column_count.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [Table layout and fields](#sheet-layout) | The table has the declared number of columns. |
| [`sheet_minimum_row_count`](reference/rule_structure_sheet_minimum_row_count.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [Fixed cell locations](#sheet-layout) | The sheet reaches the last declared row. |
| [`sheet_minimum_column_count`](reference/rule_structure_sheet_minimum_column_count.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [Fixed cell locations](#sheet-layout) | The sheet reaches the last declared column. |

### 1.2 Content {#content}

<span class="badge text-bg-primary">Stage: Content</span>

| Rule | Scope | Model declaration | What it checks |
| --- | --- | --- | --- |
| [`type_string`](reference/rule_content_type_string.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: string`](#field-types) | The supplied value is text. |
| [`type_email`](reference/rule_content_type_email.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: email`](#field-types) | The supplied value is an email address. |
| [`type_integer`](reference/rule_content_type_integer.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: integer`](#field-types) | The supplied value is a finite number with no fractional part. |
| [`type_number`](reference/rule_content_type_number.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: number`](#field-types) | The supplied value is a finite number. |
| [`type_latitude`](reference/rule_content_type_latitude.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: latitude`](#field-types) | The latitude is in signed decimal degrees from −90 to 90. |
| [`type_longitude`](reference/rule_content_type_longitude.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: longitude`](#field-types) | The longitude is in signed decimal degrees from −180 to 180. |
| [`type_boolean`](reference/rule_content_type_boolean.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: boolean`](#field-types) | The supplied value is a boolean. |
| [`type_date`](reference/rule_content_type_date.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: date`](#field-types) | The supplied value is an ISO calendar date or a whole-day R `Date`. |
| [`type_datetime`](reference/rule_content_type_datetime.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`type: datetime`](#field-types) | The supplied value is an ISO UTC timestamp or a finite R `POSIXct` timestamp. |
| [`primary_key_unique`](reference/rule_content_primary_key_unique.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [`primary_key`](#primary-key) | Each complete, correctly typed primary key occurs only once. |
| [`parent_key`](reference/rule_content_parent_key.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [`parent_key`](#parent-key) | Each complete, correctly typed child key matches a parent primary key. |
| [`unique_key`](reference/rule_content_unique_key.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [`unique_key`](#row-constraints) | Each complete, correctly typed combination of key fields occurs only once. |
| [`at_least_one`](reference/rule_content_at_least_one.html) | <span class="badge text-bg-secondary">Scope: Sheet</span> | [`at_least_one`](#row-constraints) | Each populated row supplies at least one of the listed fields. |
| [`mandatory`](reference/rule_content_mandatory.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`mandatory: true`](#required-values) or a [primary key component](#primary-key) | The field has a value. |
| [`required_field`](reference/rule_content_required_field.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`required_field`](#required-values) | The field has a value whenever the named companion field is filled. |
| [`unique`](reference/rule_content_unique.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`unique: true`](#unique-values) | Supplied values are distinct across rows. |
| [`enum`](reference/rule_content_enum.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`enum`](#allowed-values) | The value belongs to the declared list. |
| [`pattern`](reference/rule_content_pattern.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`pattern`](#allowed-values) | The text matches the declared regular expression. |
| [`reference`](reference/rule_content_reference.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`reference`](#catalogue-binding) | The value matches exactly one record in the configured catalogue lookup. |
| [`minimum`](reference/rule_content_minimum.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`minimum`](#constant-bounds) | The value meets the lower bound. An exclusive bound rejects equality. |
| [`maximum`](reference/rule_content_maximum.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`maximum`](#constant-bounds) | The value meets the upper bound. An exclusive bound rejects equality. |
| [`minimum_field`](reference/rule_content_minimum_field.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`minimum_field`](#companion-bounds) | The named field in the same record supplies the lower bound. |
| [`maximum_field`](reference/rule_content_maximum_field.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`maximum_field`](#companion-bounds) | The named field in the same record supplies the upper bound. |
| [`sequence`](reference/rule_content_sequence.html) | <span class="badge text-bg-secondary">Scope: Field</span> | [`sequence`](#numbering) | Numbering starts at the declared value and advances by one within each group in worksheet order. |

## 2. Model declarations and generated YAML {#model-declarations-and-generated-yaml}

Each example shows the sheets of a workbook model followed by its complete generated `stages` block, in execution order.

### Sheet order and layout {#sheet-layout}

The order under `sheets` gives each sheet its position. Cell D3 sets both minimum dimensions for Cover. Notes has two declared columns.

**Form model**

```yaml
sheets:
  Cover:
    layout: {kind: cells}
    fields:
      title: {location: D3, type: string}
  Notes:
    layout: {kind: table, start_row: 2}
    fields:
      subject: {type: string}
      comment: {type: string}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Cover (4 errors, 0 warnings, 0 info)
    Cover/sheet_present: {}
    Cover/sheet_position: 1
    Cover/sheet_minimum_row_count: 3
    Cover/sheet_minimum_column_count: 4
    # Sheet Notes (3 errors, 0 warnings, 0 info)
    Notes/sheet_present: {}
    Notes/sheet_position: 2
    Notes/sheet_column_count: 2
  content:
    # Sheet Cover (1 error, 0 warnings, 0 info)
    Cover/title/type_string: {}
    # Sheet Notes (2 errors, 0 warnings, 0 info)
    Notes/subject/type_string: {}
    Notes/comment/type_string: {}
```

### Field types {#field-types}

Each declared type generates its own field check.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    fields:
      station: {type: string}
      contact: {type: email}
      count: {type: integer}
      length: {type: number}
      latitude: {type: latitude}
      longitude: {type: longitude}
      active: {type: boolean}
      day: {type: date}
      observed_at: {type: datetime}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 9
  content:
    # Sheet Observations (9 errors, 0 warnings, 0 info)
    Observations/station/type_string: {}
    Observations/contact/type_email: {}
    Observations/count/type_integer: {}
    Observations/length/type_number: {}
    Observations/latitude/type_latitude: {}
    Observations/longitude/type_longitude: {}
    Observations/active/type_boolean: {}
    Observations/day/type_date: {}
    Observations/observed_at/type_datetime: {}
```

### Primary key {#primary-key}

Both components must be present. Their combination identifies one observation.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    primary_key: [station, observation_id]
    fields:
      station: {type: string}
      observation_id: {type: string}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 2
  content:
    # Sheet Observations (5 errors, 0 warnings, 0 info)
    Observations/station/mandatory: {}
    Observations/station/type_string: {}
    Observations/observation_id/mandatory: {}
    Observations/observation_id/type_string: {}
    Observations/primary_key_unique: ["station", "observation_id"]
```

### Parent key {#parent-key}

The child field `observation` must match an ID in the parent sheet.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    primary_key: [id]
    fields:
      id: {type: string}
  Samples:
    layout: {kind: table, start_row: 2}
    parent_key: {sheet: Observations, fields: [observation]}
    fields:
      observation: {type: string}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 1
    # Sheet Samples (3 errors, 0 warnings, 0 info)
    Samples/sheet_present: {}
    Samples/sheet_position: 2
    Samples/sheet_column_count: 1
  content:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/id/mandatory: {}
    Observations/id/type_string: {}
    Observations/primary_key_unique: ["id"]
    # Sheet Samples (2 errors, 0 warnings, 0 info)
    Samples/observation/type_string: {}
    Samples/parent_key: {"value": {"sheet": "Observations", "fields": ["observation"]}}
```

### Unique combinations and row completeness {#row-constraints}

Notes checks the uniqueness of each complete station/category pair. Independently, a populated row with neither a category nor a count produces a warning.

**Form model**

```yaml
sheets:
  Notes:
    layout: {kind: table, start_row: 2}
    unique_key: [station, category]
    at_least_one: {fields: [category, count], severity: warning}
    fields:
      station: {type: string}
      category: {type: string}
      count: {type: integer}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Notes (3 errors, 0 warnings, 0 info)
    Notes/sheet_present: {}
    Notes/sheet_position: 1
    Notes/sheet_column_count: 3
  content:
    # Sheet Notes (4 errors, 1 warning, 0 info)
    Notes/station/type_string: {}
    Notes/category/type_string: {}
    Notes/count/type_integer: {}
    Notes/unique_key: ["station", "category"]
    Notes/at_least_one: {"value": ["category", "count"], "severity": "warning"}
```

### Required values {#required-values}

Every observation needs a station. A unit is required only when the length is filled.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    fields:
      station: {type: string, mandatory: true}
      length: {type: number}
      unit: {type: string, required_field: length}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 3
  content:
    # Sheet Observations (5 errors, 0 warnings, 0 info)
    Observations/station/mandatory: {}
    Observations/station/type_string: {}
    Observations/length/type_number: {}
    Observations/unit/required_field: "length"
    Observations/unit/type_string: {}
```

### Unique field values {#unique-values}

A supplied serial number can occur only once in the table.

**Form model**

```yaml
sheets:
  Equipment:
    layout: {kind: table, start_row: 2}
    fields:
      serial: {type: string, unique: true}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Equipment (3 errors, 0 warnings, 0 info)
    Equipment/sheet_present: {}
    Equipment/sheet_position: 1
    Equipment/sheet_column_count: 1
  content:
    # Sheet Equipment (2 errors, 0 warnings, 0 info)
    Equipment/serial/type_string: {}
    Equipment/serial/unique: {}
```

### Allowed values and text format {#allowed-values}

A unit outside the list or an observation ID outside the declared format
produces a warning.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    fields:
      unit:
        type: string
        enum: {values: [cm, m], severity: warning}
      observation_id:
        type: string
        pattern: {value: '^OBS-[0-9]{3}$', severity: warning}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 2
  content:
    # Sheet Observations (2 errors, 2 warnings, 0 info)
    Observations/unit/type_string: {}
    Observations/unit/enum: {"value": ["cm", "m"], "severity": "warning"}
    Observations/observation_id/type_string: {}
    Observations/observation_id/pattern: {"value": "^OBS-[0-9]{3}$", "severity": "warning"}
```

### Catalogue binding {#catalogue-binding}

The model names the catalogue, table and lookup. The survey catalogue configuration supplies exact, case-sensitive matching for the station code.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    fields:
      station:
        type: string
        reference: {catalogue: code_lists, table: stations, lookup: code}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 1
  content:
    # Sheet Observations (2 errors, 0 warnings, 0 info)
    Observations/station/type_string: {}
    Observations/station/reference: {"value": {"id": "code_lists/stations/code", "matching": "exact"}, "ignore_case": false}
```

### Constant bounds {#constant-bounds}

Both limits include equality. A count below zero produces an error and a
count above 1000 produces a warning.

**Form model**

```yaml
sheets:
  Observations:
    layout: {kind: table, start_row: 2}
    fields:
      count:
        type: integer
        minimum: 0
        maximum: {value: 1000, severity: warning}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Observations (3 errors, 0 warnings, 0 info)
    Observations/sheet_present: {}
    Observations/sheet_position: 1
    Observations/sheet_column_count: 1
  content:
    # Sheet Observations (2 errors, 1 warning, 0 info)
    Observations/count/type_integer: {}
    Observations/count/minimum: 0
    Observations/count/maximum: {"value": 1000, "severity": "warning"}
```

### Bounds from other fields {#companion-bounds}

The measured length must reach the lower limit on the same row. Meeting or
exceeding the upper limit produces a warning.

**Form model**

```yaml
sheets:
  Samples:
    layout: {kind: table, start_row: 2}
    fields:
      lower_limit: {type: number}
      upper_limit: {type: number}
      length:
        type: number
        minimum_field: lower_limit
        maximum_field: {field: upper_limit, exclusive: true, severity: warning}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Samples (3 errors, 0 warnings, 0 info)
    Samples/sheet_present: {}
    Samples/sheet_position: 1
    Samples/sheet_column_count: 3
  content:
    # Sheet Samples (4 errors, 1 warning, 0 info)
    Samples/lower_limit/type_number: {}
    Samples/upper_limit/type_number: {}
    Samples/length/type_number: {}
    Samples/length/minimum_field: "lower_limit"
    Samples/length/maximum_field: {"value": "upper_limit", "exclusive": true, "severity": "warning"}
```

### Consecutive numbering {#numbering}

Sample numbering starts at 1 for each station. A gap in numbering produces a warning.

**Form model**

```yaml
sheets:
  Samples:
    layout: {kind: table, start_row: 2}
    fields:
      station: {type: string}
      sample_no:
        type: integer
        sequence: {start: 1, group_by: [station], severity: warning}
```

**Generated rules**

```yaml
stages:
  structure:
    # Sheet Samples (3 errors, 0 warnings, 0 info)
    Samples/sheet_present: {}
    Samples/sheet_position: 1
    Samples/sheet_column_count: 2
  content:
    # Sheet Samples (2 errors, 1 warning, 0 info)
    Samples/station/type_string: {}
    Samples/sample_no/type_integer: {}
    Samples/sample_no/sequence: {"value": {"start": 1, "group_by": ["station"]}, "severity": "warning"}
```
