# Validation engine

A validation plan binds rule declarations to R functions. This page follows
a rule from loading the plan through reading the workbook and producing a
finding. It also describes where to make changes when adding a constraint to
the form model.

## 1. Load the plan {#when-the-plan-is-loaded}

The loader reads the generated YAML and any business files in the order
supplied. For a named form, `load_named_validation_plan()` selects the generated
file and its optional companion business file. Use
`read_validation_plan_from_rulesets()` to supply the paths explicitly.

1. **Read the files.** Check the headers, stage names, model identity and rules version.
2. **Resolve the targets.** Find each worksheet or field named in a rule ID. The rule ID and its stage determine the R function name.
3. **Bind the callbacks and check settings.** For a built-in rule, use the package’s callback. For a caller-supplied rule, look up its name in `checks`, verify its signature and resolve the fields declared under YAML `inputs`. A settings checker can then verify the rule-specific settings.
4. **Store the prepared rules.** Within a stage, generated rules come first and business rules follow in file order. Reuse this plan across workbooks.

### R function names {#find-the-r-functions-for-a-rule}

| R function | When it runs |
| --- | --- |
| `check_rule_<stage>_<control>()` | At plan load, if available. |
| `rule_<stage>_<control>()` | During workbook validation. |

A caller-supplied validation callback declares `inputs`, `context` and
`settings` as named arguments, without `...`. Its optional settings checker
belongs in the same `checks` list. The loader passes it `entry` (the parsed YAML
entry), `rule` (the rule descriptor, with its target and input field IDs) and
`context` (the model’s `sheets` and `fields`). Signal an error to reject the
settings. The loader adds the rule ID and checker name to the error and ignores
the checker’s return value.

## 2. Read values from a worksheet {#read-worksheet-values}

The engine receives the workbook as a named list of worksheet grids. It runs
the structure rules first. If structure passes, an optional preparation
function can transform the grids before content validation. This step must
preserve sheet names, order and dimensions.

The engine prepares field values when a rule requests them. It uses the
layout declared in the model to find the cells.

| Layout | Where the engine reads a field |
| --- | --- |
| `cells` | Use the field’s fixed Excel address. For example, the survey’s `Metadata.contact_email` reads cell C4. |
| `table` | Use the column assigned to the field by its declaration order. Read from `start_row` to the end of the supplied grid. In the survey, `Observations.count` reads column B starting at row 6. |

Suppose the survey’s count in B6 is empty and B7 contains the integer `-1`.
The engine keeps both row numbers. The presence check reports the missing
count at B6. The type and lower-bound checks use B7, which has a value. Its type
is valid, so only the lower-bound check reports a finding for B7.

The engine caches prepared cells for reuse by other rules in the same
validation. Each validation run has its own cache.

## 3. Call a rule and collect findings {#when-a-workbook-is-validated}

The engine calls each applicable rule with `inputs`, `context` and `settings`.
`inputs` gives the rule its target or the data to check. `context` supplies
workbook-wide data and access to other fields. `settings` carries the options
that the rule uses for the comparison.

The runtime `context` is an ordinary named R list. Treat its contents as read-only when
writing a callback.

### Built-in callbacks {#built-in-callbacks}

| Argument | What the engine passes           |
| -------- | -------------------------------- |
| `inputs` | `target` identifies the worksheet. For a field rule, it also gives the field name, full ID and type, and `cells` contains that field’s values and coordinates. The list includes rule metadata such as its ID and severity. |
| `context` | The model, worksheet grids, catalogue lookups and validation options. Built-in callbacks also receive sheet and field definitions, expected and actual sheet order, and the engine’s cache. |
| `settings` | Named values translated from the rule declaration. Each callback defines the settings it reads. |

Each built-in rule’s R help page lists the parts it uses. [Validation rule reference](validation-rule-reference.html)

### Caller-supplied callbacks {#caller-supplied-callbacks}

| Argument | What the engine passes           |
| -------- | -------------------------------- |
| `inputs` | The prepared fields named under YAML `inputs`, under the names chosen in the YAML. Without an `inputs` mapping, this is an empty list. |
| `context` | The five elements listed below. |
| `settings` | Values from the YAML entry, plus the target `sheet` and, for a field rule, its full model ID in `field`. The engine uses the rule’s severity and description separately. |

The runtime context for a caller-supplied callback contains these elements.

| Element | What it provides                 |
| ------- | -------------------------------- |
| `model` | The form model. |
| `data` | The worksheet grids, as a named list of matrices or data frames. After preparation, these are the prepared grids. |
| `references` | The prepared catalogue lookups supplied for this validation. |
| `config` | The validation options, including `custom` options supplied by the caller. |
| `field_values()` | An accessor for a prepared field. Pass a full model field ID in the form `<sheet_name>.<field_name>`. |

### Prepared field values {#prepared-field-values}

Fields supplied in `inputs` and fields read through `context$field_values()`
have the same shape. They include the sheet, field ID and type, along with the
following values and coordinates.

| Element | Meaning                          |
| ------- | -------------------------------- |
| `original` | The list of cell values read from the grid used for this stage. |
| `rows`, `column` | Physical worksheet coordinates, starting at 1. |
| `present`, `null`, `filled`, `typed` | Logical masks aligned with `rows`. For a comparison, a cell must be filled and of the expected type. |
| `eligible` | Positions of filled, correctly typed cells within `original`. |
| `values` | Comparison values for the eligible positions, in that order. |

To compare two fields from the same table row, intersect their eligible
positions, then use those positions in each field’s `original` list. The guide
shows a complete callback. [Write a rule for two fields](articles/write-business-rule.html)

### Return findings {#what-the-callback-returns}

Return `NULL` when there are no findings. Use
[`create_validation_finding()`](reference/create_validation_finding.html) or
[`create_validation_findings()`](reference/create_validation_findings.html) to
report a message and its location. The engine adds the rule ID, severity and
source to each finding.

When a required input is unavailable, a callback can call
[`signal_validation_incomplete()`](reference/signal_validation_incomplete.html).
The engine records that rule as incomplete. If the callback raises an error,
the engine records a failed rule. The validation result includes the findings
and the execution record. [Execution and results](validation-specification.html#interpret-the-result)

## 4. Add a model constraint {#add-a-model-constraint}

A model constraint is a declaration that the generator must translate into an
executable rule. To add one, follow it through these steps.

1. **Define the declaration in `form.model`.** Add its shape to
   `inst/schema/form-model-1.0.0.yaml` and check semantic requirements such
   as supported field types and valid companion fields.
2. **Generate a rule in `form.validation`.** Have `create_validation_plan()`
   produce the ID, target, settings and severity. Check the YAML emitted by
   `write_validation_rules()`.
3. **Load and run the rule.** Teach the loader to accept the rule and bind
   `rule_<stage>_<control>()`. Add `check_rule_<stage>_<control>()` if the saved
   settings need a rule-specific check. Use the field values and coordinates
   already prepared by the engine to produce findings.
4. **Test the complete path.** Compare the findings and their locations and
   severities from a plan created in R and one read back from generated YAML.
   Check that an invalid model declaration or invalid saved setting fails at
   the appropriate point. Add the rule’s help page and a model-to-YAML example.

The specification describes the shared format used in this process.
[Validation specification](validation-specification.html)
