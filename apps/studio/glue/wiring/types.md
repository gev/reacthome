# From product family to installed core

[Studio](../README.md) / [wiring](README.md) / `wiring.types`

An installed cable has one ID and multiple physical cores. The pair of conductor ID and index identifies a connection independently of the two ends.

For C1/2, look up cable C1, then its specification and family. The project core plan supplies the role for index 2.

## Module interface

Imports: [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md).

Exports: `Material`, `Installation`, `CableFamily`, `CableSpec`, `CableUse`, `Cable`, `WireSpec`, `InputWire`, `Wire`, `InputCore`, `Core`, `InputConnection`, `Connection`, `CoreColor`, `CoreUse`, `CableReference`.

## `Material`

The two enum values classify the conductor metal. The same cross-sectional area may occur in multiple product families. The family or wire specification retains its material.

```lisp
(type Material 'copper 'aluminium)
```

## `Installation`

Installation describes how a run is placed. The project compares this value together with the complete cable specification against its list of permitted combinations. Concealed and exposed distinguish the two run conditions in the example. Panel is available to describe internal wiring. Only methods listed in a supplied use record can pass the installation check.

```lisp
(type Installation 'concealed 'exposed 'panel)
```

## `CableFamily`

`:name` is the family designation. `:material` is the metal used for its conductors. A family may be referenced by several sizes without repeating its name and material.

```lisp
(type CableFamily (:name String :material Material))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Product family name |
| `:material` | `Material` | Conductor material |

## `CableSpec`

`:family` chooses the product family. `:cores` counts all cores in a cable, including those assigned to N and PE. `:area_mm2` is the area of one core in square millimetres. Two installed runs may reference this same catalog value.

The core count and cross-section must both be positive. Cable, wire and reference rows share the `PositiveFloat` constraint on `:area_mm2`.

```lisp
(type CableSpec (:family CableFamily :cores PositiveInteger :area_mm2 PositiveFloat))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:family` | `CableFamily` | Family record |
| `:cores` | `PositiveInteger` | Number of cores |
| `:area_mm2` | `PositiveFloat` | Area of each core in mm² |

## `CableUse`

`:spec` and `:installation` form a single allowed combination of specification and installation method. The validator must find both on the same row. Looking up the two fields independently would accept combinations absent from the policy.

```lisp
(type CableUse (:spec CableSpec :installation Installation))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:spec` | `CableSpec` | Allowed specification |
| `:installation` | `Installation` | Matching installation method |

## `Cable`

`:id` identifies one physical run. `:spec` supplies its core count, family and cross-section. `:installation` is the actual installation method selected for this run. The ID joins termination rows to a single pair of printed marks.

```lisp
(type Cable (:id String :spec CableSpec :installation Installation))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed cable ID |
| `:spec` | `CableSpec` | Selected cable specification |
| `:installation` | `Installation` | Actual installation method |

## `WireSpec`

`:name` identifies a panel-wire product and `:material` records its metal. The project compares this record with the requested wire specification. The cut wire's size is stored separately.

```lisp
(type BasicWireSpec (:name String :material Material))
(type SingleCore (eq 1))
(type SingleCoreWire (:name String :material Material :cores SingleCore))
(type WireSpec (union BasicWireSpec SingleCoreWire))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Panel wire designation |
| `:material` | `Material` | Wire material |

## `Wire`

`:id` is the jumper ID, `:spec` its wire product and `:area_mm2` its cross-section in square millimetres. Each jumper has one logical conductor, addressed by index one in the connection table.

Use `InputWire` for a submitted jumper. The report checks `Wire` and attaches `invalid_area` to the wire ID if the supplied cross-section is zero or negative. The cross-section must be a positive float. For example, `1.5` passes, while `0.0`, `-1.0` and the integer `1` fail.

```lisp
(type (WireOf area) (:id String :spec WireSpec :area_mm2 area))
(type InputWire (WireOf Float))
(type Wire (WireOf PositiveFloat))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed wire ID |
| `:spec` | `WireSpec` | Selected wire specification |
| `:area_mm2` | `PositiveFloat` | Wire area in mm² |

## `Core`

`:cable` references the installed cable and `:index` identifies a physical core within it, starting at one. Core numbers restart for each cable. The role and color come from the project's core assignment.

`InputCore` preserves a submitted integer for diagnostics. `Core` checks the inclusive bounds against the actual cable. Core 4 fails on a three-core cable and passes on a four-core cable.

```lisp
(type InputCore (:cable Cable :index Integer))
(def (core_in_range? core) (valid? (Between Integer 1 core.cable.spec.cores) core.index))
(type Core (intersection InputCore core_in_range?))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:cable` | `Cable` | Cable instance |
| `:index` | `(Between Integer 1 core.cable.spec.cores)` | One-based core number |

## `Connection`

`:conductor` stores the cable or wire ID. `:index` is the core number, or one for a single wire. Together these identify the row to check. :a and :b are the supplied endpoints. Their order is retained for display and ignored when checking continuity.

The checked row requires a positive index and two checked terminals. Use `InputConnection` for the submitted table. The [ownership check](../lighting/connections.md) resolves the cable by ID and checks its upper bound using `Core`. A jumper owns only index 1.

```lisp
(type (ConnectionOf index terminal) (:conductor String :index index :a terminal :b terminal))
(type InputConnection (ConnectionOf Integer InputTerminal))
(type Connection (ConnectionOf PositiveInteger Terminal))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:conductor` | `String` | Physical conductor ID |
| `:index` | `PositiveInteger` | Core number or one for a wire |
| `:a` | `Terminal` | First terminal |
| `:b` | `Terminal` | Second terminal |

## `CoreColor`

Color vocabulary for the three example cores. A color is catalog metadata. The connection check follows the assigned conductor role and index. The example assigns brown to L, blue to N and the two-color token to PE. These spellings are metadata in the project plan. Swapping them alone leaves the structural endpoint comparison unchanged.

```lisp
(type CoreColor 'brown 'blue 'yellow_green)
```

## `CoreUse`

`:index` selects a core, `:role` assigns its circuit function and `:color` records its color. A project can describe its core plan independently of the physical cable record. Validation builds one expected link per plan row.

```lisp
(type CoreUse (:index PositiveInteger :role Role :color CoreColor))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:index` | `PositiveInteger` | Core number in the plan |
| `:role` | `Role` | Electrical role |
| `:color` | `CoreColor` | Documented core color |

## `CableReference`

`:area_mm2` is area per core in square millimetres. `:open_min_a` and `:open_max_a` delimit the exposed-current range in amperes. `:hidden_min_a` and `:hidden_max_a` give the concealed range in amperes. `:min_kw` and `:max_kw` record approximate power bounds in kilowatts. This reference table is separate from the list of cable combinations accepted by the project.

All seven values must be positive. Each lower bound must be less than or equal to its corresponding upper bound.

```lisp
(type CableReferenceFields (
        :area_mm2 PositiveFloat
        :open_min_a PositiveInteger
        :open_max_a PositiveInteger
        :hidden_min_a PositiveInteger
        :hidden_max_a PositiveInteger
        :min_kw PositiveFloat
        :max_kw PositiveFloat))
(def (ordered_ranges? row)
    (and (<= row.open_min_a row.open_max_a)
        (and (<= row.hidden_min_a row.hidden_max_a)
             (<= row.min_kw row.max_kw))))
(type CableReference (intersection CableReferenceFields ordered_ranges?))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:area_mm2` | `PositiveFloat` | Conductor area in mm² |
| `:open_min_a` | `PositiveInteger` | Open installation lower current bound in A |
| `:open_max_a` | `PositiveInteger` | Open installation upper current bound in A |
| `:hidden_min_a` | `PositiveInteger` | Concealed installation lower current bound in A |
| `:hidden_max_a` | `PositiveInteger` | Concealed installation upper current bound in A |
| `:min_kw` | `PositiveFloat` | Lower power reference in kW |
| `:max_kw` | `PositiveFloat` | Upper power reference in kW |

## Imported by

- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.connections`](../lighting/connections.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)
- [`wiring.catalog`](catalog.md)
- [`wiring.connections`](connections.md)
- [`wiring.rules`](rules.md)

---

[↑ wiring](README.md)
