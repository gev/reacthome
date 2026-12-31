# Lighting groups and branches

[Studio](../README.md) / [lighting](README.md) / `lighting.types`

One independently switched group is a single load, even if it contains several fixtures. A branch describes its equipment and the buses that should serve it.

The two-group example reuses the same relay unit, breaker and buses. Each load owns a separate channel, cable and jumper.

## Module interface

Imports: [`automation.types`](../automation/types.md), [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md), [`protection.types`](../protection/types.md), [`wiring.types`](../wiring/types.md).

Exports: `InputLightingGroup`, `LightingGroup`, `InputBranch`, `Branch`.

## `LightingGroup`

`:id` is the project tag for a single aggregate load. `:supply` describes the expected current kind and voltage. `:rated_power_w` is the total rated power in watts for the entire group. One chandelier and several spots can use exactly this representation. The report never multiplies this value by a fixture count.

`InputLightingGroup` keeps the supplied voltage and power for separate findings. A checked group needs a `Supply` and a positive floating-point power.

```lisp
(type (PlainLoad supply power) (:id String :supply supply :rated_power_w power))
(type (DrawingLoad supply power)
    (:id String :supply supply :rated_power_w power :drawing_current_a PositiveNumber))
(type (GroupOf supply power) (union (PlainLoad supply power) (DrawingLoad supply power)))
(type InputLightingGroup (GroupOf InputSupply Float))
(type LightingGroup (GroupOf Supply PositiveFloat))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Lighting group tag |
| `:supply` | `Supply` | Supply at the load |
| `:rated_power_w` | `PositiveFloat` | Total group power in watts |

## `Branch`

`:load` is the aggregate load. `:channel` selects one relay channel and `:breaker` identifies its protection. `:cable` is the multicore run and `:jumper` the panel wire. `:neutral` and `:earth` identify the return and protective buses. This record describes the intended arrangement. Actual terminal pairs are supplied separately so the validator can detect omissions and swaps.

An `InputBranch` keeps the submitted values so the report can collect independent findings. A checked `Branch` requires a valid load and channel, positive design current and jumper cross-section, and the correct roles for the neutral and earth buses. Allocation and wiring still depend on project-wide tables.

```lisp
(type (BranchOf load channel breaker jumper neutral earth) (
        :load load
        :channel channel
        :breaker breaker
        :cable Cable
        :jumper jumper
        :neutral neutral
        :earth earth))
(type InputBranch
    (BranchOf InputLightingGroup InputRelayChannel InputCircuitBreaker InputWire Bus Bus))
(type Branch (BranchOf LightingGroup RelayChannel CircuitBreaker Wire NeutralBus EarthBus))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:load` | `LightingGroup` | Aggregate load |
| `:channel` | `RelayChannel` | Allocated relay contact |
| `:breaker` | `CircuitBreaker` | Installed protection |
| `:cable` | `Cable` | Cable to the load |
| `:jumper` | `Wire` | Panel wire |
| `:neutral` | `NeutralBus` | Neutral bus |
| `:earth` | `EarthBus` | Protective bus |

## Imported by

- [`lighting.marking`](marking.md)
- [`lighting.project`](project.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
