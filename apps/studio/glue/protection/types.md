# Breaker models and project requirements

[Studio](../README.md) / [protection](README.md) / `protection.types`

The project describes a required trip curve and number of poles. Each installed breaker adds a required current and a selected model.

When replacing the model, keep the required current unchanged. This makes the comparison detect a departure from the original project requirement.

## Module interface

Imports: [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md).

Exports: `BreakerRequirement`, `TripCurve`, `IncomingSpec`, `OutgoingSpec`, `BreakerPort`, `BreakerModel`, `BreakingCapacity`, `InputCircuitBreaker`, `CircuitBreaker`.

## `TripCurve`

The lowercase symbols denote the B, C and D trip curves. The project selects its required curve explicitly. This enum carries no timing calculation. For example, the lighting policy selects the middle alternative. A model with the same current rating but a different curve fails the combined pole-and-curve check.

```lisp
(type TripCurve 'b 'c 'd)
```

## `BreakerRequirement`

`:poles` specifies the required pole count and `:curve` the required trip curve for a project. The current requirement varies by circuit and is recorded on the installed breaker instead.

```lisp
(type BreakerRequirement (:poles PositiveInteger :curve TripCurve))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:poles` | `PositiveInteger` | Required pole count |
| `:curve` | `TripCurve` | Required trip curve |

## `BreakerPort`

`:kind` identifies the side of the breaker. `:terminal` gives the terminal on that side. The port index and the printed terminal number are separate identifiers; the connection rule compares both.

```lisp
(type (BreakerPortOf side) (:kind side :terminal BreakerTerminal))
(type IncomingSpec (BreakerPortOf Incoming))
(type OutgoingSpec (BreakerPortOf Outgoing))
(type BreakerPort (union IncomingSpec OutgoingSpec))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:kind` | `Incoming` or `Outgoing` | Side of the breaker |
| `:terminal` | `BreakerTerminal` | Local terminal on this side |

## `BreakerModel`

`:name` identifies the catalog entry. `:poles` counts poles, `:rated_current_a` is rated current in amperes and `:curve` is the trip curve. `:incoming` and `:outgoing` carry the two port definitions. Changing a terminal changes the endpoint expected by the wiring rule.

```lisp
(type BreakerModel (:name String :vendor Vendor :article String :supplier String
                    :poles PositiveInteger :rated_current_a PositiveInteger
                    :curve TripCurve :incoming IncomingSpec :outgoing OutgoingSpec))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Model designation |
| `:poles` | `PositiveInteger` | Number of poles |
| `:rated_current_a` | `PositiveInteger` | Nominal current in amperes |
| `:curve` | `TripCurve` | Trip characteristic |
| `:incoming` | `IncomingSpec` | Input port |
| `:outgoing` | `OutgoingSpec` | Output port |

## `BreakingCapacity`

`:model` is the complete model record used for equality in the catalog lookup. `:ka` is the breaking capacity in kiloamperes. A known rating must be positive. Omit the row when the capacity is unknown.

```lisp
(type BreakingCapacity (:model BreakerModel :ka PositiveNumber))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:model` | `BreakerModel` | Exact breaker model |
| `:ka` | `PositiveNumber` | Breaking capacity in kiloamperes |

## `CircuitBreaker`

`:id` identifies one installed breaker. `:model` is the selected model. `:required_current_a` is the current in amperes required by the design. Saving both values allows a mismatch to be reported even if every connection is present.

The checked breaker requires a positive integer design current. `InputCircuitBreaker` preserves the submitted value for comparison with the model rating.

```lisp
(type (BreakerOf current) (:id String :model BreakerModel :required_current_a current))
(type InputCircuitBreaker (BreakerOf Integer))
(type CircuitBreaker (BreakerOf PositiveInteger))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed breaker tag |
| `:model` | `BreakerModel` | Selected product |
| `:required_current_a` | `PositiveInteger` | Project current requirement in amperes |

## Imported by

- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.marking`](../lighting/marking.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`protection.catalog`](catalog.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ protection](README.md)
