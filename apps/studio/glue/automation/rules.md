# Relay channel validation

[Studio](../README.md) / [automation](README.md) / `automation.rules`

Channel selection depends on the entire allocation list. Load compatibility depends on the switched voltage and the kind of current.

On a twelve-channel unit, channels 1 and 2 can serve distinct loads. Assigning both to 1 produces two occupancy findings. A single assignment to 13 fails the range check even when its connection rows agree.

## Module interface

Imports: [`automation.types`](types.md), [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md), [`validation.rules`](../validation/rules.md).

Exports: `check_channel`.

## `check_channel`

The channels argument includes the current assignment. Compare module ID and channel index together to find conflicting allocations. Then compare the load supply with the voltage limits and switching flags on the selected relay. Return ordered findings for the load. The channel number, ownership, voltage and current kind are independent checks, so a single load can produce several findings.

Check the range with `RelayChannel`. Count assignments with `InputRelayChannel` so that a single out-of-range choice does not produce a spurious occupancy error.

```lisp
(def (channel_key channel)
    (:device channel.module.id :index channel.index))
(def (switches? model kind)
    (match kind (AC model.switches_ac) (DC model.switches_dc)))
(def (check_channel channels channel load)
    (def model channel.module.model)
    (type ExclusiveChannel (OnceBy InputRelayChannel channels channel_key))
    (type ContactVoltage (Between Integer model.min_voltage_v model.max_voltage_v))
    (type SwitchedKind (intersection CurrentKind (switches? model)))

    (flatten (#
        (require_type RelayChannel channel load.id 'unknown_channel 'channel)
        (require_type ExclusiveChannel channel load.id 'channel_in_use 'channel)
        (require_type ContactVoltage load.supply.voltage_v
            load.id 'relay_voltage_mismatch 'voltage_v)
        (require_type SwitchedKind load.supply.kind
            load.id 'relay_current_kind_mismatch 'kind))))
```

## Imported by

- [`lighting.rules`](../lighting/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ automation](README.md)
