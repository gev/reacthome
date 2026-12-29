# Device identities and label generation

[Studio](../README.md) / [lighting](README.md) / `lighting.marking`

Devices may be shared across branches when their definitions agree. Every physical cable and jumper needs its own pair of sleeve texts.

In endpoint mode, both runs include the same relay channel address. In sequential mode each branch consumes two consecutive numbers. Reordering the inputs changes which runs receive the first pair.

## Module interface

Imports: [`automation.types`](../automation/types.md), [`common.records`](../common/records.md), [`common.types`](../common/types.glue), [`lighting.types`](types.md), [`marking.rules`](../marking/rules.md), [`protection.types`](../protection/types.md), [`validation.rules`](../validation/rules.md).

Exports: `check_ids`, `id_checker`, `labels`.

## `check_ids`

Validate the current branch against the full project. Prefixes distinguish loads, automation modules and breakers. A lighting group must occur exactly once. Repeating a relay or breaker is legal when the complete installed record agrees. A conflict is attached to the reused ID, so both versions can be located.

```lisp
(type LightingId (DeviceId "L"))
(type ModuleId (DeviceId "A"))
(type BreakerId (DeviceId "QF"))
(def (device_id device) device.id)
(def (id_checker branches)
    (def loads (each (lambda (b) b.load) branches))
    (def modules (each (lambda (b) b.channel.module) branches))
    (def breakers (each (lambda (b) b.breaker) branches))
    (type UniqueLoad (OnceBy InputLightingGroup loads device_id))
    (type SharedModule (ConsistentBy RelayModule modules device_id))
    (type SharedBreaker (ConsistentBy InputCircuitBreaker breakers device_id))

    (lambda (path)
        (def load path.load)
        (def unit path.channel.module)
        (def breaker path.breaker)
        (flatten (#
            (require_type LightingId load.id load.id 'invalid_id 'lighting)
            (require_type ModuleId unit.id unit.id 'invalid_id 'automation)
            (require_type BreakerId breaker.id breaker.id 'invalid_id 'breaker)
            (require_type UniqueLoad load load.id 'duplicate_id 'lighting)
            (require_type SharedModule unit unit.id 'conflicting_id 'automation)
            (require_type SharedBreaker breaker breaker.id 'conflicting_id 'breaker)))))
(def (check_ids branches path)
    (def check (id_checker branches))
    (check path))
```

## `labels`

For each branch, emit two labels in physical run order: cable first, jumper second. Endpoint mode shares the relay-channel address between those two texts. Sequential mode reserves two adjacent numbers for each branch. The result is a flat list of candidates; the report checks the entire list before releasing it.

```lisp
(def (labels branches policy)
    (def (pair i)
        (def path (head (drop i branches)))
        (def port (concat path.channel.module.id (concat "." (decimal path.channel.index))))
        (def number (+ policy.first (* i 2)))
        (def sequential_mode (eq policy.mode 'sequential))
        (#
            (label path.cable.id (if sequential_mode (decimal number)
                (concat path.load.id (concat "-" port))))
            (label path.jumper.id (if sequential_mode (decimal (+ number 1))
                (concat port (concat "-" path.breaker.id))))))
    (flatten (map pair (range (length branches)))))
```

## Imported by

- [`lighting.rules`](rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
