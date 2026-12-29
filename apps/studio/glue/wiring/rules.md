# Wire and cable acceptance

[Studio](../README.md) / [wiring](README.md) / `wiring.rules`

These rules compare an installed run with the policy supplied by the caller. The shared catalog supports different core plans and installation methods.

If you change only the installation method of an approved three-core cable, the core count still matches but the permitted combination may disappear.

## Module interface

Imports: [`common.predicates`](../common/predicates.glue), [`validation.rules`](../validation/rules.md), [`wiring.types`](types.md).

Exports: `check_wire`, `check_cable`.

## `check_wire`

Compare the complete wire specification, including its material, with the requested product. A mismatch is attributed to the actual wire ID. Independently, `Wire` requires a positive cross-section. The report can contain both `unsupported_wire` and `invalid_area` for the same jumper.

```lisp
(def (check_wire wire spec)
    (type RequiredWire (eq spec))
    (flatten (#
        (require_type RequiredWire wire.spec wire.id 'unsupported_wire 'spec)
        (require_type Wire wire wire.id 'invalid_area 'area_mm2))))
```

## `check_cable`

The cores argument is the number of roles in the selected core plan. The uses list provides acceptable product and installation pairs. Report the core count first and the missing combination second. A single cable can fail both checks.

```lisp
(def (check_cable cable cores uses)
    (type CoreCount cores)
    (type AllowedUse (intersection CableUse (member? uses)))
    (def use (:spec cable.spec :installation cable.installation))
    (flatten (#
        (require_type CoreCount cable.spec.cores cable.id 'wrong_core_count 'cores)
        (require_type AllowedUse use cable.id 'unsupported_cable 'installation))))
```

## Imported by

- [`lighting.rules`](../lighting/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ wiring](README.md)
