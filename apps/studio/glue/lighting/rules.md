# Project validation and reporting

[Studio](../README.md) / [lighting](README.md) / `lighting.rules`

The project first collects channel assignments, then checks each branch and looks for unowned conductors. The report adds labels and model-specific catalog findings.

Sharing a single breaker can produce one catalog gap for two branches. Reusing the same channel produces a finding for each owner and withholds labels for the entire project.

## Module interface

Imports: [`automation.rules`](../automation/rules.md), [`common.predicates`](../common/predicates.glue), [`common.records`](../common/records.md), [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md), [`marking.rules`](../marking/rules.md), [`marking.types`](../marking/types.md), [`protection.rules`](../protection/rules.md), [`validation.rules`](../validation/rules.md), [`wiring.rules`](../wiring/rules.md), [`lighting.catalog`](catalog.md), [`lighting.connections`](connections.md), [`lighting.marking`](marking.md).

Exports: `validate`, `report`.

Private definitions: `ProjectSupply`, `check_branch`.

## `check_branch`

Check one branch with the complete channel allocation and link table. Relay and protection rules receive the selected equipment. Supply, jumper product, required core count and permitted installations come from lighting policy. The checks run in a stable order and return all findings, including connection errors after an equipment error.

```lisp
(type ProjectSupply (intersection Supply (eq mains)))
(def (check_branch channels links path)
    (def load path.load)
    (flatten
        (#
            (check_channel channels path.channel load)
            (check_breaker path.breaker breaker_requirement)
            (require_type ProjectSupply load.supply load.id 'supply_mismatch 'supply)
            (check_wire path.jumper jumper_spec)
            (require_type PositiveFloat load.rated_power_w load.id 'invalid_power 'rated_power_w)
            (check_cable path.cable (length lighting_cores) cable_uses)
            (check_connections links path))))
```

## `validate`

Validate the topology across the project. Reject an empty branch list explicitly. Otherwise compare device identities, then validate each branch and finally look for unexpected or shared conductors. This last pass catches submitted rows that no expected connection would ever request.

```lisp
(def (validate branches links)
    (def channels (each (lambda (item) item.channel) branches))
    (if (valid? (NonEmpty Any) branches)
        (flatten (#
            (each (id_checker branches) branches)
            (each (check_branch channels links) branches)
            (each (known_link branches) links)))
        (require false "project" 'empty_project 'branches)))
```

## `report`

Assemble the CLI report. Generate candidate sleeve labels and apply the project, numbering and uniqueness checks. Return the original connection rows for display. Any violation suppresses generated labels. Missing catalog fields are collected independently, so a missing capacity can coexist with printable labels. Findings remain in branch order.

```lisp
(def (report branches links policy)
    (def marks (labels branches policy))
    (def (breaker_id path) path.breaker.id)
    (def (first_use i)
        (def path (head (drop i branches)))
        (if (exactly? 0 (take i branches) (same_key? breaker_id) path)
            (missing_data path.breaker)
            (range 0)))
    (def issues
        (flatten
            (#
                (validate branches links)
                (require_type ValidMarking policy "project" 'invalid_number 'first)
                (check_labels marks))))
    (
        :violations issues
        :connections links
        :labels (if (eq (length issues) 0) marks (range 0))
        :missing (flatten (map first_use (range (length branches))))))
```

## Imported by

- [`main`](../main.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
