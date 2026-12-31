# Relay models, modules and channels

[Studio](../README.md) / [automation](README.md) / `automation.types`

The model defines a product. A module places that product in the project. A channel points to one contact pair of the installed module.

For A1.1 the first component is the module ID and the final digit selects the first channel. A second unit of the same model can also use its own first channel.

## Module interface

Imports: [`common.types`](../common/types.glue), [`electrical.types`](../electrical/types.md).

Exports: `RelayModel`, `RelayModule`, `InputRelayChannel`, `RelayChannel`.

## `RelayModel`

`:name` is the catalog designation and `:channels` the upper bound for one-based channel numbers. `:power` and `:control` describe the auxiliary interfaces. `:contact` is the pair of switched terminals repeated on each channel. `:power_supply` belongs to the module electronics. `:switches_ac` and `:switches_dc` select the supported load current kinds. `:min_voltage_v` and `:max_voltage_v` bound the contact voltage in volts, inclusively. `:max_current_a` records the contact rating in amperes. Validation currently compares voltage and current kind only.

The channel count, both voltages and the contact current must be positive. Equal bounds allow one voltage. A reversed range fails when constructing the model.

```lisp
(type RelayModelFields (
        :name String
        :vendor Vendor
        :article String
        :supplier String
        :channels PositiveInteger
        :power PowerSpec
        :control ControlSpec
        :contact ContactSpec
        :power_supply Supply
        :switches_ac Bool
        :switches_dc Bool
        :min_voltage_v PositiveInteger
        :max_voltage_v PositiveInteger
        :max_current_a PositiveNumber))
(def (ordered_voltage? model) (<= model.min_voltage_v model.max_voltage_v))
(type RelayModel (intersection RelayModelFields ordered_voltage?))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Product name |
| `:channels` | `PositiveInteger` | Number of one-based channels |
| `:power` | `PowerSpec` | Auxiliary power terminals |
| `:control` | `ControlSpec` | Communications pair |
| `:contact` | `ContactSpec` | Per-channel contact template |
| `:power_supply` | `Supply` | Supply for the electronics |
| `:switches_ac` | `Bool` | AC switching capability |
| `:switches_dc` | `Bool` | DC switching capability |
| `:min_voltage_v` | `PositiveInteger` | Lower switching limit in volts |
| `:max_voltage_v` | `PositiveInteger` | Upper switching limit in volts |
| `:max_current_a` | `PositiveNumber` | Contact current rating in amperes |

## `RelayModule`

`:id` is the project tag shared by all references to this installed unit. `:model` supplies its capabilities. Two units of the same model can both use channel one because their IDs differ. Reusing an ID with different model data gives an identity conflict.

```lisp
(type RelayModule (:id String :model RelayModel))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed unit ID |
| `:model` | `RelayModel` | Catalog entry |

## `RelayChannel`

`:module` refers to the installed device and `:index` selects a channel, counting from one. The pair is the allocation key. `InputRelayChannel` preserves an out-of-range number for the report. `RelayChannel` checks the index against the channel count of that module.

```lisp
(type InputRelayChannel (:module RelayModule :index Integer))
(def (channel_in_range? channel)
    (valid? (Between Integer 1 channel.module.model.channels) channel.index))
(type RelayChannel (intersection InputRelayChannel channel_in_range?))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:module` | `RelayModule` | Installed module |
| `:index` | `(Between Integer 1 channel.module.model.channels)` | One-based channel number |

## Imported by

- [`automation.catalog`](catalog.md)
- [`automation.rules`](rules.md)
- [`lighting.marking`](../lighting/marking.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ automation](README.md)
