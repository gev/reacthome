# Electrical type families

[Studio](../README.md) / [electrical](README.md) / `electrical.types`

Use an input type when a submitted value must survive until the diagnostic pass.
Use a checked type for catalog data and for contacts that Studio generates.
All variants keep the same record fields. The tag is part of the value.

| Input | Checked type | Additional constraint |
| --- | --- | --- |
| `InputSupply` | `Supply` | Positive integer voltage for AC and DC |
| `InputPort` | `Port` | Positive integer address |
| `InputTerminal` | `Terminal` | Checked port and a name from its interface |
| `Bus` | `NeutralBus` or `EarthBus` | Role matches the branch slot |

Imports: [`common.types`](../common/types.glue).

## `Supply`

`SupplyOf` takes types for the current kind and voltage. The project
constructs its mains as `ACSupply`. The relay catalog uses `DCSupply` for
the electronics. Both satisfy `Supply`. Matching 220 V AC is a separate
[project rule](../lighting/rules.md).

```lisp
(type AC 'ac)
(type DC 'dc)
(type CurrentKind (union AC DC))
(type (SupplyOf kind voltage) (:kind kind :voltage_v voltage))
(type InputSupply (SupplyOf CurrentKind Integer))
(type ACSupply (SupplyOf AC PositiveInteger))
(type DCSupply (SupplyOf DC PositiveInteger))
(type Supply (union ACSupply DCSupply))
```

## `Bus`

The branch accepts any bus role on input. The [connection rules](../lighting/connections.md)
check the neutral and earth buses independently, preserving both `wrong_bus` findings
when the roles are swapped.

```lisp
(type Phase 'L)
(type Neutral 'N)
(type Earth 'PE)
(type Role (union Phase (union Neutral Earth)))
(type (BusOf role) (:id String :role role :vendor Vendor))
(type Bus (BusOf Role))
(type NeutralBus (BusOf Neutral))
(type EarthBus (BusOf Earth))
```

## `PortKind`

The seven port kinds form five groups. A breaker has incoming and outgoing
sides. Power and RS-485 are auxiliary interfaces.

```lisp
(type SupplyKind 'supply)
(type Contact 'contact)
(type Distribution 'distribution)
(type Incoming 'incoming)
(type Outgoing 'outgoing)
(type Power 'power)
(type RS485 'rs485)
(type BreakerSide (union Incoming Outgoing))
(type AuxiliaryKind (union Power RS485))
(type PortKind
    (union (union SupplyKind Contact) (union Distribution (union BreakerSide AuxiliaryKind))))
```

## `Port`

`PortOf` takes the kind and index types. Every record also carries the
device ID. A supply index denotes voltage, a contact index selects a
channel, and a distribution index selects a tap. Positive channel 13
is a valid contact address in isolation. [Relay validation](../automation/rules.md)
checks whether the selected module actually has that channel.

```lisp
(type (PortOf kind index) (:device String :kind kind :index index))
(type InputPort (PortOf PortKind Integer))
(type SupplyPort (PortOf SupplyKind PositiveInteger))
(type ContactPort (PortOf Contact PositiveInteger))
(type DistributionPort (PortOf Distribution PositiveInteger))
(type ProtectionPort (PortOf BreakerSide PositiveInteger))
(type AuxiliaryPort (PortOf AuxiliaryKind PositiveInteger))
(type Port
    (union (union SupplyPort ContactPort)
           (union DistributionPort (union ProtectionPort AuxiliaryPort))))
```

## `TerminalName`

All these names can appear in the submitted connection table. A supply
uses the conductor roles L, N and PE as terminal names.

```lisp
(type ContactName 'input 'output)
(type Tap 'tap)
(type BreakerTerminal 'terminal_1 'terminal_2)
(type PowerName 'plus_24v 'GND)
(type ControlName 'A 'B)
(type TerminalName
    (union (union Role ContactName)
           (union (union Tap BreakerTerminal) (union PowerName ControlName))))
```

## `Terminal`

[pin](../wiring/connections.md) preserves channel 0 and misplaced names
such as a tap on a relay contact. The validator can then report
`unknown_channel` or `wrong_endpoints` against the original object.
[Internal relay edges](../lighting/queries.md) use checked terminals.

```lisp
(type (TerminalAt port name) (:port port :name name))
(type InputTerminal (TerminalAt InputPort TerminalName))
(def (name_fits? terminal)
    (match terminal.port.kind
        (SupplyKind (valid? Role terminal.name))
        (Contact (valid? ContactName terminal.name))
        (Distribution (valid? Tap terminal.name))
        (BreakerSide (valid? BreakerTerminal terminal.name))
        (Power (valid? PowerName terminal.name))
        (RS485 (valid? ControlName terminal.name))))
(type Terminal (intersection (TerminalAt Port TerminalName) name_fits?))
```

## `PortSpec`

The relay catalog pairs two distinct names of the same interface.
The three slots in [RelayModel](../automation/types.md) require their own
specializations, so an RS-485 pair cannot serve as a switched contact.

```lisp
(def (distinct_ends? pair) (ne pair.first pair.second))
(type (PortSpecOf kind name)
    (:kind kind :first name :second name))
(type PowerSpec (intersection (PortSpecOf Power PowerName) distinct_ends?))
(type ControlSpec (intersection (PortSpecOf RS485 ControlName) distinct_ends?))
(type ContactSpec (intersection (PortSpecOf Contact ContactName) distinct_ends?))
(type PortSpec (union PowerSpec (union ControlSpec ContactSpec)))
```

## Imported by

- [`automation.catalog`](../automation/catalog.md)
- [`automation.rules`](../automation/rules.md)
- [`automation.types`](../automation/types.md)
- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.connections`](../lighting/connections.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.queries`](../lighting/queries.md)
- [`lighting.rules`](../lighting/rules.md)
- [`lighting.types`](../lighting/types.md)
- [`protection.types`](../protection/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)
- [`wiring.connections`](../wiring/connections.md)
- [`wiring.types`](../wiring/types.md)

---

[↑ electrical](README.md)
