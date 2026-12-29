# Electrical vocabulary

[electrical.types](types.md) defines the records shared by device catalogs
and connection rows. A complete address identifies a device, a port and a
terminal within that port.

| Level | Meaning | Example |
| --- | --- | --- |
| Device | Installed object | Module A1 |
| Port | Device, function and index | First contact pair of A1 |
| Terminal | Port and local name | Input of the first pair |

Port indices depend on the kind of port. The lighting example uses nominal
voltage for the supply port, channel number for a relay and tap index for a
bus. The two sides of one relay contact share the same port but have different
terminal names.

## Input and checked values

A zero index can be recorded in `InputPort`. It fails the checked `Port` type.
This keeps a submitted channel 0 visible for `unknown_channel`. A contact
named `tap` likewise fits `InputTerminal` but fails `Terminal`. See the
[type families](types.md) for all seven interfaces.

## Supply and roles

A supply records current kind and voltage in volts. A relay has separate
data for its electronics and its switching capabilities. The roles L, N and
PE determine the expected destinations. The neutral and protective buses
have distinct roles, so the rules can detect a misdeclared bus even when
the observed tap address matches the branch.

[Building terminal addresses](../wiring/connections.md) · [Relay example](../automation/catalog.md)

---

[↑ Studio](../README.md)
