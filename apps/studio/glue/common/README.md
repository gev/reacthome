# Shared Studio predicates and types

[common.records](records.md) supplies `each` and `select`. They preserve
row order, duplicate rows and evaluated symbols such as `'PE`.

[common.predicates](predicates.glue) puts the value being tested last.
For example, `(between? 1 12)` accepts one number. The relation passed to
`exactly?` receives the candidate followed by one table row. This lets
a connection count its owning branches even though the two records
have different shapes.

[common.types](types.glue) checks the base type before calling a predicate.
The following types capture the bounds, keys and tables supplied by a caller.

| Type | Condition |
| --- | --- |
| `PositiveInteger`, `PositiveFloat`, `PositiveNumber` | Value of the declared numeric type greater than zero |
| `(Between t low high)` | Number of type `t` within both inclusive bounds |
| `(NonEmpty t)` | One or more elements, each of type `t` |
| `(Exactly t n rows related?)` | Candidate of type `t` related to exactly `n` rows |
| `(OnceBy t rows key)` | Exactly one row with the candidate's key |
| `(ConsistentBy t rows key)` | No different record has the candidate's key |

## Checking an existing allocation

The [channel checker](../automation/rules.md) includes the current
assignment in `channels`. The two fields together identify the contact.

```lisp
(def (channel_key channel)
    (:device channel.module.id :index channel.index))
(type ExclusiveChannel (OnceBy InputRelayChannel channels channel_key))
(require_type ExclusiveChannel channel load.id 'channel_in_use 'channel)
```

`RelayChannel` checks the range separately. `InputRelayChannel` lets the
checker count a submitted assignment even if its number is out of range.
A key absent from the table fails `OnceBy`. To test a proposed assignment
against existing rows, use `(Exactly RelayChannel 0 channels (same_key? channel_key))`.

A [shared breaker](../lighting/marking.md) uses `ConsistentBy` because
several branches may refer to the same device. Identical descriptions
pass. A changed model under the same ID causes a conflict.

[Studio](../README.md) · [Validation results](../validation/README.md)
