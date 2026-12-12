# Logic

Logic is a small Haskell logic-programming kernel. It represents logic programs and queries as values, then searches for substitutions that make a query follow from a program. An optional Glue binding layer lets scripts construct and reuse those values.

The kernel is independent of Glue and of any application domain. An optional Glue binding layer lives under `Logic.Glue.Lib`: it exposes typed constructors for terms, predicates, goals, clauses, and programs, plus the generic resolver. Logic values stay opaque inside Glue; scripts can still compose and reuse clauses and queries.

The Glue binding `_` is an `Evaluable`: each lookup creates a fresh logic variable. In `app/Main.hs`, `logic` precedes `builtin` in `envFromModules` so this binding takes precedence over Glue's built-in `_`.

`struct` takes a functor name and returns a callable constructor for any positive arity. The example defines one `(def house (struct 'house))` and uses it for partial and complete house rows.

`symbols` builds a logic list from either separate term arguments or one Glue list: `(symbols red green blue)` and `(symbols (# red green blue))` produce the same term.

## Current scope

The first implementation is intended to provide:

- terms, variables, predicates, clauses, programs, and goals as Haskell data;
- unification and substitutions;
- rule resolution with backtracking;
- query results that expose the substitutions found by the search.

The inference kernel itself uses the standard data types and pure functions. The Glue bridge depends on the monorepo's `glue` package and the containers used by Glue's IR.

## Validation example

The executable reads `einstein.glue`, which describes reusable list relations, puzzle rules, and two queries in Glue. The puzzle is a client of the logic kernel, not part of its domain model.

## Non-goals for the first stage

- A parser or printer for Prolog syntax.
- A complete implementation of every Prolog feature.
- Constraint, optimization, or temporal solvers beyond what the initial puzzle requires.

The public API and exact operational semantics will be documented as the kernel takes shape.
