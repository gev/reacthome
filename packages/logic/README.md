# Reacthome Logic

Reacthome Logic is a small, standalone Haskell logic-programming kernel. The initial goal is to implement the core ideas of Prolog as a library: represent logic programs and queries as Haskell values, then search for substitutions that make a query follow from a program.

The kernel is independent of Glue and of any application domain. Glue integration, textual syntax, parsers, and domain-specific libraries belong in later layers.

## Initial scope

The first implementation is intended to provide:

- terms, variables, predicates, clauses, programs, and goals as Haskell data;
- unification and substitutions;
- rule resolution with backtracking;
- query results that expose the substitutions found by the search.

The initial implementation should use only `base`, with no dependency on `mtl`, `transformers`, `stm`, or other packages.

## Validation example

The kernel will be exercised by representing and solving the Einstein puzzle without a parser or Glue. The puzzle is a client of the logic kernel, not part of its domain model. It should demonstrate that callers can construct a program and query through the library API and inspect the resulting answers.

## Non-goals for the first stage

- Parsing or printing a Prolog syntax.
- Glue bindings or runtime integration.
- A complete implementation of every Prolog feature.
- Constraint, optimization, or temporal solvers beyond what the initial puzzle requires.

The public API and exact operational semantics will be documented as the kernel takes shape.
