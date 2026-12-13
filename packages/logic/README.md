# Logic

This package compares three search engines against Glue programs that define
the relations themselves:

- einstein-prolog.glue builds a reusable Horn-clause program and asks two
  Prolog-style queries.
- einstein-kanren.glue defines the same finite-domain relations in Glue and
  runs them with the package's small Kanren kernel.
- einstein-typed-kanren.glue contains the same Glue relations and runs them
  with the external typedKanren package.

The Haskell bindings provide the logic values and generic operations:
variables, house-position values, equality, disequality, conjunction,
disjunction, and solving. The Kanren examples define the puzzle's domains,
all-different constraints, left-of relation, adjacency relation, clues, and
queries in Glue. The Haskell code does not contain an Einstein solution.

The two Kanren files intentionally have the same relational body. Their
different results or runtime behavior therefore come from the selected
backend rather than a different encoding of the puzzle.

## Running

From the monorepo root:

    cabal run logic

The executable runs all three Glue examples in sequence. The library itself
does not depend on Glue's parser or on a Prolog syntax parser; Glue is only the
host language used by these integration examples.

## Current scope

The small Kanren kernel supports first-order terms, unification, disequality,
goal conjunction, disjunction, and a depth-first search stream. The
typedKanren example uses a statically typed HousePosition term domain.
Neither Kanren implementation currently includes a general finite-domain
constraint propagator; the example expresses its finite domain and constraints
as ordinary Glue relations.
