# Logic

This package compares three search engines using Glue programs that define
the relations themselves:

- einstein-prolog.glue builds a reusable Horn-clause program and asks two
  Prolog-style queries.
- einstein-kanren.glue defines the finite-domain relations in Glue. The same
  source is run once with the package's small Kanren kernel and once with the
  external typedKanren package.

The Haskell bindings provide only generic logic values and operations:
variables, atoms, equality, disequality, conjunction, disjunction, and solving.
The Kanren examples define the puzzle's domains,
all-different constraints, left-of relation, adjacency relation, clues, and
queries in Glue. The Haskell code does not contain an Einstein solution.

Both Kanren backends receive the same relational program, so their results can
be compared without differences in how the puzzle was encoded.

The first Kanren query projects the solved values as five house rows, ordered
from left to right. Each row has the fields color, nationality, drink,
cigarette, and pet. Glue relations such as color_at and house_at perform the
conversion from the category-to-position solution into those rows. The
second query returns exactly the two requested nationalities: the water
drinker and the zebra owner.

## Running

From the monorepo root:

    cabal run logic

The executable runs the Prolog Glue program and then runs the shared Kanren
Glue program with each of its two backends. The library itself
does not depend on Glue's parser or on a Prolog syntax parser; Glue is only the
host language used by these integration examples.

## Current scope

The small Kanren kernel supports first-order terms, unification, disequality,
goal conjunction, disjunction, and a depth-first search stream. The
typedKanren bridge uses a single generic, statically typed atom carrier.
No Einstein-specific value types are defined in Haskell.
Neither Kanren implementation currently includes a general finite-domain
constraint propagator; the example expresses its finite domain and constraints
as ordinary Glue relations.
