{- | Public facade for the logic kernel.

The implementation is split by logical concept and operation. Importing
'Logic' re-exports the complete public vocabulary; callers may instead import
the narrower 'Logic.Term', 'Logic.Program', or solver modules directly.
-}
module Logic
    ( module Logic.Term
    , module Logic.Predicate
    , module Logic.Goal
    , module Logic.Clause
    , module Logic.Program
    , module Logic.Substitution
    , module Logic.Unification
    , module Logic.Solver
    )
where

import Logic.Clause
import Logic.Goal
import Logic.Predicate
import Logic.Program
import Logic.Solver
import Logic.Substitution
import Logic.Term
import Logic.Unification
