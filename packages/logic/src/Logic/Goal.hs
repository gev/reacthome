{- | Goals are formulas that must be established during a derivation.

A query is a conjunction of goals. A call asks for a proof of an atomic
formula; unification is the built-in equality relation over terms.
-}
module Logic.Goal
    ( Goal (..)
    , call
    , equal
    )
where

import Logic.Predicate (Predicate (..))
import Logic.Term (Term)

data Goal symbol
    = Call (Predicate symbol)
    | Unify (Term symbol) (Term symbol)
    deriving stock (Eq, Show)

-- | Build a call to a relation.
call :: symbol -> [Term symbol] -> Goal symbol
call name = Call . Predicate name

-- | Build an equality goal, interpreted by first-order unification.
equal :: Term symbol -> Term symbol -> Goal symbol
equal = Unify
