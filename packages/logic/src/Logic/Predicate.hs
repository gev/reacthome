{- | Atomic formulas: predicate symbols applied to first-order terms.

Predicates are logically distinct from function symbols, although this
minimal representation uses the same caller-supplied symbol type for both.
-}
module Logic.Predicate
    ( Predicate (..)
    , predicate
    )
where

import Logic.Term (Term)

data Predicate symbol = Predicate symbol [Term symbol]
    deriving stock (Eq, Show)

-- | Build an atomic formula from its predicate symbol and arguments.
predicate :: symbol -> [Term symbol] -> Predicate symbol
predicate = Predicate
