{- | Definite Horn clauses.

A clause @head :- body1, ..., bodyN@ states that its head follows whenever
every body goal holds. Variables are implicitly universally quantified over
the entire clause. An empty body denotes a fact.
-}
module Logic.Clause
    ( Clause (..)
    , fact
    , rule
    )
where

import Logic.Goal (Goal)
import Logic.Predicate (Predicate)

data Clause symbol = Clause
    { clauseHead :: Predicate symbol
    , clauseBody :: [Goal symbol]
    }
    deriving stock (Eq, Show)

-- | A Horn clause without premises.
fact :: Predicate symbol -> Clause symbol
fact headPredicate = Clause headPredicate []

-- | A Horn clause with a head and body goals.
rule :: Predicate symbol -> [Goal symbol] -> Clause symbol
rule = Clause
