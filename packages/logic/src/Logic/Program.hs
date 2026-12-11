{- | An ordered collection of clauses.

Clause order preserves declarative meaning, but affects operational search
order and whether depth-first search reaches an answer.
-}
module Logic.Program
    ( Program (..)
    , program
    )
where

import Logic.Clause (Clause)

newtype Program symbol = Program
    { programClauses :: [Clause symbol]
    }
    deriving stock (Eq, Show)

-- | Build a program from clauses in search order.
program :: [Clause symbol] -> Program symbol
program = Program
