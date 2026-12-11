{- | Finite substitutions from logical variables to terms.

Bindings are accumulated as resolution proceeds. They need not be fully
expanded when stored; applying a substitution follows binding chains and
recurses into compound terms.
-}
module Logic.Substitution
    ( Substitution
    , applySubstitution
    , reify
    )
where

import Logic.Term (Term (..), Variable)

type Substitution symbol = [(Variable, Term symbol)]

-- | Recursively instantiate a term under a substitution.
applySubstitution :: Substitution symbol -> Term symbol -> Term symbol
applySubstitution substitution term =
    case walk substitution term of
        Struct name arguments -> Struct name (map (applySubstitution substitution) arguments)
        resolved -> resolved

-- | Instantiate a query term to reveal its value in one answer.
reify :: Term symbol -> Substitution symbol -> Term symbol
reify = flip applySubstitution

walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        Var variable ->
            case lookup variable substitution of
                Nothing -> term
                Just replacement -> walk substitution replacement
        _ -> term
