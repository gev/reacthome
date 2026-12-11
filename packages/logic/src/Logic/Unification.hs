{- | First-order unification over finite terms.

Unification finds a substitution that makes two terms identical, if one
exists. This implementation uses the occurs check, so a variable cannot be
bound to a structure containing itself; the term model is finite trees, not
rational trees.
-}
module Logic.Unification (unify) where

import Logic.Substitution (Substitution)
import Logic.Term (Term (..), Variable)

-- | Find an extension of the current substitution that unifies two terms.
unify :: Eq symbol => Substitution symbol -> Term symbol -> Term symbol -> Maybe (Substitution symbol)
unify substitution left right =
    case (walk substitution left, walk substitution right) of
        (Var leftVariable, Var rightVariable)
            | leftVariable == rightVariable -> Just substitution
            | otherwise -> Just ((leftVariable, Var rightVariable) : substitution)
        (Var variable, term) -> bind variable term
        (term, Var variable) -> bind variable term
        (Atom leftAtom, Atom rightAtom)
            | leftAtom == rightAtom -> Just substitution
            | otherwise -> Nothing
        (Struct leftName leftArgs, Struct rightName rightArgs)
            | leftName == rightName && length leftArgs == length rightArgs ->
                unifyPairs substitution (zip leftArgs rightArgs)
            | otherwise -> Nothing
        _ -> Nothing
  where
    bind variable term
        | occursIn substitution variable term = Nothing
        | otherwise = Just ((variable, term) : substitution)

unifyPairs :: Eq symbol => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right

walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        Var variable ->
            case lookup variable substitution of
                Nothing -> term
                Just replacement -> walk substitution replacement
        _ -> term

occursIn :: Substitution symbol -> Variable -> Term symbol -> Bool
occursIn substitution variable term =
    case walk substitution term of
        Var other -> variable == other
        Atom _ -> False
        Struct _ arguments -> any (occursIn substitution variable) arguments
