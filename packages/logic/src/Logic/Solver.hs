{- | SLD resolution for definite Horn programs.

The resolver selects goals left to right, tries clauses in program order,
and searches depth first with backtracking. The resulting answer stream is
lazy but not fair: an infinite branch can prevent later answers from being
observed.
-}
module Logic.Solver (solve) where

import Logic.Clause (Clause (..))
import Logic.Goal (Goal (..))
import Logic.Predicate (Predicate (..))
import Logic.Program (Program (..))
import Logic.Substitution (Substitution)
import Logic.Term (Term (..))
import Logic.Variable (Variable (..))
import Logic.Unification (unify)

-- | Resolve a conjunction of goals, returning one substitution per proof.
solve :: Eq symbol => Program symbol -> [Goal symbol] -> [Substitution symbol]
solve programValue goals = resolve programValue goals [] 0

resolve :: Eq symbol => Program symbol -> [Goal symbol] -> Substitution symbol -> Int -> [Substitution symbol]
resolve _ [] substitution _ = [substitution]
resolve programValue (goal : rest) substitution nextVariable =
    case goal of
        Unify left right ->
            case unify substitution left right of
                Nothing -> []
                Just substitution' -> resolve programValue rest substitution' nextVariable
        Call requested -> concatMap tryClause (programClauses programValue)
          where
            tryClause originalClause =
                -- Clause variables are universally quantified. Rename them
                -- for each use so separate invocations remain independent.
                let (freshClause, nextVariable') = freshenClause nextVariable originalClause
                 in case unifyPredicates substitution requested (clauseHead freshClause) of
                        Nothing -> []
                        Just substitution' ->
                            -- SLD resolution replaces the selected goal with
                            -- the clause body, followed by the remaining goals.
                            resolve
                                programValue
                                (clauseBody freshClause <> rest)
                                substitution'
                                nextVariable'

unifyPredicates :: Eq symbol => Substitution symbol -> Predicate symbol -> Predicate symbol -> Maybe (Substitution symbol)
unifyPredicates substitution (Predicate leftName leftArgs) (Predicate rightName rightArgs)
    | leftName /= rightName = Nothing
    | length leftArgs /= length rightArgs = Nothing
    | otherwise = unifyPairs substitution (zip leftArgs rightArgs)

unifyPairs :: Eq symbol => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right

freshenClause :: Int -> Clause symbol -> (Clause symbol, Int)
freshenClause nextVariable (Clause headPredicate body) =
    -- One renaming environment covers the head and body, preserving repeated
    -- occurrences of each original variable throughout the clause.
    let (headPredicate', variables, afterHead) = freshenPredicate [] nextVariable headPredicate
        (body', _, afterBody) = freshenGoals variables afterHead body
     in (Clause headPredicate' body', afterBody)

freshenGoals :: [(Variable, Variable)] -> Int -> [Goal symbol] -> ([Goal symbol], [(Variable, Variable)], Int)
freshenGoals variables nextVariable [] = ([], variables, nextVariable)
freshenGoals variables nextVariable (goal : rest) =
    let (goal', variables', nextVariable') = freshenGoal variables nextVariable goal
        (rest', variables'', nextVariable'') = freshenGoals variables' nextVariable' rest
     in (goal' : rest', variables'', nextVariable'')

freshenGoal :: [(Variable, Variable)] -> Int -> Goal symbol -> (Goal symbol, [(Variable, Variable)], Int)
freshenGoal variables nextVariable goal =
    case goal of
        Call predicateValue ->
            let (predicateValue', variables', nextVariable') = freshenPredicate variables nextVariable predicateValue
             in (Call predicateValue', variables', nextVariable')
        Unify left right ->
            let (left', variables', nextVariable') = freshenTerm variables nextVariable left
                (right', variables'', nextVariable'') = freshenTerm variables' nextVariable' right
             in (Unify left' right', variables'', nextVariable'')

freshenPredicate :: [(Variable, Variable)] -> Int -> Predicate symbol -> (Predicate symbol, [(Variable, Variable)], Int)
freshenPredicate variables nextVariable (Predicate name arguments) =
    let (arguments', variables', nextVariable') = freshenTerms variables nextVariable arguments
     in (Predicate name arguments', variables', nextVariable')

freshenTerms :: [(Variable, Variable)] -> Int -> [Term symbol] -> ([Term symbol], [(Variable, Variable)], Int)
freshenTerms variables nextVariable [] = ([], variables, nextVariable)
freshenTerms variables nextVariable (term : rest) =
    let (term', variables', nextVariable') = freshenTerm variables nextVariable term
        (rest', variables'', nextVariable'') = freshenTerms variables' nextVariable' rest
     in (term' : rest', variables'', nextVariable'')

freshenTerm :: [(Variable, Variable)] -> Int -> Term symbol -> (Term symbol, [(Variable, Variable)], Int)
freshenTerm variables nextVariable term =
    case term of
        Var oldVariable ->
            case lookup oldVariable variables of
                Just newVariable -> (Var newVariable, variables, nextVariable)
                Nothing ->
                    -- Keep a single fresh identity for every occurrence of
                    -- the same variable within this clause invocation.
                    let newVariable = FreshVariable nextVariable
                     in (Var newVariable, (oldVariable, newVariable) : variables, nextVariable + 1)
        Atom _ -> (term, variables, nextVariable)
        Struct name arguments ->
            let (arguments', variables', nextVariable') = freshenTerms variables nextVariable arguments
             in (Struct name arguments', variables', nextVariable')
