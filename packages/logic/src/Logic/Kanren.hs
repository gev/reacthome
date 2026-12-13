{- | A small, pure relational-search kernel inspired by miniKanren.

Unlike the existing clause database, a 'Goal' here is a relation over a
search state. Goals compose with conjunction and disjunction; equality is
unification, and 'fresh' introduces a logic variable. The kernel deliberately
uses only ordinary Haskell data and functions so its semantics remain visible.

This first sketch uses a depth-first list of answers and a small disequality
constraint store. It is intentionally not yet a complete or fair miniKanren
implementation; search interleaving and broader constraint support remain
future work.
-}
module Logic.Kanren
    ( Term (..)
    , Goal
    , eq
    , neq
    , fresh
    , conj
    , disj
    , delay
    , runKanren
    , reify
    )
where

-- | First-order terms; symbols are supplied by the host domain.
data Term symbol
    = KVar Int
    | KAtom symbol
    | KStruct symbol [Term symbol]
    deriving stock (Eq, Show)

type Substitution symbol = [(Int, Term symbol)]

data State symbol = State
    { stateNextVariable :: Int
    , stateSubstitution :: Substitution symbol
    , stateDisequalities :: [(Term symbol, Term symbol)]
    }

-- | A goal maps one logical state to zero or more states that satisfy it.
newtype Goal symbol = Goal {runGoal :: State symbol -> [State symbol]}

-- | Require two terms to denote the same term, extending the substitution.
eq :: (Eq symbol) => Term symbol -> Term symbol -> Goal symbol
eq left right = Goal \state ->
    case unify (stateSubstitution state) left right of
        Nothing -> []
        Just substitution ->
            case checkDisequalities substitution (stateDisequalities state) of
                Nothing -> []
                Just disequalities -> [state {stateSubstitution = substitution, stateDisequalities = disequalities}]

-- | Require two terms to remain different as substitutions accumulate.
neq :: (Eq symbol) => Term symbol -> Term symbol -> Goal symbol
neq left right = Goal \state ->
    case unify (stateSubstitution state) left right of
        Nothing -> [state]
        Just substitution
            | substitution == stateSubstitution state -> []
            | otherwise -> [state {stateDisequalities = (left, right) : stateDisequalities state}]

-- | Allocate a fresh logic variable, then build a goal that may use it.
fresh :: (Term symbol -> Goal symbol) -> Goal symbol
fresh relation = Goal \state ->
    let variable = KVar (stateNextVariable state)
        nextState = state {stateNextVariable = stateNextVariable state + 1}
     in runGoal (relation variable) nextState

-- | Conjunction: every goal must succeed, carrying each substitution forward.
conj :: [Goal symbol] -> Goal symbol
conj = foldl andThen (Goal pure)
  where
    andThen (Goal first) (Goal next) = Goal (concatMap next . first)

-- | Disjunction: each branch is an alternative way to satisfy the relation.
disj :: [Goal symbol] -> Goal symbol
disj goals = Goal \state -> concatMap (\goal -> runGoal goal state) goals

-- | Defer constructing a recursive goal until the search reaches that branch.
delay :: (() -> Goal symbol) -> Goal symbol
delay buildGoal = Goal \state -> runGoal (buildGoal ()) state

-- | Run a relation with one query variable and return at most the requested
-- number of answers. The answer remains a term so callers can inspect or
-- render domain-specific structures themselves.
runKanren :: (Eq symbol) => Int -> (Term symbol -> Goal symbol) -> [Term symbol]
runKanren answerLimit query
    | answerLimit <= 0 = []
    | otherwise =
        let queryVariable = KVar 0
            initialState = State 1 [] []
            answers = runGoal (query queryVariable) initialState
         in map (\state -> reify (stateSubstitution state) queryVariable) (take answerLimit answers)

-- | Apply substitutions recursively, leaving unresolved variables intact.
reify :: Substitution symbol -> Term symbol -> Term symbol
reify substitution term =
    case walk substitution term of
        KStruct name arguments -> KStruct name (map (reify substitution) arguments)
        resolved -> resolved

unify :: (Eq symbol) => Substitution symbol -> Term symbol -> Term symbol -> Maybe (Substitution symbol)
unify substitution left right =
    case (walk substitution left, walk substitution right) of
        (KVar x, KVar y)
            | x == y -> Just substitution
            | otherwise -> Just ((x, KVar y) : substitution)
        (KVar variable, term) -> bind variable term
        (term, KVar variable) -> bind variable term
        (KAtom x, KAtom y)
            | x == y -> Just substitution
            | otherwise -> Nothing
        (KStruct x xs, KStruct y ys)
            | x == y && length xs == length ys -> unifyPairs substitution (zip xs ys)
            | otherwise -> Nothing
        _ -> Nothing
  where
    bind variable term
        | occurs substitution variable term = Nothing
        | otherwise = Just ((variable, term) : substitution)

unifyPairs :: (Eq symbol) => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right

walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        KVar variable -> maybe term (walk substitution) (lookup variable substitution)
        _ -> term

occurs :: Substitution symbol -> Int -> Term symbol -> Bool
occurs substitution variable term =
    case walk substitution term of
        KVar other -> variable == other
        KAtom _ -> False
        KStruct _ arguments -> any (occurs substitution variable) arguments

-- | Recheck every disequality after a substitution changes. A constraint is
-- discarded once its terms can no longer unify, and fails if they are equal.
checkDisequalities
    :: (Eq symbol)
    => Substitution symbol
    -> [(Term symbol, Term symbol)]
    -> Maybe [(Term symbol, Term symbol)]
checkDisequalities _ [] = Just []
checkDisequalities substitution ((left, right) : rest) =
    case unify substitution left right of
        Nothing -> checkDisequalities substitution rest
        Just candidate
            | candidate == substitution -> Nothing
            | otherwise -> ((left, right) :) <$> checkDisequalities substitution rest
