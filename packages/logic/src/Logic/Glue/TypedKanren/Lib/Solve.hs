module Logic.Glue.TypedKanren.Lib.Solve (solve) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Kanren.Core (Term (..), extract', inject')
import Kanren.Goal
    ( Goal
    , (===)
    , (=/=)
    , conjMany
    , disjMany
    , fresh
    , run
    )
import Kanren.LogicalBase (LogicList (..))
import Logic.Glue.Relational.Types
    ( GlueIR
    , GoalExpr (..)
    , TermRef (..)
    , bad
    , expectGoal
    , expectTerms
    )
import Logic.Relational.Position (HousePosition, positionName)

solve :: GlueIR
solve = NativeFunc $ \goalValue -> pure $ NativeFunc $ \projectionValue -> do
    goal <- expectGoal "solve goal" goalValue
    projection <- expectTerms "solve projection" projectionValue
    variables <- mapM projectVariable projection
    let variableIds = nub (goalVariables goal <> map variableId variables)
        answers = run (solveGoal goal variableIds variables)
    pure $ List (map (answerObject variables) (take 10000 (mapMaybe extractAnswer answers)))
  where
    projectVariable variable@(VariableRef _ _) = pure variable
    projectVariable got = bad ["solve projection containing only variables"] (String (T.pack (show got)))

solveGoal
    :: GoalExpr
    -> [Int]
    -> [TermRef]
    -> Term [HousePosition]
    -> Goal ()
solveGoal expression variableIds projection answer = do
    terms <- allocateTerms variableIds
    compileGoal terms expression
    answer === positionList [lookupTerm terms ref | ref <- projection]

positionList :: [Term HousePosition] -> Term [HousePosition]
positionList [] = Value LogicNil
positionList (position : rest) = Value (LogicCons position (positionList rest))

allocateTerms :: [Int] -> Goal (Map.Map Int (Term HousePosition))
allocateTerms [] = pure Map.empty
allocateTerms (unique : rest) = do
    term <- fresh
    remaining <- allocateTerms rest
    pure (Map.insert unique term remaining)

compileGoal :: Map.Map Int (Term HousePosition) -> GoalExpr -> Goal ()
compileGoal terms = \case
    EqualExpr left right -> lookupTerm terms left === lookupTerm terms right
    DifferentExpr left right -> lookupTerm terms left =/= lookupTerm terms right
    ConjunctionExpr goals -> conjMany (map (compileGoal terms) goals)
    DisjunctionExpr goals -> disjMany (map (compileGoal terms) goals)

lookupTerm :: Map.Map Int (Term HousePosition) -> TermRef -> Term HousePosition
lookupTerm terms = \case
    VariableRef unique _ -> terms Map.! unique
    PositionRef position -> inject' position

goalVariables :: GoalExpr -> [Int]
goalVariables = \case
    EqualExpr left right -> termVariables left <> termVariables right
    DifferentExpr left right -> termVariables left <> termVariables right
    ConjunctionExpr goals -> concatMap goalVariables goals
    DisjunctionExpr goals -> concatMap goalVariables goals

termVariables :: TermRef -> [Int]
termVariables (VariableRef unique _) = [unique]
termVariables (PositionRef _) = []

variableId :: TermRef -> Int
variableId (VariableRef unique _) = unique
variableId (PositionRef _) = error "Projection was validated before solveGoal"

extractAnswer :: Term [HousePosition] -> Maybe [HousePosition]
extractAnswer = extract'

answerObject :: [TermRef] -> [HousePosition] -> GlueIR
answerObject variables values =
    Object . Map.fromList $
        zipWith (\variable value -> (termName variable, Symbol (positionName value))) variables values

termName :: TermRef -> Text
termName (VariableRef _ name) = name
termName (PositionRef position) = positionName position
