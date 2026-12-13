module Logic.Glue.Kanren.Lib.Solve (solve) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Logic.Glue.Relational.Types
    ( GlueIR
    , GoalExpr (..)
    , TermRef (..)
    , bad
    , expectGoal
    , expectTerms
    )
import Logic.Kanren qualified as K
import Logic.Relational.Position (positionName)

solve :: GlueIR
solve = NativeFunc $ \goalValue -> pure $ NativeFunc $ \projectionValue -> do
    goal <- expectGoal "solve goal" goalValue
    projection <- expectTerms "solve projection" projectionValue
    variables <- mapM projectVariable projection
    let resultTerm = K.KStruct "GlueAnswer" (map toKanrenTerm variables)
        answers =
            K.runKanren 10000 $ \answer ->
                K.conj [compileGoal goal, K.eq answer resultTerm]
    pure $ List (map (answerObject variables) answers)
  where
    projectVariable variable@(VariableRef _ _) = pure variable
    projectVariable got = bad ["solve projection containing only variables"] (String (T.pack (show got)))

compileGoal :: GoalExpr -> K.Goal Text
compileGoal = \case
    EqualExpr left right -> K.eq (toKanrenTerm left) (toKanrenTerm right)
    DifferentExpr left right -> K.neq (toKanrenTerm left) (toKanrenTerm right)
    ConjunctionExpr goals -> K.conj (map compileGoal goals)
    DisjunctionExpr goals -> K.disj (map compileGoal goals)

toKanrenTerm :: TermRef -> K.Term Text
toKanrenTerm = \case
    VariableRef unique _ -> K.KVar (negativeId unique)
    PositionRef position -> K.KAtom (positionName position)

negativeId :: Int -> Int
negativeId value = negate (abs value + 1)

answerObject :: [TermRef] -> K.Term Text -> GlueIR
answerObject projected answer =
    case answer of
        K.KStruct "GlueAnswer" values ->
            Object . Map.fromList $
                zipWith (\term value -> (termName term, termToIR value)) projected values
        other -> Object (Map.singleton "unexpected" (String (T.pack (show other))))

termName :: TermRef -> Text
termName (VariableRef _ name) = name
termName (PositionRef position) = positionName position

termToIR :: K.Term Text -> GlueIR
termToIR = \case
    K.KVar variable -> Symbol ("?_" <> T.pack (show variable))
    K.KAtom value -> Symbol value
    K.KStruct name fields -> List (Symbol name : map termToIR fields)
