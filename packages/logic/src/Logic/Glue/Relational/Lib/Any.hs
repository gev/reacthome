module Logic.Glue.Relational.Lib.Any (anyGoal) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, GoalExpr (..), RelValue (..), expectGoals, wrap)

anyGoal :: GlueIR
anyGoal = NativeFunc $ \rawGoals -> do
    goals <- expectGoals "disjunction" rawGoals
    pure $ wrap $ GoalValue (DisjunctionExpr goals)
