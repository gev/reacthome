module Logic.Glue.Lib.Relational.Any (anyGoal) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectGoals, wrap)
import Logic.Relational.Goal (GoalExpr (..))

anyGoal :: GlueIR
anyGoal = NativeFunc $ \rawGoals -> do
    goals <- expectGoals "disjunction" rawGoals
    pure $ wrap $ GoalValue (DisjunctionExpr goals)
