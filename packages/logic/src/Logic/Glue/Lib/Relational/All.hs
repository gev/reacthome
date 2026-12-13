module Logic.Glue.Lib.Relational.All (allGoals) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectGoals, wrap)
import Logic.Relational.Goal (GoalExpr (..))

allGoals :: GlueIR
allGoals = NativeFunc $ \rawGoals -> do
    goals <- expectGoals "conjunction" rawGoals
    pure $ wrap $ GoalValue (ConjunctionExpr goals)
