module Logic.Glue.Relational.Lib.All (allGoals) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, GoalExpr (..), RelValue (..), expectGoals, wrap)

allGoals :: GlueIR
allGoals = NativeFunc $ \rawGoals -> do
    goals <- expectGoals "conjunction" rawGoals
    pure $ wrap $ GoalValue (ConjunctionExpr goals)
