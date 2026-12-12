module Logic.Glue.Lib.Call (call) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Types (GlueIR, LogicValue (..), expectPredicate, wrap)
import Logic.Goal (Goal (Call))

-- | Turn a predicate value into a goal that asks the resolver to prove it.
call :: GlueIR
call = NativeFunc $ \value -> do
    predicateValue <- expectPredicate "call argument" value
    pure $ wrap $ LogicGoalValue (Call predicateValue)
