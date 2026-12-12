module Logic.Glue.Lib.Fact (fact) where


import Glue.IR (IR (..))
import Logic.Clause qualified as Clause
import Logic.Glue.Lib.Types (GlueIR, LogicValue (..), expectPredicate, wrap)

-- | Construct a Horn fact from its predicate head.
fact :: GlueIR
fact = NativeFunc $ \value -> do
    predicateValue <- expectPredicate "fact head" value
    pure $ wrap $ LogicClauseValue (Clause.fact predicateValue)
