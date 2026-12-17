module Logic.Glue.Lib.Prolog.Rule (rule) where


import Glue.IR (IR (..))
import Logic.Prolog.Clause qualified as Clause
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, expectGoal, expectPredicate, wrap)

-- | Construct a Horn rule from its head predicate and conjunctive goal body.
rule :: GlueIR
rule = NativeFunc $ \headValue -> pure $ NativeFunc $ \bodyValue -> do
    headPredicate <- expectPredicate "rule head" headValue
    body <- case bodyValue of
        List values -> mapM (expectGoal "rule body") values
        got -> bad ["rule body as a Glue list of goals"] got
    pure $ wrap $ LogicClauseValue (Clause.rule headPredicate body)
