module Logic.Glue.Lib.Prolog.Predicate (predicate) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), symbolArgument, termList, wrap)
import Logic.Prolog.Predicate qualified as Predicate

-- | Build an atomic predicate from its relation name and logic arguments.
predicate :: GlueIR
predicate = NativeFunc $ \nameValue -> pure $ NativeFunc $ \arguments -> do
    name <- symbolArgument "predicate name" nameValue
    terms <- termList "predicate arguments" arguments
    pure $ wrap $ LogicPredicateValue (Predicate.predicate name terms)
