module Logic.Glue.Lib.Prolog.Equal (equal) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectTerm, wrap)
import Logic.Prolog.Goal qualified as Goal

-- | Build a unification goal between two logic terms.
equal :: GlueIR
equal = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of equal" left
    rightTerm <- expectTerm "right side of equal" right
    pure $ wrap $ LogicGoalValue (Goal.equal leftTerm rightTerm)
