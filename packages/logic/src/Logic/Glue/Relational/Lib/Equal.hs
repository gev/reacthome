module Logic.Glue.Relational.Lib.Equal (equal) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, GoalExpr (..), RelValue (..), expectTerm, wrap)

equal :: GlueIR
equal = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of equal" left
    rightTerm <- expectTerm "right side of equal" right
    pure $ wrap $ GoalValue (EqualExpr leftTerm rightTerm)
