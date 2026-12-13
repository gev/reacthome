module Logic.Glue.Relational.Lib.Different (different) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, GoalExpr (..), RelValue (..), expectTerm, wrap)

different :: GlueIR
different = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of different" left
    rightTerm <- expectTerm "right side of different" right
    pure $ wrap $ GoalValue (DifferentExpr leftTerm rightTerm)
