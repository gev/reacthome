module Logic.Glue.Relational.Lib.Wildcard (wildcard) where

import Data.Unique (hashUnique, newUnique)
import Glue.Eval (liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, RelValue (..), TermRef (..), wrap)

wildcard :: GlueIR
wildcard = Evaluable $ do
    unique <- liftIO newUnique
    pure $ wrap $ TermValue (VariableRef (hashUnique unique) "_")
