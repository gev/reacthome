module Logic.Glue.Relational.Lib.Var (var) where

import Data.Unique (hashUnique, newUnique)
import Glue.Eval (liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, RelValue (..), TermRef (..), symbolArgument, wrap)

var :: GlueIR
var = NativeFunc $ \rawName -> do
    name <- symbolArgument "variable name" rawName
    unique <- liftIO newUnique
    pure $ wrap $ TermValue (VariableRef (hashUnique unique) name)
