module Logic.Glue.Lib.Var (var) where

import Data.Text qualified as T

import Glue.IR (IR (..))
import Logic.Glue.Lib.Types (GlueIR, LogicValue (..), bad, wrap)
import Logic.Term qualified as Term

-- | Construct a named logic variable from a Glue string or quoted symbol.
var :: GlueIR
var = NativeFunc $ \case
    String name -> pure $ wrap $ LogicTermValue (Term.var $ T.unpack name)
    Symbol name -> pure $ wrap $ LogicTermValue (Term.var $ T.unpack name)
    got -> bad ["variable name as String or Symbol"] got
