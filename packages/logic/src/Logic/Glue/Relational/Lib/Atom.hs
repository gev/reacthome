module Logic.Glue.Relational.Lib.Atom (atom) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, RelValue (..), TermRef (..), symbolArgument, wrap)

-- | Construct a domain-neutral logical constant from a Glue symbol or string.
atom :: GlueIR
atom = NativeFunc $ \rawValue -> do
    value <- symbolArgument "logical atom" rawValue
    pure $ wrap $ TermValue (ValueRef value)
