module Logic.Glue.Relational.Lib.Position (position) where

import Glue.IR (IR (..))
import Logic.Glue.Relational.Types (GlueIR, RelValue (..), TermRef (..), bad, symbolArgument, wrap)
import Logic.Relational.Position (parsePosition)

position :: GlueIR
position = NativeFunc $ \rawValue -> do
    name <- symbolArgument "house position" rawValue
    case parsePosition name of
        Just value -> pure $ wrap $ TermValue (PositionRef value)
        Nothing -> bad ["one of first, second, third, fourth, fifth"] rawValue
