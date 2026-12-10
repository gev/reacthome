module Reacthome.Logic.Glue.PubSub.GlueOp where

import Data.ByteString.Lazy qualified as L

data GlueOp
    = Publish L.ByteString
    | Patch L.ByteString
