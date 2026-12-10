module Reacthome.Proxy.Glue.Env.Vision where

import Data.UUID (UUID)
import Glue.Eval (Eval)
import Glue.IR (Env)
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Data (dataModule)
import Glue.Lib.List (list)
import Glue.Module (envFromModules)
import Reacthome.Proxy.Assets (Assets)
import Reacthome.Proxy.Bridge.Downstream (Downstream)
import Reacthome.Proxy.Glue.Lib.Actions (actions)
import Reacthome.Proxy.Glue.Lib.Vision (vision)
import Reacthome.Proxy.Glue.PubSub.Types (GluePublisher)
import Reacthome.Proxy.Sink (Sink)

visionEnv ::
    ( ?session :: UUID
    , ?pubsub :: GluePublisher
    , ?assets :: Assets
    , ?sink :: Sink
    , ?downstream :: Downstream
    ) =>
    Env Eval
visionEnv =
    envFromModules
        [ builtin
        , dataModule
        , list
        , actions
        , bool
        , vision
        ]
