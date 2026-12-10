module Reacthome.Logic.Glue.Env where

import Data.UUID (UUID)
import Glue.Eval (Eval)
import Glue.IR (Env)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Data (dataModule)
import Glue.Lib.List (list)
import Glue.Module (envFromModules)
import Reacthome.Logic.Glue.Lib.Vision (vision)
import Reacthome.Logic.Glue.PubSub.Publisher (GluePublisher)
import Reacthome.Logic.Glue.Sink (Sink)

env ::
    ( ?session :: UUID
    , ?pubsub :: GluePublisher
    , ?sink :: Sink
    ) =>
    Env Eval
env =
    envFromModules
        [ builtin
        , dataModule
        , list
        , vision
        ]
