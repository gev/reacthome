module Reacthome.Proxy.Sink.SinkRegistry where

import Data.UUID (UUID)
import Reacthome.Proxy.Sink (Sink (..))
import Reacthome.Proxy.Sink.DirectSinkRegistry (DirectSinkRegistry (..), makeDirectSinkRegistry)
import Reacthome.Proxy.Sink.RelaySinkRegistry (RelaySinkRegistry (..), makeRelaySinkRegistry)
import Reacthome.Relay (LazyRaw)
import Prelude hiding (lookup)

data SinkRegistry = SinkRegistry
    { directSinks :: DirectSinkRegistry
    , relaySinks :: RelaySinkRegistry
    , send :: UUID -> LazyRaw -> IO Bool
    }

makeSinkRegistry :: IO SinkRegistry
makeSinkRegistry = do
    directSinks <- makeDirectSinkRegistry
    relaySinks <- makeRelaySinkRegistry

    let
        send uid message =
            directSinks.lookup uid >>= \case
                Just sink -> do
                    sink.send message
                    pure True
                Nothing ->
                    relaySinks.lookup uid >>= \case
                        Just sink -> do
                            sink.send message
                            pure True
                        Nothing -> do
                            print $ "Sink not found: " <> show uid
                            pure False

    pure
        SinkRegistry{..}
