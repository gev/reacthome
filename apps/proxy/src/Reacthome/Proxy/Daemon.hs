module Reacthome.Proxy.Daemon where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (atomically)
import Control.Monad (forever, unless, void)
import Data.Foldable (for_)
import Data.Text (pack)
import Data.UUID (UUID)
import ListT qualified as L
import PubSub.Publisher (Publisher (..))
import Reacthome.Proxy.Assets (Assets)
import Reacthome.Proxy.Bridge.Downstream (Downstream (..), makeDownstream)
import Reacthome.Proxy.Bridge.Upstream (Upstream (..), makeUpstream)
import Reacthome.Proxy.Config.App (ClientConfig (..), ProxyConfig (..))
import Reacthome.Proxy.Daemon.Actions.Encode (getAction)
import Reacthome.Proxy.Discovery (Discovery)
import Reacthome.Proxy.Glue.Controller (Controller, makeController)
import Reacthome.Proxy.Glue.PubSub.Publisher (makeGluePublisher)
import Reacthome.Proxy.Glue.PubSub.Types (GluePublish, GluePublisher)
import Reacthome.Proxy.Glue.Store (GlueStore)
import Reacthome.Proxy.Sink.DirectSinkRegistry (DirectSinkRegistry (..))
import Reacthome.Proxy.Sink.RelaySinkRegistry (RelaySinkRegistry (..))
import Reacthome.Proxy.Sink.SinkRegistry (SinkRegistry (..))
import StmContainers.Map qualified as M
import WebSockets.Client (WebSocketClient (..), runWebSocketClient)
import WebSockets.Options (defaultWebSocketOptions)
import Prelude hiding (lookup)

data Daemon = Daemon
    { controller :: Controller
    , pubsub :: GluePublisher
    , client :: WebSocketClient
    }

data Daemons = Daemons
    { get :: UUID -> IO Daemon
    , publish :: GluePublish
    }

makeDaemons ::
    ( ?sinks :: SinkRegistry
    , ?discovery :: Discovery
    , ?store :: GlueStore
    , ?assets :: Assets
    ) =>
    ProxyConfig -> ClientConfig -> IO Daemons
makeDaemons proxy config = do
    pool <- M.newIO

    let
        lookup uid = atomically do
            M.lookup uid pool

        insert uid daemon = atomically do
            M.insert daemon uid pool

        cleanupOrphans = do
            daemons <- atomically $ L.toList $ M.listT pool
            for_ daemons $ \(uid, daemon) -> do
                hasDirectSink <- ?sinks.directSinks.has uid
                hasRelaySink <- ?sinks.relaySinks.has uid
                unless (hasDirectSink || hasRelaySink) do
                    atomically $ M.delete uid pool
                    daemon.client.close

        get uid =
            lookup uid >>= \case
                Just daemon -> pure daemon
                Nothing -> do
                    daemon <- makeDaemon uid proxy config
                    insert uid daemon
                    pure daemon

        publish key value = do
            daemons <- L.toList $ M.listTNonAtomic pool
            for_
                daemons
                \(_, daemon) -> do
                    daemon.pubsub.publish key value

    void . forkIO . forever $ do
        threadDelay 1_000_000
        cleanupOrphans

    pure Daemons{..}

makeDaemon ::
    ( ?sinks :: SinkRegistry
    , ?discovery :: Discovery
    , ?store :: GlueStore
    , ?assets :: Assets
    ) =>
    UUID -> ProxyConfig -> ClientConfig -> IO Daemon
makeDaemon uid proxy config = do
    downstream <- makeDownstream
    let ?downstream = downstream

    pubsub <- makeGluePublisher
    let ?pubsub = pubsub

    let upstream = makeUpstream uid proxy

    controller <- makeController

    let ?options = defaultWebSocketOptions
    let ?sink = upstream.publish
    let ?source = downstream.receive

    client <-
        runWebSocketClient
            config.secure
            config.host
            config.port
            config.uri

    downstream.send $ getAction daemon

    pure Daemon{..}
  where
    daemon = pack proxy.daemon
