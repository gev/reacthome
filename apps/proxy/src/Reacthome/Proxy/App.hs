module Reacthome.Proxy.App where

import Control.Concurrent (forkIO)
import Control.Monad (void, when)
import Reacthome.Proxy.Assets (makeAssets)
import Reacthome.Proxy.Config.App (AppConfig (..))
import Reacthome.Proxy.Daemon (Daemons (..), makeDaemons)
import Reacthome.Proxy.Discovery (Discovery (runAnnouncer, runResponder), makeProxyDiscovery)
import Reacthome.Proxy.Glue.Store (GlueStore (..), makeGlueStore)
import Reacthome.Proxy.Relay (runProxyRelay)
import Reacthome.Proxy.Server (runProxyServer)
import Reacthome.Proxy.Sink.SinkRegistry (makeSinkRegistry)

runApp :: AppConfig -> IO ()
runApp config = do
    store <- makeGlueStore config.gluePath
    let ?store = store

    let ?assets = makeAssets config

    sinks <- makeSinkRegistry
    let ?sinks = sinks

    discovery <- makeProxyDiscovery config.discovery config.proxy
    let ?discovery = discovery

    daemons <- makeDaemons config.proxy config.daemon
    let ?daemons = daemons

    putStrLn "Run discovery announcer..."
    fork do discovery.runAnnouncer
    putStrLn "Run discovery responder..."
    fork do discovery.runResponder

    when config.watch do
        putStrLn "Run Glue modules watcher..."
        fork do ?store.runWatcher daemons.publish

    putStrLn "Connect to relay..."
    fork do runProxyRelay config.relay config.proxy

    putStrLn "Run proxy server..."
    runProxyServer config.proxy
  where
    fork = void . forkIO
