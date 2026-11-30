module WebSockets.Client (
    WebSocketClient (..),
    runWebSocketClient,
    runSecureWebSocketClient,
    runUnsecureWebSocketClient,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (race)
import Control.Exception (try)
import Control.Exception.Base (IOException)
import Control.Monad (unless, void, when)
import Data.IORef (newIORef, readIORef, writeIORef)

import Network.WebSockets (HandshakeException, runClient)
import Network.WebSockets.Client (ClientApp)
import System.Random (newStdGen, uniformR)
import WebSockets.Connection (WebSocketConnection (..), WebSocketSink, WebSocketSource, makeWebSocketConnection)
import WebSockets.Error (WebSocketError (..), joinExceptions)
import WebSockets.Options (WebSocketOptions (..))
import Wuss (runSecureClient)

data WebSocketClient = WebSocketClient
    { isConnected :: IO Bool
    , close :: IO ()
    }

type RunClientApp a = ClientApp a -> IO a

runWebSocketClient ::
    ( ?options :: WebSocketOptions
    , ?sink :: WebSocketSink
    , ?source :: WebSocketSource
    ) =>
    Bool -> String -> Int -> String -> IO WebSocketClient
runWebSocketClient secure =
    if secure
        then runSecureWebSocketClient
        else runUnsecureWebSocketClient

runUnsecureWebSocketClient ::
    ( ?options :: WebSocketOptions
    , ?sink :: WebSocketSink
    , ?source :: WebSocketSource
    ) =>
    String -> Int -> String -> IO WebSocketClient
runUnsecureWebSocketClient host port path =
    runWebSocketClientWith $
        runClient host port path

runSecureWebSocketClient ::
    ( ?options :: WebSocketOptions
    , ?sink :: WebSocketSink
    , ?source :: WebSocketSource
    ) =>
    String -> Int -> String -> IO WebSocketClient
runSecureWebSocketClient host port path =
    runWebSocketClientWith $
        runSecureClient host (fromIntegral port) path

runWebSocketClientWith ::
    ( ?options :: WebSocketOptions
    , ?sink :: WebSocketSink
    , ?source :: WebSocketSource
    ) =>
    RunClientApp WebSocketError -> IO WebSocketClient
runWebSocketClientWith runClientApp = do
    connected <- newIORef False
    stopped <- newIORef False
    activeClose <- newIORef Nothing

    let
        isConnected = readIORef connected

        close = do
            writeIORef stopped True
            maybeClose <- readIORef activeClose
            maybe (pure ()) ($ "Client closed") maybeClose

        reconnectionLoop delay gen = do
            shouldStop <- readIORef stopped
            unless shouldStop do
                if delay > 8
                    then reconnectionLoop 8 gen
                    else do
                        !err <- run
                        let actualDelay = getActualDelay err delay
                        print err
                        writeIORef connected False
                        shouldStopAfterRun <- readIORef stopped
                        unless shouldStopAfterRun do
                            print @String $ "Reconnect in " <> show actualDelay <> "s"
                            let usDelay = actualDelay * 1_000_000
                            let (usJitter, gen') = uniformR (0, usDelay `div` 4) gen
                            threadDelay $ usDelay + usJitter
                            let nextDelay = 2 * actualDelay
                            reconnectionLoop nextDelay gen'

        run =
            selectError . joinExceptions HandshakeError
                <$> try @IOException do
                    try @HandshakeException do
                        runClientApp $ application . makeWebSocketConnection

        application connection = do
            writeIORef activeClose $ Just connection.close
            shouldStop <- readIORef stopped
            when shouldStop $ connection.close "Client closed"
            writeIORef connected True
            result <-
                selectError <$> race
                    do connection.runReceiveMessageLoop ?sink
                    do connection.runSendMessageLoop ?source
            writeIORef connected False
            writeIORef activeClose Nothing
            pure result

        getActualDelay (HandshakeError _) = id
        getActualDelay _ = const 1

        selectError = either id id

    void . forkIO $ reconnectionLoop 1 =<< newStdGen

    pure WebSocketClient{..}
