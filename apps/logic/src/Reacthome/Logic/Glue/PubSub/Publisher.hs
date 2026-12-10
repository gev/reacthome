module Reacthome.Logic.Glue.PubSub.Publisher where

import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.UUID (UUID)
import PubSub.Publisher (Publisher, makePublisher)
import PubSub.Revision (Revision (..))
import Reacthome.Logic.Glue.Sink (SinkRegistry (..))
import Reacthome.Logic.Glue.Store (GlueStore (..))

type GluePublisher = Publisher UUID [Text] L.ByteString Int

makeGluePublisher ::
    ( ?store :: GlueStore
    , ?sinks :: SinkRegistry
    ) =>
    IO GluePublisher
makeGluePublisher =
    makePublisher ?store.get send
  where
    send subscriber key value = do
        maybeSink <- ?sinks.lookup subscriber
        case maybeSink of
            Just sink -> do
                _ <- sink . B.toLazyByteString $
                    B.word8 1
                        <> B.string8 "(publish "
                        <> B.lazyByteString (enc key)
                        <> B.string8 " "
                        <> B.intDec value.version
                        <> B.string8 " "
                        <> B.lazyByteString value.payload
                        <> B.string8 ")"
                pure True
            Nothing -> do
                print $ "Subscriber not found: " <> show subscriber
                pure False

    enc = L.fromStrict . encodeUtf8 . T.intercalate "."
