module Reacthome.Proxy.Bridge.Upstream where

import Control.Monad (void, when)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy (ByteString)
import Data.Text (pack)
import Data.Text.Lazy.Encoding (encodeUtf8)
import Data.UUID (UUID)
import Glue.AST (AST (..))
import Glue.Serialize (serializeAST)
import PubSub.Publisher (Publisher (..))
import PubSub.Revision (Revision (..))
import Reacthome.Proxy.Config.App (ProxyConfig (..))
import Reacthome.Proxy.Daemon.Actions.Decode (Action (..), decodeAction)
import Reacthome.Proxy.Discovery (Discovery (..))
import Reacthome.Proxy.Glue.PubSub.Types (GluePublisher)
import Reacthome.Proxy.Sink.SinkRegistry (SinkRegistry (..))

newtype Upstream = Upstream
    { publish :: ByteString -> IO ()
    }

makeUpstream ::
    ( ?sinks :: SinkRegistry
    , ?pubsub :: GluePublisher
    , ?discovery :: Discovery
    ) =>
    UUID -> ProxyConfig -> Upstream
makeUpstream to config = Upstream{..}
  where
    publish action = do
        case decodeAction action of
            Just (Entity (uid, value, version)) -> do
                when
                    (uid == daemon)
                    do ?discovery.justAnnounce (extractPayload value)
                let
                    payload = encodeUtf8 $ serializeAST $ Object value
                    revision = Revision{..}
                ?pubsub.publish uid revision
            Just (Action ast) -> do
                let message =
                        B.toLazyByteString $
                            B.word8 1
                                <> B.lazyByteString (enc ast)
                void $ ?sinks.send to message
            Nothing -> pure ()

    daemon = pack config.daemon

    extractPayload =
        filter $ (`elem` ["title", "code"]) . fst

    enc = encodeUtf8 . serializeAST
