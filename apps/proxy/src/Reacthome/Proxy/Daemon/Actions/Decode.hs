module Reacthome.Proxy.Daemon.Actions.Decode where

import Control.Monad ((<=<))
import Data.Aeson qualified as A
import Data.Aeson.Key qualified as A
import Data.Aeson.KeyMap qualified as A
import Data.Bifunctor (bimap)
import Data.ByteString.Lazy (ByteString)
import Data.Maybe (fromMaybe)
import Data.Scientific (floatingOrInteger, toBoundedInteger, toRealFloat)
import Data.Text (Text)
import Data.Vector qualified as V
import Glue.AST (AST (..))

data Action = Entity (Text, [(Text, AST)], Int) | Action AST

decodeAction :: ByteString -> Maybe Action
decodeAction = convert <=< A.decode

convert :: A.Object -> Maybe Action
convert o =
    lookupType o >>= \case
        "ACTION_SET" -> onActionSet
        "INVITE" -> onInvite
        "ACK" -> onBye
        "BYE" -> onBye
        "CANCEL" -> onBye
        "ring" -> onRing
        "watch" -> onWatch
        _ -> Nothing
  where
    onActionSet = do
        id' <- lookupId o
        payload <- lookupPayload o
        let timestamp = lookupTimestamp payload
        pure $
            Entity
                ( id'
                , ("id", reference id') : makeObject payload
                , timestamp
                )

    onInvite = do
        uid <- processKeyString =<< A.lookup "id" o
        handle_id <- processKeyInteger =<< A.lookup "handle_id" o
        session_id <- processKeyInteger =<< A.lookup "session_id" o
        call_id <- processKeyString =<< A.lookup "call_id" o
        jsep <- processKeyDefault =<< A.lookup "jsep" o
        pure $
            Action
                ( List
                    [ Symbol "invite"
                    , Object
                        [ ("id", uid)
                        , ("handle_id", handle_id)
                        , ("session_id", session_id)
                        , ("call_id", call_id)
                        , ("jsep", jsep)
                        ]
                    ]
                )
    onBye = do
        handle_id <- processKeyInteger =<< A.lookup "handle_id" o
        session_id <- processKeyInteger =<< A.lookup "session_id" o
        call_id <- processKeyString =<< A.lookup "call_id" o
        pure $
            Action
                ( List
                    [ Symbol "bye"
                    , Object
                        [ ("handle_id", handle_id)
                        , ("session_id", session_id)
                        , ("call_id", call_id)
                        ]
                    ]
                )
    onRing = do
        id' <- lookupId o
        pure $ Action (List [Symbol "ring", reference id'])
    onWatch = do
        url <- processKeyString =<< A.lookup "url" o
        handle_id <- processKeyInteger =<< A.lookup "handle_id" o
        session_id <- processKeyInteger =<< A.lookup "session_id" o
        stream_id <- processKeyInteger =<< A.lookup "stream_id" o
        jsep <- processKeyDefault =<< A.lookup "jsep" o
        pure $
            Action
                ( List
                    [ Symbol "watch"
                    , Object
                        [ ("url", url)
                        , ("handle_id", handle_id)
                        , ("session_id", session_id)
                        , ("stream_id", stream_id)
                        , ("jsep", jsep)
                        ]
                    ]
                )

lookupType :: A.Object -> Maybe Text
lookupType = lookupString "type"

lookupId :: A.Object -> Maybe Text
lookupId = lookupString "id"

lookupString :: A.Key -> A.Object -> Maybe Text
lookupString name o =
    A.lookup name o >>= \case
        A.String t -> pure t
        _ -> Nothing

lookupPayload :: A.Object -> Maybe A.Object
lookupPayload o =
    A.lookup "payload" o >>= \case
        A.Object p -> pure p
        _ -> Nothing

lookupTimestamp :: A.Object -> Int
lookupTimestamp o =
    let sci =
            case A.lookup "timestamp" o of
                Just (A.Number n) -> toBoundedInteger n
                _ -> Nothing
     in fromMaybe 0 sci

makeObject :: A.Object -> [(Text, AST)]
makeObject payload =
    [ (A.toText k, ast)
    | (k, v) <- A.toList payload
    , Just ast <- [processKey k v]
    ]

fromAeson :: A.Value -> AST
fromAeson = \case
    A.Object o -> Object $ bimap A.toText fromAeson <$> A.toList o
    A.Array a
        | V.null a -> List []
        | otherwise -> List $ Symbol "#" : (fromAeson <$> V.toList a)
    A.String t -> String t
    A.Number n -> case floatingOrInteger n of
        Left f -> Float f
        Right i -> Integer i
    A.Bool b -> Symbol (if b then "true" else "false")
    A.Null -> Symbol "void"

processKey :: A.Key -> A.Value -> Maybe AST
-- Process as String
processKey "type" = processKeyString
processKey "mode" = processKeyString
processKey "state" = processKeyString
processKey "title" = processKeyString
processKey "code" = processKeyString
processKey "main_URL" = processKeyString
processKey "preview_URL" = processKeyString
-- Process as Boolean
processKey "enabled" = processKeyBoolean
processKey "disabled" = processKeyBoolean
processKey "dimmable" = processKeyBoolean
processKey "positioned" = processKeyBoolean
processKey "cool" = processKeyBoolean
processKey "heat" = processKeyBoolean
processKey "dry" = processKeyBoolean
processKey "wet" = processKeyBoolean
processKey "ventilation" = processKeyBoolean
processKey "inverse" = processKeyBoolean
processKey "active" = processKeyBoolean
-- Process as Integer
processKey "cool_intensity" = processKeyInteger
processKey "heat_intensity" = processKeyInteger
processKey "ventilation_intensity" = processKeyInteger
-- Process as Float
processKey "temperature" = processKeyFloat
processKey "humidity" = processKeyFloat
processKey "illumination" = processKeyFloat
processKey "brightness" = processKeyFloat
processKey "co2" = processKeyFloat
processKey "min" = processKeyFloat
processKey "max" = processKeyFloat
processKey "setpoint" = processKeyFloat
processKey "cool_hysteresis" = processKeyFloat
processKey "cool_threshold" = processKeyFloat
processKey "heat_hysteresis" = processKeyFloat
processKey "heat_threshold" = processKeyFloat
processKey "dry_hysteresis" = processKeyFloat
processKey "dry_threshold" = processKeyFloat
processKey "wet_hysteresis" = processKeyFloat
processKey "wet_threshold" = processKeyFloat
-- Process as Value
processKey "value" = processKeyValue
-- Process as Reference
processKey "action" = processKeyReference
processKey "bind" = processKeyReference
processKey "site" = processKeyReference
processKey "parent" = processKeyReference
processKey "project" = processKeyReference
processKey "scene" = processKeyReference
processKey "light_220" = processKeyReference
processKey "light_LED" = processKeyReference
processKey "light_RGB" = processKeyReference
processKey "curtains" = processKeyReference
processKey "sensor" = processKeyReference
processKey "leakage_sensor" = processKeyReference
processKey "valve_water" = processKeyReference
processKey "valve_heating" = processKeyReference
processKey "warm_floor" = processKeyReference
processKey "TV" = processKeyReference
processKey "AC" = processKeyReference
processKey "fan" = processKeyReference
processKey "socket_220" = processKeyReference
processKey "thermostat" = processKeyReference
processKey "multiroom" = processKeyReference
processKey "camera" = processKeyReference
processKey "additional_cameras" = processKeyReference
processKey "intercom" = processKeyReference
processKey "hygrostat" = processKeyReference
processKey "co2_stat" = processKeyReference
processKey "din_rail" = processKeyReference
processKey "leakage" = processKeyReference
processKey "water_counter" = processKeyReference
processKey "electricity_meter" = processKeyReference
processKey "security" = processKeyReference
processKey "image" = processKeyReference
processKey "onCoolIntensity" = processKeyReference
processKey "onHeatIntensity" = processKeyReference
processKey "onVentilationIntensity" = processKeyReference
processKey "unlock" = processKeyReference
-- Process as default
processKey "palette" = processKeyDefault
processKey "source" = processKeyDefault
processKey "weather" = processKeyDefault
-- Skip other
processKey _ = const Nothing

processKeyString :: A.Value -> Maybe AST
processKeyString (A.String str) = Just $ String str
processKeyString _ = Nothing

processKeyBoolean :: A.Value -> Maybe AST
processKeyBoolean (A.Bool b) = Just $ Symbol if b then "true" else "false"
processKeyBoolean _ = Nothing

processKeyInteger :: A.Value -> Maybe AST
processKeyInteger (A.Number sci) = Integer <$> toBoundedInteger sci
processKeyInteger (A.Array val) = Just $ Integer (length val)
processKeyInteger _ = Nothing

processKeyFloat :: A.Value -> Maybe AST
processKeyFloat (A.Number sci) = Just $ Float (toRealFloat sci)
processKeyFloat _ = Nothing

processKeyValue :: A.Value -> Maybe AST
processKeyValue (A.Number sci) = Just $ Float (toRealFloat sci)
processKeyValue (A.Bool b) = Just $ Symbol if b then "true" else "false"
processKeyValue _ = Nothing

processKeyReference :: A.Value -> Maybe AST
processKeyReference (A.String ref) = Just $ reference ref
processKeyReference (A.Array val) = Just $ List [reference ref | (A.String ref) <- V.toList val]
processKeyReference _ = Nothing

reference :: Text -> AST
reference = String

processKeyDefault :: A.Value -> Maybe AST
processKeyDefault = Just . fromAeson

