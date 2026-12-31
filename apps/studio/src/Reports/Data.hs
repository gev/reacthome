-- | Decode the semantic report bundle. Labels and topology belong to Glue.
module Reports.Data where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (Integer, String, Symbol, List, Bool, Float), objectLookup)
import Report (renderReport)
import Text.Read (readMaybe)
import Numeric (showFFloat)

type Result a = Either Text a
type Fields = Map.Map Text Text
data Device = Device Fields [(Int, Maybe Fields)]
data Board = Board Fields [Fields] [[Fields]] [Device]
data Options = Options { marking :: Bool, ports :: Bool, loads :: Bool }
data Bundle = Bundle [Board] [(Text, [[Text]])] Options [Text]

get :: Fields -> Text -> Text
get obj key = Map.findWithDefault "—" key obj

num :: Show a => a -> Text
num = T.pack . show

escape :: Text -> Text
escape = T.concatMap entity
  where
    entity '<' = "&lt;"
    entity '>' = "&gt;"
    entity '&' = "&amp;"
    entity '"' = "&quot;"
    entity '\'' = "&#39;"
    entity ch = T.singleton ch

-- | Never reparse interpolated project text as a template directive.
fill :: Map.Map Text Text -> Text -> Result Text
fill fields template = case T.splitOn "{{" template of
    [] -> Right ""
    x:xs -> (x <>) . T.concat <$> traverse replace xs
  where
    replace part = do
        let (key,end) = T.breakOn "}}" part
        if T.null end then Left "Unclosed template field" else pure ()
        value <- maybe (Left ("Unknown template field: " <> key)) Right (Map.lookup key fields)
        pure (escape value <> T.drop 2 end)

at :: IR m -> Text -> Result (IR m)
at obj path = foldl step (Right obj) (T.splitOn "." path)
  where
    step val key = val >>= maybe (Left ("Missing project field: " <> path)) Right . objectLookup key

rows :: IR m -> Text -> Result [IR m]
rows obj path = at obj path >>= \case
    List xs -> Right xs
    _ -> Left ("Not a list: " <> path)

field :: IR m -> Text -> Result Text
field obj path = at obj path >>= \case
    String s -> pure s
    Symbol s -> pure s
    Integer n -> pure (T.pack (show n))
    Float v -> pure (number v)
    _ -> Left ("Not a scalar: " <> path)

number :: Double -> Text
number n = T.replace "." "," (maybe txt id (T.stripSuffix ".0" txt))
  where txt = T.pack (showFFloat Nothing n "")

-- Human-readable forms for the typed enums exposed by Glue.
local :: Text -> Text
local x = Map.findWithDefault x x $ Map.fromList
    [("black","Чёрный"),("yellow_green","Жёлто-зелёный"),("brown","Коричневый")
    ,("blue","Синий"),("grey","Серый"),("red","Красный"),("white","Белый")
    ,("green","Зелёный"),("orange","Оранжевый"),("white_orange","Бело-оранжевый")
    ,("white_green","Бело-зелёный"),("white_blue","Бело-синий"),("white_brown","Бело-коричневый")
    ,("top","Сверху"),("bottom","Снизу"),("left","Слева"),("right","Справа")
    ,("concealed","Скрытая прокладка"),("exposed","Открытая прокладка")
    ,("panel","В щите"),("plus_24v","+24 В"),("rs485","RS-485")
    ,("flexible","гибкая"),("rigid","жёсткая"),("corrugated","гофрированная")
    ,("input","вход"),("output","выход"),("tap","отвод")
    ,("breaking_capacity_ka","отключающая способность автомата, кА")]

endpoint :: IR m -> Result Text
endpoint pin = do
    device <- field pin "port.device"
    index <- field pin "port.index"
    kind <- field pin "port.kind"
    name <- field pin "name"
    pure $ case kind of
        "contact" -> device <> ", канал " <> index <> ", " <> local name
        "outgoing" -> device <> ", клемма " <> terminal name
        "distribution" -> device <> ", " <> local name <> " " <> index
        _ -> device <> " · " <> name

terminal :: Text -> Text
terminal t = maybe t id (T.stripPrefix "terminal_" t)

coreFields :: IR m -> Result [(Text,Text)]
coreFields core = do
    role <- field core "role"
    color <- field core "color"
    idx <- field core "link.index"
    loadPin <- field core "load_pin"
    src <- at core "link.from" >>= endpoint
    dst <- at core "link.to" >>= endpoint
    bus <- field core "link.to.port.device"
    pure [(role <> "." <> k,v) | (k,v) <- [("role",role),("index",idx),("color",local color)
                                         ,("from",src <> " · кл. " <> loadPin),("to",dst),("bus",bus)]]

isRelay12 :: Fields -> Bool
isRelay12 f = Map.member "inputPin" f && get f "channels" == "12"

vendorName :: IR m -> Result Text
vendorName obj = at obj "vendor" >>= \case
    Symbol "unknown" -> pure ""
    String name -> pure name
    _ -> Left "Expected equipment vendor"

modelTitle :: IR m -> Result Text
modelTitle obj = do
    vendor <- vendorName obj
    name <- field obj "name"
    pure (T.unwords (filter (not . T.null) [vendor,name]))

decodeLine :: IR m -> Result Fields
decodeLine line = do
    let f = field line
        contactAt name = at line name >>= endpoint
        select name x = (name,) <$> f x
        format name fn x = (name,) . fn <$> f x
    model <- at line "single_line.channel.module.model" >>= modelTitle
    breakerModel <- at line "single_line.protection.model" >>= modelTitle
    channels <- f "single_line.channel.module.model.channels"
    corePairs <- rows line "journal.cores" >>= traverse coreFields
    contacts <- rows line "contact_pair" >>= \case
        [] -> pure []
        [pair] -> do
            input <- field pair "input"
            output <- field pair "output"
            pure [("inputPin",input),("outputPin",output)]
        _ -> Left "Duplicate physical channel"
    let addPin key x = case lookup key contacts of
            Nothing -> x
            Just n -> x <> " · кл. " <> n
        cores = [(k,if k == "L.to" then addPin "outputPin" x else x) | (k,x) <- concat corePairs]
    load <- at line "single_line.load"
    reference <- case objectLookup "drawing_current_a" load of
        Just _ -> field load "drawing_current_a"
        Nothing -> pure ""
    let conduit row = do
            name <- field row "designation"
            kind <- field row "kind"
            len <- field row "length_m"
            pure (name <> " (" <> local kind <> ") · " <> len <> " м")
    pipes <- rows line "journal.route.conduits" >>= traverse conduit
    power <- at line "single_line.load.rated_power_w" >>= \case
        Float n -> pure n
        _ -> Left "Expected numeric load power"
    relay <- f "single_line.channel.module.id"
    ch <- f "single_line.channel.index"
    curve <- T.toUpper <$> f "single_line.protection.model.curve"
    rating <- f "single_line.protection.model.rated_current_a"
    wireSpec <- at line "panel_wire.run.spec"
    wireCores <- case objectLookup "cores" wireSpec of
        Just _ -> (<> "×") <$> field wireSpec "cores"
        Nothing -> pure ""
    src <- contactAt "panel_wire.connection.from"
    dst <- contactAt "panel_wire.connection.to"
    values <- sequence
        [select "room" "journal.origin.room.name",select "loadName" "journal.origin.name"
        ,select "panelRoom" "journal.destination.room.name",select "panel" "journal.destination.id"
        ,select "load" "single_line.load.id",select "voltage" "single_line.load.supply.voltage_v"
        ,format "supply" T.toUpper "single_line.load.supply.kind"
        ,select "cable" "journal.run.id",select "length" "journal.route.length_m"
        ,format "entry" local "journal.route.entry",format "installMode" local "journal.run.installation"
        ,select "family" "journal.run.spec.family.name",select "area" "journal.run.spec.area_mm2"
        ,select "cores" "journal.run.spec.cores"
        ,select "wire" "panel_wire.run.id",select "wireLen" "panel_wire.route.length_m"
        ,select "wireArea" "panel_wire.run.area_mm2",select "wireType" "panel_wire.run.spec.name"
        ,format "wireColor" local "panel_wire.route.color"
        ,select "cable.start" "labels.cable.start",select "cable.end" "labels.cable.end"
        ,select "wire.start" "labels.jumper.start",select "wire.end" "labels.jumper.end"
        ,select "breaker" "single_line.protection.id"
        ,select "poles" "single_line.protection.model.poles"
        ,format "terminal" terminal "panel_wire.connection.from.name"
        ,select "contactA" "single_line.channel.module.model.max_current_a"
        ,select "dcV" "single_line.channel.module.model.power_supply.voltage_v"
        ,format "dcKind" T.toUpper "single_line.channel.module.model.power_supply.kind"
        ,format "plus" local "single_line.channel.module.model.power.first"
        ,select "gnd" "single_line.channel.module.model.power.second"
        ,format "busType" local "single_line.channel.module.model.control.kind"
        ,select "busA" "single_line.channel.module.model.control.first"
        ,select "busB" "single_line.channel.module.model.control.second"]
    let meta = [("drawingCurrent",reference),("conduit",if null pipes then "—" else T.intercalate ", " pipes)
               ,("kw",number (power / 1000)),("watts",number power),("relay",relay),("relayModel",model),("breakerModel",breakerModel)
               ,("channels",channels),("channel",ch),("port",relay <> "." <> ch)
               ,("rating",curve <> rating),("current",rating)
               ,("wireCores",wireCores),("wireFrom",src),("wireTo",addPin "inputPin" dst)]
    pure (Map.fromList (meta ++ values ++ contacts ++ cores))

textValue :: IR m -> Result Text
textValue (String s) = Right s
textValue _ = Left "Expected device ID"

-- Numbering is supplied by the catalog, including vacant channel pairs.
pinFields :: IR m -> Result Fields
pinFields unit = rows unit "pinout" >>= \case
    [] -> pure Map.empty
    [layout] -> do
        let pair obj = do
                i <- field obj "channel"
                a <- field obj "input"
                b <- field obj "output"
                pure [("input." <> i,a),("output." <> i,b)]
        pairs <- rows layout "pairs" >>= traverse pair
        aux <- traverse (\k -> ("rss." <> k,) <$> field layout ("aux." <> k))
                        ["name","role","positive","return_pin","a","b"]
        pure (Map.fromList (aux ++ concat pairs))
    _ -> Left "Ambiguous relay terminal map"

-- Keep both the cable core indices and their physical pairs. Never infer the
-- far terminal from a line crossing in the drawing.
auxFields :: IR m -> Result Fields
auxFields unit = rows unit "auxiliary" >>= \case
    [] -> pure Map.empty
    [item] -> do
        link <- at item "connection"
        let f = field link
        source <- f "source.id"
        bus <- f "bus.id"
        cable <- f "bus.cable.id"
        category <- f "bus.cable.spec.category"
        positive <- f "positive"
        negative <- f "negative"
        cores <- rows link "bus.cable.spec.cores"
        let core obj = do
                i <- field obj "index"
                color <- field obj "color"
                pair <- field obj "pair"
                pure [("color." <> i,color),("pair." <> i,pair)]
        colors <- Map.fromList . concat <$> traverse core cores
        let signal k = do
                index <- f ("bus." <> k <> ".core")
                remote <- f ("bus." <> k <> ".remote")
                pure [(k <> ".index",index), (k <> ".remote",bus <> "." <> remote)
                     ,(k <> ".color",get colors ("color." <> index))]
        signals <- traverse signal ["a","b"]
        split <- at item "split_pair" >>= \case
            Bool True -> pure "yes"
            Bool False -> pure "no"
            _ -> Left "Missing pair assignment"
        pure $ Map.union colors $ Map.fromList $
            [("source",source),("dcPlus",source <> "+"),("dcMinus",source <> "−")
            ,("positive.color",positive),("negative.color",negative),("bus",bus)
            ,("dataCable",cable),("category",category),("split",split)
            ,("dataCores",num (length cores))] ++ concat signals
    _ -> Left "Duplicate module connections"

decodeBoard :: Map.Map Text Fields -> IR m -> Result Board
decodeBoard byLoad group = do
    let resolve ref = do
            key <- textValue ref
            maybe (Left ("Unresolved load: " <> key)) pure (Map.lookup key byLoad)
        members row = rows row "loads" >>= traverse resolve
        channel row = do
            n <- field row "index" >>= maybe (Left "Invalid channel index") pure . readMaybe . T.unpack
            assigned <- members row >>= \case
                [] -> pure Nothing
                [x] | get x "channel" == num n -> pure (Just x)
                _ -> Left "Inconsistent relay assignment"
            pure (n,assigned)
        device row = do
            representative <- members row >>= nonempty
            pins <- rows row "channels" >>= traverse channel
            layout <- pinFields row
            aux <- auxFields row
            pure (Device (Map.unions [layout,aux,representative]) pins)
        nonempty (x:_) = pure x
        nonempty [] = Left "Empty board or relay"
    items <- members group
    first <- nonempty items
    circuits <- rows group "protection" >>= traverse members
    devices <- rows group "modules" >>= traverse device
    unless (all (not . null) circuits && length (concat circuits)==length items)
        (Left "Incomplete circuit group")
    pure (Board first items circuits devices)

decodeSection :: IR m -> Result (Text,[[Text]])
decodeSection section = do
    key <- field section "section"
    contents <- rows section "items" >>= traverse item
    let title = case key of
            "panels" -> "Щитовое оборудование"
            "equipment" -> "Электрооборудование в щитах"
            "field" -> "Полевое оборудование"
            _ -> key
    pure (title, zipWith (\i cells -> num i : cells) [1::Int ..] contents)
  where
    item row = do
        kind <- field row "kind"
        name <- field row "name"
        article <- field row "article"
        vendor <- vendorName row
        supplier <- field row "supplier"
        qty <- field row "quantity"
        ids <- rows row "ids" >>= traverse textValue
        let label = case kind of
                "dc_source" -> "Источник питания " <> name <> " В DC"
                "neutral" -> "Нулевая шина"
                "earth" -> "Шина заземления"
                "automation" -> "Релейный модуль " <> name
                "protection" -> "Автомат " <> name
                _ -> name
        pure [label,article,vendor,supplier,if kind=="lighting" then "группа" else "шт.",qty,"",T.intercalate ", " ids]

decode :: IR m -> Result Bundle
decode project = do
    validation <- at project "validation"
    case renderReport validation of
        Just (False, description) -> Left description
        Nothing -> Left "Invalid Studio validation result"
        _ -> pure ()
    let flag key = at project ("options." <> key) >>= \case
            Bool b -> Right b
            _ -> Left ("Invalid report option " <> key)
        missing row = do
            device <- field row "subject"
            key <- field row "field"
            pure (device <> " — " <> local key)
    gaps <- rows validation "missing" >>= traverse missing
    options <- Options <$> flag "marking" <*> flag "ports" <*> flag "loads"
    items <- rows project "lines" >>= traverse decodeLine
    let byLoad = Map.fromList [(get row "load",row) | row <- items]
    boards <- rows project "panels" >>= traverse (decodeBoard byLoad)
    sections <- rows project "specification" >>= traverse decodeSection
    unless (not (null items) && Map.size byLoad == length items && not (null boards))
        (Left "Empty project or duplicate load")
    pure (Bundle boards sections options gaps)
