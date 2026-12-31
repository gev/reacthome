-- | Layout only. The order of panels, protection groups and channels is from Glue.
module Reports.Diagrams (overview, singleLines, relaySheet) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Reports.Data
import Reports.Page
import Text.Read (readMaybe)

ink, green, muted, rule :: Text
ink="#112c3b"
green="#006c63"
muted="#506876"
rule="#aec1c7"

type X = Int

rect :: X -> X -> X -> X -> Text -> Text -> Text
rect x y w h bg edge = T.concat ["<rect x=\"",num x,"\" y=\"",num y,"\" width=\"",num w,
    "\" height=\"",num h,"\" fill=\"",bg,"\" stroke=\"",edge,"\" stroke-width=\"1.4\"/>"]

segment :: X -> X -> X -> X -> Text -> Text
segment x y u v color = T.concat ["<path d=\"M",num x," ",num y,"L",num u," ",num v,
    "\" stroke=\"",color,"\" stroke-width=\"2.5\" fill=\"none\"/>"]

label :: Text -> X -> X -> Int -> Text -> Text -> Text
label align x y size color value = T.concat
    ["<text x=\"",num x,"\" y=\"",num y,"\" font-size=\"",num size,"\" text-anchor=\"",align,
     "\" fill=\"",color,"\" font-weight=\"",if color==muted then "400" else "700","\">",escape value,"</text>"]

mid, start :: X -> X -> Int -> Text -> Text -> Text
mid=label "middle"
start=label "start"

dot :: X -> X -> Text
dot x y = "<circle cx=\""<>num x<>"\" cy=\""<>num y<>"\" r=\"4\" fill=\"#112c3b\"/>"

diagram :: Text -> Text -> Text -> Text -> (Int -> Text) -> Page
diagram title sub cls controls body = Page (title <> " · " <> sub) $ \n total ->
    let prefix = "p" <> num n <> "-"
    in pure $ T.concat
      [ "<article id=\"sheet-",num n,"\" class=\"",cls,"\">",T.replace "@prefix@" prefix controls
      , "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"1680\" height=\"1188\" viewBox=\"0 0 1680 1188\" role=\"img\" font-family=\"Arial, Helvetica, sans-serif\">"
      , "<title>",escape (title <> " · " <> sub),"</title>",rect 0 0 1680 1188 "white" "none"
      , rect 60 43 13 16 green "none",start 86 58 19 green "STUDIO　/　ПРОЕКТ ОСВЕЩЕНИЯ"
      , label "end" 1620 58 18 muted (folio n total),start 60 121 41 ink title
      , label "end" 1620 119 21 muted (short 47 sub),segment 60 148 1620 148 ink
      , body n,segment 60 1106 1620 1106 ink
      , start 60 1144 18 muted (short 80 sub),label "end" 1620 1144 17 "#a04610" "ПРОЕКТ GLUE　·　НЕ ДЛЯ МОНТАЖА"
      , "</svg></article>\n" ]

overview :: Text -> Fields -> Page
overview tpl f
    | not (isRelay12 f) = generic
    | otherwise = Page ("Подключение " <> v "load" <> " · " <> v "room") $ \n total -> do
        ch <- maybe (Left "Invalid channel number") Right (readMaybe (T.unpack (v "channel")) :: Maybe Int)
        let font sz w s = num (min sz (max 10 (w `div` max 1 (T.length s))))
            fields = Map.fromList
                [("number",num n),("total",num total),("uid","p" <> num n <> "-")
                ,("shortRoom",short 29 (v "room")),("shortPanelRoom",short 28 (v "panelRoom"))
                ,("loadFont",font 28 620 (v "loadName")),("mapFont",font 22 357 (v "load" <> " · " <> v "loadName"))
                ,("loadName",short 29 (v "loadName"))
                ,("overviewDx",num (40*((ch-1) `mod` 6))),("overviewPinY",if ch<=6 then "0" else "269")
                ,("upperLeaders",if ch<=6 then "inline" else "none")
                ,("lowerLeaders",if ch>6 then "inline" else "none")]
        fill (Map.union fields f) tpl
  where
    v=get f
    generic = diagram ("Схема подключения " <> v "load") (panelTitle f) "" "" $ \_ ->
        segment 270 445 1410 445 ink <>
        T.concat [rect (x-204) 336 408 218 "#edf5f5" green <> mid x 395 25 green role <>
                  mid x 460 33 ink key <> mid x 515 20 muted (short 32 title)
                 | (x,role,key,title) <- [(275,"Нагрузка",v "load",v "loadName"),(840,"Автоматика",v "port",v "relayModel"),
                                          (1405,"Защита",v "breaker",v "breakerModel")]] <>
        mid 555 419 18 green (v "cable.start") <> mid 1122 419 18 green (v "wire.start") <>
        T.concat [start 85 (681+i*58) 23 ink (v (r<>".from") <> " → " <> v (r<>".to"))
                 |(i,r)<-zip [0..] ["L","N","PE"]] <>
        start 85 855 23 ink (v "wireFrom"<>" → "<>v "wireTo") <>
        start 85 1000 21 muted "Условное изображение. Соединения приведены по проекту."

-- A protection group stays together when it fits. If it spans sheets, only
-- its first fragment draws the device. Further fragments link back to it.
data Group = Group Bool Bool [Fields]

layout :: Int -> [[Fields]] -> [[Group]]
layout capacity = go capacity [] . filter (not . null)
  where
    go _ acc [] = [reverse acc | not (null acc)]
    go remaining acc groups@(xs:rest)
        | length xs <= remaining = go (remaining-length xs) (Group False False xs:acc) rest
        | not (null acc) = reverse acc : go capacity [] groups
        | otherwise = splitLong False xs rest
    splitLong continued xs rest =
        let (here,later) = splitAt capacity xs
            group = Group continued (not (null later)) here
        in if null later then go (capacity-length here) [group] rest
           else [group] : splitLong True later rest

vertical :: X -> X -> Int -> Text -> Text -> Text
vertical x y size color s =
    "<g transform=\"translate(" <> num x <> " " <> num y <> ") rotate(-90)\">" <>
    mid 0 0 size color s <> "</g>"

-- The conductor and the row below share one centre. Only the text inside
-- the two narrow strips rotates. Breaker and contact captions stay upright.
strip :: X -> X -> Int -> Text -> Text
strip x y spanY s =
    let size = max 12 (min 16 (spanY * 10 `div` max 1 (T.length s * 6)))
        width = if T.length s * 8 > spanY
                then " textLength=\"" <> num spanY <> "\" lengthAdjust=\"spacingAndGlyphs\""
                else ""
    in T.concat ["<text transform=\"translate(",num x," ",num y,") rotate(-90)\"",
                 " font-size=\"",num size,"\" text-anchor=\"middle\" fill=\"",ink,"\"",width,">",escape s,"</text>"]

-- A single-pole breaker with the auxiliary strokes of the reference symbol.
-- The two dashed conductors bypass the switched pole.
breakerSymbol :: X -> Fields -> Text
breakerSymbol u item =
    let path d w = "<path d=\"" <> d <> "\" fill=\"none\" stroke=\"" <> ink <>
                   "\" stroke-width=\"" <> w <> "\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
    in "<g transform=\"translate(" <> num u <> " 184)\">" <>
        dot 0 0 <> dot 12 11 <> dot 24 22 <>
        path "M0 0V55 M-6 48L6 39 M-23 55L0 78V118 M-17 61l-6 6 10 10 6-6" "3.6" <>
        path "M12 11V26 M12 36V58 M12 69V83 M24 22V42 M24 53V72L0 96" "2" <>
        start 34 53 19 ink (get item "breaker") <> start 34 78 18 ink (get item "current" <> " А") <>
        "</g>"

-- The left legend and the receiver rows use the same levels on every sheet.
legendGrid :: X -> X -> Int -> Text
legendGrid edge width slots =
    let boundary = 150
        header x y w h = rect x y w h "#f1f5f6" rule
        box y h linesOfText = header 60 y (edge-60) h <>
            captions ((60+edge) `div` 2) (y+h `div` 2) linesOfText
        captions u y names = T.concat
            [mid u (y + 6 + 21*i - 10*(length names-1)) 16 ink name | (i,name) <- zip [0..] names]
        split y h = header 60 y (boundary-60) h <> header boundary y (edge-boundary) h
        conductor y h details = split y h <>
            vertical 100 (y+h `div` 2) 15 ink "Марка и" <>
            vertical 120 (y+h `div` 2) 15 ink "сечение" <>
            captions ((boundary+edge) `div` 2) (y+h `div` 2) details
        receiver (y,h,names) = header boundary y (edge-boundary) h <>
            captions ((boundary+edge) `div` 2) (y+h `div` 2) names <>
            T.concat [rect (edge+i*width) y width h "white" rule | i <- [0..slots-1]]
    in box 161 61 ["Питающая сеть и шины"] <>
       box 222 80 ["Аппарат защиты","Обозначение, Iн, А"] <>
       conductor 302 135 ["Участок сети","Длина провода, м"] <>
       split 437 73 <> captions 105 473 ["Контакт","реле"] <>
       captions ((boundary+edge) `div` 2) 473 ["Модуль и номера","клемм канала"] <>
       conductor 510 205 ["Участок сети","Длина кабеля, м","Обозначение трубы","и длина, м"] <>
       header 60 715 (boundary-60) 348 <> vertical 111 889 18 ink "Электроприёмник" <>
       T.concat (map receiver
          [(715,54,["Обозначение на плане"]),(769,37,["Номер по плану"]),(806,37,["Тип"])
          ,(843,37,["Рн, кВт"]),(880,37,["Iн, А"]),(917,146,["Наименование","электроприёмника"])])

singleLines :: Board -> [Page]
singleLines (Board first boardItems circuits _) = zipWith sheet [1::Int ..] pages
  where
    solo = length boardItems == 1
    pages = layout 7 circuits
    sheet part groups =
        let suffix = if length pages == 1 then "" else "　·　" <> num part <> " / " <> num (length pages)
            items = concat [xs | Group _ _ xs <- groups]
            slots = if solo then 21 else length items
            x0 = 381
            width = (1620 - x0) `div` slots
            x i = x0 + (i + if solo then 6 else 0)*width + width `div` 2
            end = x0 + slots*width
            offsets = scanl (+) 0 [length xs | Group _ _ xs <- groups]
            group sheetNo i (Group prev more xs) = case xs of
                [] -> ""
                a:_ ->
                    let left = x i
                        right = x (i+length xs-1)
                        u = (left+right) `div` 2
                        caption = "← " <> get a "breaker" <> " · лист " <> num (sheetNo-1)
                        from = if prev then mid u 255 17 muted caption <> segment u 268 u 302 ink
                               else breakerSymbol u a
                    in from <> segment left 302 right 302 ink <>
                       (if more then label "end" (right+50) 287 17 green ("К листу "<>num (sheetNo+1)<>" →") else "") <>
                       T.concat [dot (x j) 302 | j <- [i..i+length xs-1], length xs>1]
            axis (i,item) =
                let u = x i
                    v = get item
                    boxText y s = mid u y (max 12 (min 18 ((width-7)*10 `div` max 1 (T.length s*6)))) ink s
                    contact = if Map.member "inputPin" item
                              then v "relay" <> "." <> v "inputPin" <> "/" <> v "outputPin"
                              else v "port"
                    pipe = if T.length (v "conduit") > 25 then "Трубы · см. журнал"
                           else T.replace " · " ", " (v "conduit")
                    cable = v "family" <> " " <> v "cores" <> "×" <> v "area" <> ", " <> v "length" <> " м"
                    currentText = if T.null (v "drawingCurrent") then "—" else v "drawingCurrent" <> "*"
                in segment u 302 u 449 ink <>
                   strip (u-9) 370 124 (v "wireType" <> " " <> v "wireCores" <> v "wireArea") <>
                   strip (u+21) 370 124 (v "wire" <> ", " <> v "wireLen" <> " м") <>
                   "<path transform=\"translate("<>num u<>" 449)\" d=\"M0 0V11 M13 13L0 40V52\" fill=\"none\" stroke=\"#c33a2b\" stroke-width=\"3.4\" stroke-linecap=\"round\"/>" <>
                   start (u+20) 480 (if length items >= 6 then 15 else 19) ink contact <>
                   segment u 501 u 728 ink <>
                   strip (u-9) 612 187 cable <> (if pipe == "—" then "" else strip (u+21) 612 187 pipe) <>
                   "<circle cx=\""<>num u<>"\" cy=\"742\" r=\"14\" fill=\"white\" stroke=\"#c33a2b\" stroke-width=\"3\"/>" <>
                   segment (u-9) 733 (u+9) 751 ink <> segment (u+9) 733 (u-9) 751 ink <>
                   boxText 794 (v "load") <> boxText 831 "—" <> boxText 868 (v "kw") <> boxText 905 currentText <>
                   strip (u-6) 990 132 (v "loadName") <> strip (u+16) 990 132 ("(" <> T.toLower (v "room") <> ")")
            bus y = "<path d=\"M"<>num x0<>" "<>num y<>"H"<>num end<>
                    "\" stroke=\"#193946\" stroke-width=\"2\" stroke-dasharray=\"17 9\"/>"
            supply = get first "voltage" <> " В " <> get first "supply"
            note = if any (not . T.null . flip get "drawingCurrent") items
                   then "* Ток указан по исходному чертежу и требует сверки с мощностью нагрузки."
                   else "Прочерк означает, что значение в проекте не задано."
        in diagram "Однолинейная схема" (panelTitle first <> "　/　" <> supply <> suffix) "single-line" "" $ \sheetNo ->
            legendGrid x0 width slots <> segment x0 184 end 184 ink <> bus (195::Int) <> bus (206::Int) <>
            T.concat (zipWith (group sheetNo) offsets groups) <> T.concat (map axis (zip [0..] items)) <>
            start 60 1091 17 muted note <> label "end" 1620 1091 17 muted "Сечение, мм²"

-- Terminal coordinates are in the same local coordinate system as the
-- housing. The lead, contact circle and number all use one shared centre.
relayContacts :: Fields -> [(Int, Maybe Fields)] -> Text
relayContacts f pins =
    "<g transform=\"translate(135 320) scale(2.34) translate(-218.719 -218.801)\" font-family=\"Arial, Helvetica, sans-serif\">" <>
    T.concat (map channel pins) <> T.concat (map aux auxiliary) <> "</g>"
  where
    v = get f
    color key = case v (key <> ".color") of
        "red" -> "#cd3239"
        "blue" -> "#156bc0"
        "green" -> "#078946"
        "orange" -> "#d67a04"
        "brown" -> "#945120"
        _ -> "#385565"
    group :: Double -> Double -> Text -> Text
    group x y content = "<g transform=\"translate(" <> num x <> " " <> num y <> ")\">" <> content <> "</g>"
    line d stroke w = "<path d=\"" <> d <> "\" fill=\"none\" stroke=\"" <> stroke <>
        "\" stroke-linejoin=\"round\" stroke-linecap=\"round\" stroke-width=\"" <> w <> "\"/>"
    circle = "<circle r=\"2.14\" fill=\"white\" stroke=\"#193946\" stroke-width=\".84\"/>"
    txt x y size col anchor s =
        "<text x=\""<>x<>"\" y=\""<>y<>"\" text-anchor=\""<>anchor<>"\" font-size=\""<>size<>
        "\" fill=\""<>col<>"\" font-weight=\"600\">"<>escape s<>"</text>"
    numberText y = txt "0" y "6.7" "#b7382e" "middle"
    rotated x y a size val = "<g transform=\"translate("<>x<>" "<>y<>") rotate(-90)\">" <>
        txt "0" "0" size ink a val <> "</g>"
    channel (i,link) =
        let upper = i <= 6
            x = 236.059 + 27.84 * fromIntegral ((i-1) `mod` 6)
            y = if upper then 226.24 else 451.09
            wire = if upper then "M0 0V-16" else "M0 0V16"
            end = if upper then "-19" else "19"
            side = if upper then "start" else "end"
            single = upper && length [() | (_,Just _) <- pins] == 1
            leader key inkColor obj =
                let mark = get obj key
                    len = if T.length mark <= 9 then "6.4" else "5.2"
                in line wire inkColor "1.25" <> rotated "2.1" end side len (short 12 mark)
            -- With a single occupied upper channel there is room to show
            -- the lamp and its two bus leads as in the original diagram.
            -- Only the phase reaches the relay. Keep both bus leads and
            -- their captions clear of the terminal blocks below the lamp.
            loadIcon obj =
                let rise = 41 :: Double
                in line ("M12.39 0V-" <> num (rise - 10)) "#9f6413" "1.2" <>
                   group 23 (-rise) (
                       line "M-10.61 10L0 0" "#9f6413" "1.2" <>
                       line "M0 0V18" "#156bc0" "1.1" <>
                       line "M0 0L7 7V18" "#078946" "1.1" <>
                       "<circle cy=\"-6\" r=\"6\" stroke=\"#156bc0\" stroke-width=\".9\" fill=\"white\"/>" <>
                       line "M-4-10L4-2 M4-10L-4-2" "#c33a2b" ".7" <>
                       txt "11" "-4" "7.4" ink "start" (get obj "load") <>
                       txt "11" "6" "5.9" muted "start" (get obj "cable.end") <>
                       txt "-3.5" "16" "5.3" "#156bc0" "middle" "N" <>
                       txt "9" "16" "5.3" "#078946" "start" "PE")
            leads = case link of
                Nothing -> ""
                Just obj | single ->
                    line "M0 0V-21H-45" "#9f6413" "1.2" <>
                    txt "-45" "-25" "7.4" ink "start" (get obj "breaker") <>
                    txt "-45" "-12" "5.9" muted "start" (get obj "wire.start") <> loadIcon obj
                Just obj -> leader "wire.start" "#9f6413" obj <>
                            group 12.39 0 (leader "cable.end" green obj)
            pin key = circle <> numberText (if upper then "10.8" else "-4.4") (v (key <> "." <> num i))
        in group x y (leads <> pin "input" <> group 12.39 0 (pin "output"))
    auxiliary = [("positive",426.10,T.replace " В" "" (v "plus"),"dcPlus")
                ,("return_pin",438.49,v "gnd","dcMinus")
                ,("a",450.88,v "busA","a.remote"),("b",463.27,v "busB","b.remote")]
    aux (key,x,labelText,destination) =
        let crossed = Map.member "bus" f && v "a.remote" == v "bus" <> "." <> v "busB"
            (dx,d) = case key of
                "a" | crossed -> (12.39, "M0 0V16L12.39 32V62")
                "b" | crossed -> (-12.39, "M0 0V16L-12.39 32V62")
                _ -> (0, "M0 0V62")
            stroke = color (if key=="return_pin" then "negative" else key)
            lead | not (Map.member destination f) = ""
                 | otherwise = (if key=="b" && crossed then line "M-2 18.583L-10.39 29.417" "white" "3" else "") <>
                    line d stroke "1.15" <> group dx 0 (rotated "-2" "61" "start" "5.9" (v destination))
        in group x 451.09 (lead <> circle <> numberText "-4.4" (v ("rss." <> key)) <>
            rotated "1.7" "-15.2" "middle" "4.7" labelText)

relaySheet :: Text -> Device -> Result [Page]
relaySheet tpl (Device first pins)
    | not (isRelay12 first) = pure []
    | otherwise = do
        body <- fill first tpl
        let relay = get first "relay"
            title = relay <> "　/　" <> get first "relayModel" <> "　/　" <> get first "panel"
            controls = "<div class=\"relay-mode\" role=\"group\" aria-label=\"Вид модуля\">" <>
                "<button type=\"button\" data-face=\"colour\" aria-pressed=\"true\" aria-controls=\"@prefix@colour\">В цвете</button>" <>
                "<button type=\"button\" data-face=\"outline\" aria-pressed=\"false\" aria-controls=\"@prefix@outline\">Контур</button></div>"
            image = "<g transform=\"translate(909 254) scale(3.6662) translate(-551.602 -262.059)\">" <>
                "<use id=\"@prefix@colour\" href=\"#face-colour\"/><use id=\"@prefix@outline\" href=\"#face-outline\" display=\"none\"/></g>"
            used = length [()|(_, Just _) <- pins]
            heading = start 62 183 23 green ("Подключения　·　"<>num used<>" из "<>get first "channels") <>
                      start 884 192 24 green "Вид спереди"
            legend = rect 60 1025 1560 62 "#e7f4f0" "none" <>
                start 76 1064 19 green "Вход　·　от автомата" <> start 414 1064 19 green "Выход　·　к нагрузке" <>
                start 887 1064 19 ink ("Питание　" <> get first "dcV" <> " В " <> get first "dcKind"<>
                    "　　　Связь　" <> get first "busType" <> "　　　Контакт　" <> get first "contactA" <> " А")
            extra = start 897 892 22 green (get first "rss.name" <> "　·　" <> get first "rss.role") <>
                    start 897 941 21 ink (get first "plus" <> "　/　" <> get first "gnd" <> "　　　" <> get first "busA" <> "　/　" <> get first "busB") <>
                    (if Map.member "dataCable" first then start 897 983 19 muted
                        (get first "source" <> "　·　" <> get first "dcV" <> " В DC　　　" <>
                         get first "bus" <> "　·　" <> get first "dataCable" <> "　" <> get first "category") else "")
            content n = heading <> body <> relayContacts first pins <> extra <> legend <>
                        T.replace "@prefix@" ("p"<>num n<>"-") image
        pure [diagram "Подключение модуля" title "relay-sheet" controls content]
