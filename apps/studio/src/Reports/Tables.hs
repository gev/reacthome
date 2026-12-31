-- | Real table cells with repeated headers. A row is indivisible, and includes
-- an allowance for wrapped text. Sizes below use the 1680-unit sheet grid.
module Reports.Tables (wiring, auxiliarySheets, specification, summaries, contactSheets) where

import Data.List (groupBy)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Reports.Data
import Reports.Page

data Block = Block
    { caption :: Text, hint :: Text, widths :: [Int], header :: Text
    , headerRows :: Int, band :: Text, left :: [Int], records :: [[Text]] }

cell :: Text -> Text
cell s = escape (if T.null s then "—" else s)

row :: Text -> Text
row s = "<tr>" <> s <> "</tr>"

headings :: [Text] -> Text
headings = row . T.concat . map (\s -> "<th>" <> cell s <> "</th>")

simple :: Text -> Text -> [Int] -> [Text] -> [[Text]] -> Block
simple name sub ws hs = Block name sub ws (headings hs) 1 "" []

-- Column widths are per mille, independent of printer resolution.
height :: Block -> [Text] -> Int
height b vals = 15 + 23 * maximum (1:zipWith linesFor (widths b) vals)
  where
    linesFor w val = let chars = max 1 ((w*1560 `div` 1000 - 20) `div` 12)
                     in max 1 ((T.length val + chars - 1) `div` chars)

-- Adjacent sections of one form share the column header. A page break
-- always starts a new table, including the current section's title.
sameForm :: Block -> Block -> Bool
sameForm x y = not (T.null (band x)) && caption x == caption y && header x == header y

render :: [Block] -> Text
render = T.concat . map table . groupBy sameForm . reverse
  where
    table [] = ""
    table sections@(b:_) = T.concat
        [ "<section><div class=\"subhead\"><h3>",escape (caption b),"</h3><span>",escape (hint b),"</span></div>"
        , "<table aria-label=\"",escape (caption b),"\"><colgroup>"
        , T.concat ["<col style=\"width:" <> num (w `div` 10) <> "." <> num (w `mod` 10) <> "%\">" | w <- widths b]
        , "</colgroup><thead>",header b,"</thead>",T.concat (map section sections),"</table></section>" ]
    section b = T.concat
        [ "<tbody>"
        , if T.null (band b) then "" else row ("<th scope=\"rowgroup\" class=\"band\" colspan=\"" <> num (length (widths b)) <> "\">" <> escape (band b) <> "</th>")
        , T.concat (map (cells b) (records b)),"</tbody>" ]
    cells b vals = row $ T.concat $ zipWith (td b) [0..] vals
    td b n x = (if n `elem` left b then "<td class=\"left\">" else "<td>") <> cell x <> "</td>"

-- Start a fresh table fragment with the same caption and thead on overflow.
-- Never emit an orphan section title or a page with no data.
paginate :: [Block] -> [Text]
paginate = pack 872 []
  where
    pack _ acc [] = [render acc | not (null acc)]
    pack available acc (b:bs)
        | null (records b) = pack available acc bs
        | not (null acc) && (null fits || tooSmall) =
            render acc : pack 872 [] (b:bs)
        | otherwise =
            let n = max 1 (length fits)
                (now,later) = splitAt n (records b)
                chunk = b{records=now}
                used = fixed + sum (map (height b) now)
                resume = b{records=later}
            in if null later then pack (available-used) (chunk:acc) bs
               else render (chunk:acc) : pack 872 [] (resume:bs)
      where
        continuation = case acc of
            previous:_ -> sameForm previous b
            [] -> False
        headerCost = 66 + 55 * headerRows b
                   + 28 * (T.length (caption b) `div` 48 + T.length (hint b) `div` 48)
        fixed = (if continuation then 0 else headerCost) + (if T.null (band b) then 0 else 44)
        costs = scanl (+) fixed (map (height b) (records b))
        fits = takeWhile (<=available) (drop 1 costs)
        tooSmall = length fits < length (records b) && last costs + (if continuation then headerCost else 0) <= 872

printBlocks :: Text -> Text -> Text -> [Block] -> [Page]
printBlocks title sub src forms =
    let pages = paginate forms
        suffix n = if length pages == 1 then "" else "　·　" <> num n <> " / " <> num (length pages)
    in zipWith (\i -> paper title (sub <> suffix i) src) [1::Int ..] pages

wiring :: Board -> [Page]
wiring (Board first items _ devices) =
    printBlocks "Кабельный журнал и соединения" (panelTitle first) "Прокладка и соединения"
        (journal : communication : map cores items ++ [jumpers])
  where
    dataModules = [f | Device f _ <- devices, Map.member "dataCable" f]
    communication = journal
        { band = "Прокладка кабелей связи"
        , records = [["",v "panelRoom",v "relay" <> " · " <> v "rss.name","",v "bus",v "category"
                     ,"","","",v "dataCable" <> " · " <> v "dataCores" <> " жил"]
                    | item <- dataModules, let v = get item] }
    journal = Block "Кабельный журнал" ("Кабелей　" <> num (length items + length dataModules))
        [101,94,119,95,101,108,90,75,95,122]
        (row ("<th rowspan=\"2\">Маркировка кабеля</th><th colspan=\"2\">Откуда идёт</th>"
            <> "<th colspan=\"2\">Куда идёт</th><th colspan=\"3\">Кабель</th>"
            <> "<th rowspan=\"2\">Ввод в щит</th><th rowspan=\"2\">Примечание</th>")
            <> headings ["Помещение","Оборудование, шкаф, щит","Помещение","Оборудование, шкаф, щит","Марка","Сечение, мм²","Длина, м"])
        2 "Прокладка кабелей освещения" []
        [[v "cable.start",v "room",v "loadName" <> " " <> v "load",v "panelRoom",v "panel",v "family"
         ,v "cores" <> "×" <> v "area",v "length",v "entry",v "conduit"] | item <- items, let v=get item]
    cores item =
        let v = get item
            info = T.intercalate "　·　" [v "family",v "cores" <> "×" <> v "area" <> " мм²",v "installMode",v "length" <> " м"]
        in simple ("Подключения жил кабеля " <> v "cable") info [198,120,280,402]
            ["Цвет жилы","Номер жилы","Начальный контакт","Конечный контакт"]
            [[v (role <> "." <> key) | key <- ["color","index","from","to"]] | role <- ["L","N","PE"]]
    jumpers = Block "Коммутации в щите" ("Проводов　" <> num (length items))
        [135,97,128,95,90,240,215]
        (row ("<th rowspan=\"2\">Маркировка</th><th colspan=\"4\">Провод</th>"
            <> "<th rowspan=\"2\">Откуда</th><th rowspan=\"2\">Куда</th>")
            <> headings ["Марка","Сечение, мм²","Цвет","Длина, м"])
        2 "" [] [[get item k | k<-["wire.start","wireType","wireArea","wireColor","wireLen","wireFrom","wireTo"]] | item <- items]

specification :: [(Text,[[Text]])] -> [Text] -> [Page]
specification sections gaps =
    printBlocks "Спецификация оборудования" "По всему проекту" "Один установленный аппарат учитывается один раз"
        (blocks ++ missing)
  where
    blocks = [(simple "Оборудование и материалы" "" [39,232,111,102,108,94,64,92,158]
               ["№","Наименование","Артикул","Вендор","Поставщик","Единица измерения","Кол-во","Масса 1 ед., кг","Примечание"] rs){left=[1],band=num n <> ". " <> title}
             | (n,(title,rs))<-zip [1::Int ..] sections]
    missing = [simple "Недостающие параметры" "" [1000] ["Требуется уточнение"] (map (:[]) gaps) | not (null gaps)]

summaries :: Options -> Board -> [Page]
summaries opts (Board first items _ _) =
    printBlocks heading (panelTitle first) "По результатам проверки проекта"
        ([labels | marking opts] ++ [loadList | loads opts])
  where
    heading | marking opts && loads opts = "Маркировка и нагрузки"
            | marking opts = "Маркировка"
            | otherwise = "Нагрузки"
    labels = simple "Маркировка" "" [105,155,205,205,160,170]
        ["Код","Вид","Начало","Конец","Длина, м","Сечение, мм²"]
        (concat [[ [v "cable","Кабель",v "cable.start",v "cable.end",v "length",v "cores" <> "×" <> v "area"]
                 , [v "wire","Провод",v "wire.start",v "wire.end",v "wireLen",v "wireArea"] ]
                 | item <- items, let v=get item])
    loadList = simple "Нагрузки" "" [98,180,185,120,107,105,110,95]
        ["Группа","Помещение","Наименование","Канал","Автомат","Кабель","Рн, кВт","U, В"]
        [[get item k | k<-["load","room","loadName","port","breaker","cable","kw","voltage"]] | item<-items]

contactSheets :: Device -> [Page]
contactSheets (Device f pins) =
    printBlocks "Порты и контакты" (v "relay" <> "　/　" <> v "relayModel" <> "　/　" <> v "panel")
        "Незаполненные соединения обозначены прочерком" [channelRows,other]
  where
    v = get f
    channelRows = simple "Релейные контакты" ("Каналов　" <> v "channels") [110,113,139,201,110,156,171]
        ["Канал","Вход, кл.","Провод","Откуда","Выход, кл.","Кабель","Куда"]
        [[v "relay" <> "." <> num i, v ("input." <> num i),ref "wire",ref "wireFrom"
         ,v ("output." <> num i),ref "cable",ref "L.from"]
        | (i,link)<-pins, let ref key = maybe "" (\obj -> get obj key) link]
    other = simple "Питание и связь" (Map.findWithDefault "" "rss.role" f)
        [171,109,142,195,193,190] ["Порт","Клемма","Контакт","Назначение","Проводник","Соединение"]
        [[auxPort,v "rss.positive",v "plus",v "dcV" <> " В " <> v "dcKind",local (v "positive.color"),v "dcPlus"]
        ,[auxPort,v "rss.return_pin",v "gnd","Общий",local (v "negative.color"),v "dcMinus"]
        ,[busPort,v "rss.a",v "busA",v "busType",core "a",v "a.remote"]
        ,[busPort,v "rss.b",v "busB",v "busType",core "b",v "b.remote"]]
    auxPort = Map.findWithDefault "Питание" "rss.name" f
    busPort = Map.findWithDefault (v "busType") "rss.name" f
    core key | Map.member "dataCable" f = v "dataCable" <> " · " <> v (key <> ".index")
             | otherwise = ""

-- One cable per journal entry. Unassigned cores stay visible in the cable
-- table, including their colour and physical pair from the wiring catalog.
auxiliarySheets :: Board -> [Page]
auxiliarySheets (Board first _ _ devices) =
    printBlocks "Питание и связь" (panelTitle first) "Цепи постоянного тока и линии управления"
        (concat [forms f | Device f _ <- devices, Map.member "dataCable" f])
  where
    forms f =
        let v = get f
            pin k = v "relay" <> ", " <> v "rss.name" <> ", кл. " <> v ("rss." <> k)
            supply = v "source" <> "　·　" <> v "dcV" <> " В " <> v "dcKind"
            unit = v "relay" <> "　/　" <> v "rss.name"
            power = simple ("Питание " <> unit) supply [154,181,160,262,243]
                ["Источник","Полярность","Цвет","Клемма модуля","Контакт"]
                [[v "dcPlus","Плюс",local (v "positive.color"),pin "positive",v "plus"]
                ,[v "dcMinus","Минус",local (v "negative.color"),pin "return_pin",v "gnd"]]
            core n =
                let key | n == v "a.index" = Just ("a","busA")
                        | n == v "b.index" = Just ("b","busB")
                        | otherwise = Nothing
                    (src,dst) = case key of
                        Just (k,name) -> (pin k <> " · " <> v name,v (k <> ".remote"))
                        Nothing -> ("","")
                in [local (v ("color." <> n)),n,v ("pair." <> n),src,dst]
            colors = simple ("Подключения жил кабеля " <> v "dataCable")
                (v "rss.role" <> "　·　Витая пара " <> v "category" <> "　·　" <> v "bus") [218,117,105,334,226]
                ["Цвет жилы","Номер жилы","Пара","Клемма модуля","Конец линии"]
                [core (num n) | n <- [1..Map.size (Map.filterWithKey (\k _ -> "color." `T.isPrefixOf` k) f)]]
            warning = simple "Для сверки" "" [1000] ["Назначение жил в проекте"]
                [[v "dataCable" <> " · A и B назначены на жилы " <> v "a.index" <> " и " <>
                  v "b.index" <> " из разных витых пар. Требуется сверка."]]
        in [power,colors] ++ [warning | v "split" == "yes"]
