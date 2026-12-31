-- | Integration tests at the Glue and Haskell boundary. Keep the report oracle independent of
-- the production formatter and the failure-list checks in Glue.
module Main (main) where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval)
import Glue.IR (IR (Integer, List, String, Symbol), objectLookup)
import HtmlReport (renderHtml)
import Paths_studio (getDataFileName)
import Data.Text.IO qualified as TextIO
import Lighting (runLighting, runConnections, runQuery)
import Report (renderReport, renderQuery)
import Reports.Data qualified as ReportData
import System.Exit (exitFailure)

-- | Require at least one renderer fixture, exercise every row and then evaluate the domain tests
-- in a separate Glue runtime. Only an empty list of failed assertions represents success. A
-- changed fixture shape fails explicitly rather than silently skipping the checks.
main :: IO ()
main = do
    -- Load the synthetic renderer inputs first. Empty fixtures should be visible as a test
    -- setup error.
    cases <- runLighting "tests/lighting/report_cases.glue"
    case cases of
        List rows@(_ : _) -> mapM_ checkReport rows
        _ -> fail "Expected nonempty report cases"
    -- Filtering the table by run must preserve the original core order and
    -- endpoints. Check the command entry and the renderer together.
    List links <- runConnections
    List cores <- runQuery "wire" "C1"
    unless (cores == take 3 links && length cores == 3) (fail "Unexpected cable rows")
    List paths <- runQuery "trace" "W1"
    unless ("L1" `T.isInfixOf` renderQuery "trace" paths) (fail "Missing load on jumper trace")
    List matches <- runQuery "load" "L1"
    unless (renderQuery "load" matches == "Группа L1 · реле A1.1 · автомат QF1\n")
        (fail "Unexpected branch summary")
    -- Each example must display the result of the corresponding live lookup.
    entry <- runLighting "main.glue"
    Just (List questions) <- pure (objectLookup "questions" entry)
    Just (ok, output) <- pure (renderReport entry)
    unless (ok && length questions == 6 && renderQuery "wire" links `T.isInfixOf` output)
        (fail "Incomplete default report")
    let examples = drop 1 (T.splitOn "\n\n" (snd (T.breakOn "Вопросы и ответы" output)))
    unless (length examples == length questions) (fail "Expected one answer per question")
    mapM_ checkAnswer (zip examples questions)
    checkInstallation
    -- The regression module imports the project explicitly. Its exported list contains only
    -- failed comparisons.
    result <- runLighting "tests/lighting/tests.glue"
    case result of
        List [] -> putStrLn "OK"
        List failures -> mapM_ print failures >> exitFailure
        _ -> fail ("Expected a list of test failures, got " ++ show result)

-- | A change to a project tag must affect the question and its computed answer together.
checkAnswer :: (Text, IR Eval) -> IO ()
checkAnswer (example, item) = do
    Just (Symbol command) <- pure (objectLookup "command" item)
    Just (String tag) <- pure (objectLookup "tag" item)
    List expected <- runQuery command tag
    Just (List actual) <- pure (objectLookup "answers" item)
    case T.lines example of
        prompt : answer : _ | tag `T.isInfixOf` prompt, "?" `T.isSuffixOf` prompt,
            actual == expected, not (T.null (T.strip answer)) -> pure ()
        _ -> fail ("Incorrect question or answer for " ++ T.unpack tag)

-- | Build the expected complete output from the original synthetic branch and marking policy. The
-- valid case must show the correct conductor associations, sleeve strings and ordered terminal
-- pairs. The broken case must report the missing wire, retain the catalog gap and suppress
-- printable marks. Neither expected value is extracted from the rendered output.
checkReport :: IR m -> IO ()
checkReport sample = do
    -- Select a top-level report in the fixture. The original path and the two results are
    -- siblings.
    let at = flip objectLookup
        -- Follow a nested record path. A missing intermediate field short-circuits the
        -- remaining lookups.
        value keys = foldl (>>=) (Just sample) (map objectLookup keys)
        -- Read device identifiers, enum names and integers from the original input path. An
        -- invalid fixture should fail rather than supply a placeholder.
        text keys = case value ("path" : keys) of
            Just (String s) -> s
            Just (Integer n) -> T.pack (show n)
            Just (Symbol s) -> s
            _ -> error ("Missing fixture field: " ++ show keys)
        -- The lighting group supplies the device name common to the three cable rows.
        load = text ["load", "id"]
        -- Use the installed module tag, independent of the relay family name.
        unit = text ["channel", "module", "id"]
        -- The selected channel appears in the endpoint sleeve and in two contact descriptions.
        channel = text ["channel", "index"]
        -- Use one device ID for the protection terminal and the missing catalog field.
        breaker = text ["breaker", "id"]
        -- Identify the multicore run independently of its printed sleeve.
        cable = text ["cable", "id"]
        -- The wire ID is also the subject of the missing-jumper violation.
        wire = text ["jumper", "id"]
        -- The project supply determines the number displayed on the load port.
        voltage = text ["load", "supply", "voltage_v"]
        -- Read the fixture model’s outgoing terminal and remove its symbolic prefix. This input
        -- is varied separately from the relay channel.
        terminal = T.drop (T.length "terminal_") (text ["breaker", "model", "outgoing", "terminal"])
        -- Compose the endpoint address directly from the selected device and channel.
        port = unit <> "." <> channel
        -- Compute the expected pair from the input policy without invoking the production label
        -- generator. A single branch reserves the initial ordinal and its successor.
        marks = case (value ["policy", "mode"], value ["policy", "first"]) of
            (Just (Symbol "endpoints"), _) -> (load <> "-" <> port, port <> "-" <> breaker)
            (Just (Symbol "sequential"), Just (Integer n)) -> (T.pack (show n), T.pack (show (n + 1)))
            _ -> error "Invalid marking policy in report case"
        -- The prefix is common to three cores. Each role below chooses its own destination.
        supply = "  " <> load <> ", группа света, порт " <> voltage <> " В, контакт "
        -- Both contact descriptions use the same channel, with opposite contact names.
        relay = unit <> ", канал реле " <> channel
        -- Both synthetic breaker models lack capacity data. Even a failed topology must retain
        -- this separate catalog section.
        missing =
            [ "Недостающие параметры: 1"
            , breaker <> " — уточните отключающую способность автомата (кА) по карточке выбранной модели."
            ]
        -- Check all three cable cores in the submitted order, followed by the reversed jumper.
        -- A correct label printed on the wrong run must fail this comparison.
        -- Render the expected lines independently, including a terminating newline.
        expected = ["Нарушения: 0"] ++ missing ++
            [ ""
            , "Маркировка и соединения"
            , "Кабель " <> cable <> " — на обоих концах «" <> fst marks <> "»"
            , supply <> "PE ↔ " <> text ["earth", "id"] <> ", шина"
            , supply <> "L ↔ " <> relay <> ", выход"
            , supply <> "N ↔ " <> text ["neutral", "id"] <> ", шина"
            , "Провод " <> wire <> " — на обоих концах «" <> snd marks <> "»"
            , "  " <> breaker <> ", выход автомата, клемма " <> terminal <> " ↔ " <> relay <> ", вход"
            ]
        -- Removing the jumper changes the status and removes the entire labels section. The
        -- missing model data stays visible.
        broken = ["Нарушения: 1", wire <> " — отсутствует соединение jumper"] ++ missing
    checkOutput (at sample "valid") True expected
    checkOutput (at sample "invalid") False broken

-- | Render one report and compare its success flag and full text, including section counts, line
-- order and final newline. The outer Maybe distinguishes a malformed report from a well-formed
-- failing report. Include both sides when the equality check fails.
checkOutput :: Maybe (IR m) -> Bool -> [Text] -> IO ()
checkOutput report valid linesExpected = do
    -- A missing report and an unrecognized object both fail the comparison with a present
    -- expected result.
    let actual = report >>= renderReport
        -- Check all three cable cores in the submitted order, followed by the reversed jumper.
        -- A correct label printed on the wrong run must fail this comparison.
        -- Render the expected lines independently, including a terminating newline.
        expected = Just (valid, T.unlines linesExpected)
    unless (actual == expected) $
        fail ("Expected " ++ show expected ++ ", got " ++ show actual)

-- Report fields must follow the evaluated project, including released labels.
checkInstallation :: IO ()
checkInstallation = do
    List [] <- runLighting "tests/lighting/installation.glue"
    result <- runLighting "reports.glue"
    Just (List [line]) <- pure (objectLookup "lines" result)
    template <- getDataFileName "templates/reports.html" >>= TextIO.readFile
    html <- either (fail . T.unpack) pure (renderHtml template result)
    let contains value = unless (value `T.isInfixOf` html) $
            fail ("Missing HTML text: " ++ T.unpack value)
        expectField keys = case foldl (>>=) (Just line) (map objectLookup keys) of
            Just (String value) -> contains value
            _ -> fail ("Missing report field: " ++ show keys)
    mapM_ expectField
        [ ["journal","origin","room","name"], ["journal","destination","id"]
        , ["journal","destination","room","name"], ["labels","cable","start"]
        , ["labels","jumper","end"] ]
    contains "window.print()"
    checkDocument html
    mapM_ contains ["<th colspan=\"3\">Кабель", "colspan=\"10\"", "colspan=\"9\"",
                    "data-view=\"connection\"", "data-face=\"outline\"", "Питание и связь"]
    mapM_ contains ["<th>Вендор</th><th>Поставщик</th>", "<td>Korolab</td>", "<td>CHINT</td>",
                    "RSS　·　RS-485 Slave", "PS1+", "PS1−", "Cat 5e", "RBUS1.A", "RBUS1.B",
                    "A1.1/2", "ВВГнг(А)-LS 3×1,5, 15 м", "В20 (гибкая), 11 м", "1,7*",
                    "A1, канал 1, выход · кл. 2", "A1, канал 1, вход · кл. 1",
                    "кл. 27 · A</td><td>RBUS1.B", "кл. 28 · B</td><td>RBUS1.A",
                    "из разных витых пар", "Зелёный</td><td>6", "Синий</td><td>4"]
    List [] <- runLighting "tests/lighting/auxiliary.glue"
    checkGroups template
    checkVariants template
    case renderHtml "{{unknown}}" result of
        Left _ -> pure ()
        Right _ -> fail "Unresolved template field was accepted"

checked :: Either Text a -> IO a
checked = either (fail . T.unpack) pure

checkDocument :: Text -> IO ()
checkDocument html = do
    let pages = T.count "<article" html
    unless (pages > 0 && pages == T.count "<option " html && pages == T.count "</article>" html)
        (fail "Missing sheets or navigation entries")
    unless (all (\x -> not (x `T.isInfixOf` html)) ["{{", "src=\"http", "href=\"http", "A1.2-QF1.2"])
        (fail "Unresolved template field, external asset or invented label")
    mapM_ (\n -> unless (T.count ("id=\"sheet-" <> T.pack (show n) <> "\"") html == 1)
                  (fail "Duplicate or missing page ID")) [1..pages]

checkGroups :: Text -> IO ()
checkGroups template = do
    result <- runLighting "tests/lighting/multiple.glue"
    [first,second] <- checked (ReportData.rows result "panels")
    [shared,_] <- checked (ReportData.rows first "protection")
    [unit] <- checked (ReportData.rows first "modules")
    let ids obj = checked (ReportData.rows obj "loads" >>= traverse ReportData.textValue)
    ["L1","L3","L5"] <- ids shared
    ["L2"] <- ids second
    ["L1","L3","L4","L5"] <- ids unit
    channels <- checked (ReportData.rows unit "channels")
    assigned <- mapM ids channels
    unless (assigned == [["L1"],["L3"],["L4"],["L5"]] ++ replicate 8 [])
        (fail "Incorrect allocations or missing spare channels")
    [parts,hardware,_] <- checked (ReportData.rows result "specification")
    let quantities obj = checked (ReportData.rows obj "items" >>= traverse (\r -> ReportData.field r "quantity"))
    ["2","2"] <- quantities parts
    ["2","3","1","1","1","1"] <- quantities hardware
    html <- checked (renderHtml template result)
    checkDocument html
    let count needle = T.count needle html
    unless (count "class=\"relay-sheet\"" == 2 && count "class=\"single-line\"" == 2 &&
            count "class=\"overview-sheet\"" == 5 && count "<table aria-label=\"Подключения жил" == 5 &&
            count "<td>L3 · L · кл. 1</td><td>A1, канал 2, выход · кл. 4</td>" == 1)
        (fail "Duplicate diagram, cable or reversed core")
    large <- runLighting "tests/lighting/stress.glue"
    pages <- checked (renderHtml template large)
    checkDocument pages
    unless (T.count "class=\"single-line\"" pages == 4 && T.count "class=\"relay-sheet\"" pages == 3 &&
            T.count "← QF1 · лист" pages == 2 && T.count "К листу " pages == 2 &&
            T.count "colspan=\"10\"" pages >= 3 && T.count "<table aria-label=\"Подключения жил" pages == 22 &&
            "A1.12-QF1" `T.isInfixOf` pages)
        (fail "Missing continuation, table heading or channel")

checkVariants :: Text -> IO ()
checkVariants template = do
    cases <- runLighting "tests/lighting/rendering.glue"
    let get key = checked (ReportData.at cases key)
        reject key why = do
            result <- get key
            [] <- checked (ReportData.rows result "validation.labels")
            case renderHtml template result of
                Left msg | why `T.isInfixOf` msg -> pure ()
                _ -> fail ("Expected rejection for " ++ T.unpack key)
    reject "conflict" "одно устройство отнесено к разным щитам"
    reject "missing" "отсутствует соединение"
    reduced <- get "reduced" >>= checked . renderHtml template
    unless (all (\s -> s `T.isInfixOf` reduced) ["Свет &lt;А&gt; &amp; Б", ">87<", ">88<"] &&
            all (\s -> not (s `T.isInfixOf` reduced))
                ["Свет <А>", "L1-A1.1", "В20", "Порты и контакты", "<h3>Маркировка", "<h3>Нагрузки"])
        (fail "Ignored report options, custom text or sequential marking")
    generic <- get "generic" >>= checked . renderHtml template
    unless (all (\s -> s `T.isInfixOf` generic) ["Test relay", "Порты и контакты", "<td>A1.2</td>"] &&
            not ("class=\"relay-sheet\"" `T.isInfixOf` generic))
        (fail "Expected a generic relay with its own ports")
