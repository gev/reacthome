-- | A single autonomous HTML file for the whole project.
module HtmlReport (exportHtml, renderHtml) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Glue.IR (IR)
import Lighting (runLighting)
import Paths_studio (getDataFileName)
import Reports.Data
import Reports.Diagrams
import Reports.Page
import Reports.Tables
import System.IO (hPutStrLn, stderr)
import System.Exit (exitFailure)

exportHtml :: FilePath -> FilePath -> IO ()
exportHtml entry path = do
    project <- runLighting entry
    template <- getDataFileName "templates/reports.html" >>= T.readFile
    case renderHtml template project of
        Left msg -> hPutStrLn stderr (T.unpack msg) >> exitFailure
        Right html -> T.writeFile path html

-- | Allocate page numbers after the table and protection groups have been split.
renderHtml :: Text -> IR m -> Result Text
renderHtml template project = do
    Bundle boards sections opts gaps <- decode project
    case T.splitOn "<!-- studio -->" template of
        [header,overviewTpl,relayTpl,footer] -> do
            groups <- traverse (pagesFor overviewTpl relayTpl opts) boards
            let pages = concat groups ++ specification sections gaps
                total = length pages
                menu = T.concat [ "<option value=\"sheet-" <> num n <> "\">" <> num n <> " · " <>
                                  escape title <> "</option>" | (n,Page title _) <- zip [1::Int ..] pages ]
            front <- fill (Map.singleton "total" (num total)) header
            sheets <- sequence [build n total | (n,Page _ build) <- zip [1..] pages]
            pure (T.replace "<!-- nav -->" menu front <> T.concat sheets <> footer)
        _ -> Left "Expected the Studio report template with two drawing fragments."

pagesFor :: Text -> Text -> Options -> Board -> Result [Page]
pagesFor overviewTpl relayTpl opts board@(Board _ items _ devices) = do
    let hardware d@(Device f _) = do
            drawings <- relaySheet relayTpl d
            let table = if ports opts || not (isRelay12 f) then contactSheets d else []
            pure (drawings ++ table)
    modulePages <- concat <$> traverse hardware devices
    pure (map (overview overviewTpl) items ++ wiring board ++ singleLines board ++ modulePages ++ auxiliarySheets board ++ summaries opts board)
