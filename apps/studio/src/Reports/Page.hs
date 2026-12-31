-- | A sheet is numbered after the contents have been laid out.
module Reports.Page where

import Data.Text (Text)
import Data.Text qualified as T
import Reports.Data

data Page = Page Text (Int -> Int -> Result Text)

folio :: Int -> Int -> Text
folio n total = "ЛИСТ　/　" <> num n <> "　ИЗ　" <> num total

panelTitle :: Fields -> Text
panelTitle f = get f "panel" <> "  /  " <> get f "panelRoom"

paper :: Text -> Text -> Text -> Text -> Page
paper title subtitle source body = Page (title <> " · " <> subtitle) $ \n total ->
    pure $ T.concat
        [ "<article class=\"page\" id=\"sheet-", num n, "\"><div class=\"paper\">"
        , "<div class=\"stamp\"><b>STUDIO　/　ПРОЕКТ ОСВЕЩЕНИЯ</b><span>", folio n total, "</span></div>"
        , "<div class=\"page-title\"><h2>",escape title,"</h2><span>",escape subtitle,"</span></div>"
        , body
        , "<div class=\"foot\"><span>",escape source,"</span><b>ПРОЕКТ GLUE　·　НЕ ДЛЯ МОНТАЖА</b></div>"
        , "</div></article>\n" ]

-- Display compact names on diagrams. Tables retain the complete field.
short :: Int -> Text -> Text
short n s | T.length s <= n = s
          | otherwise = T.take (n-1) s <> "…"
