module Main (main) where

import Control.Monad (forM_, unless)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isControl)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>), (<.>), takeDirectory, takeExtension)
import Vision.Glb (renderGlb)
import Vision.Glue (loadCatalog, loadScene)
import Vision.Scene (Scene)
import Vision.Svg (renderSvg)

main :: IO ()
main = getArgs >>= \case
    ["--all",root,dir] -> exportAll root dir
    ("--all":_) -> usage
    [root,name,entry,file] -> exportOne root name entry file
    _ -> usage
  where
    usage = die $ unlines
        [ "vision-export --all ROOT OUTPUT_DIR"
        , "vision-export ROOT MODULE SYMBOL OUTPUT.{svg,glb}"
        ]

exportOne :: FilePath -> String -> String -> FilePath -> IO ()
exportOne root name entry file = do
    scene <- loadScene root (T.pack name) (T.pack entry)
    createDirectoryIfMissing True (takeDirectory file)
    case takeExtension file of
        ".svg" -> svgText scene >>= T.writeFile file
        ".glb" -> renderGlb scene >>= BL.writeFile file
        _ -> die "Expected .svg or .glb"

svgText :: Scene -> IO Text
svgText = either (die . T.unpack) pure . renderSvg

-- A display name must stay inside the output directory on macOS and Windows.
fileStem :: Text -> IO FilePath
fileStem name
    | stem `elem` ["", ".", ".."] || T.any invalid stem =
        die ("Invalid catalog filename: " ++ show name)
    | otherwise = pure (T.unpack stem)
  where
    stem = T.toLower (T.strip name)
    invalid c = isControl c || c `elem` ("/\\:*?\"<>|" :: String)

exportAll :: FilePath -> FilePath -> IO ()
exportAll root dir = do
    models <- loadCatalog root
    stems <- traverse (fileStem . fst) models
    unless (length (nub stems) == length stems) $
        die "Duplicate filenames in catalog.models"
    createDirectoryIfMissing True dir
    forM_ (zip stems models) $ \(stem, (name, scene)) -> do
        let file = dir </> stem
        svg <- svgText scene
        glb <- renderGlb scene
        T.writeFile (file <.> "svg") svg
        BL.writeFile (file <.> "glb") glb
        putStrLn (T.unpack name ++ " -> " ++ file ++ ".svg, " ++ file ++ ".glb")
