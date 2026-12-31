module Vision.Glue (sectionModule, imageModule, loadScene, loadCatalog) where

import Control.Monad ((>=>), unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.Char (isHexDigit, toLower)
import Data.List (sort)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Glue.Eval (Eval, eval, liftIO, runEval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR(..), extractValue, hostValue)
import Glue.Lib.Bool (bool)
import Glue.Lib.List (list)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.Module (moduleModule)
import Glue.Module (ModuleInfo, envFromModules, nativeModule)
import Glue.Module.Cache (emptyCache)
import Glue.Module.Loader (loadModuleFile)
import Glue.Module.Registration (buildRegistry)
import Glue.Runtime (Runtime(..))
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>), makeRelative, takeExtension)
import Vision.Scene

type Expr = IR Eval
type Props = M.Map Text Expr
type Check = Either Text

checked :: Check a -> Eval a
checked = either (throwError . wrongArgumentType . pure) pure

field :: Props -> Text -> Check Expr
field p key = maybe (Left ("Missing :" <> key)) Right (M.lookup key p)

number :: Expr -> Check Double
number (Integer n) = Right (fromIntegral n)
number (Float n) | not (isInfinite n || isNaN n) = Right n
number _ = Left "Expected a finite number"

rgb :: Expr -> Check Text
rgb (String t) | T.length t == 7, T.isPrefixOf "#" t, T.all isHexDigit (T.drop 1 t) = Right t
rgb _ = Left "Expected #RRGGBB"

coordinates :: Expr -> Check Point
coordinates (List [x,y]) = (,) <$> number x <*> number y
coordinates _ = Left "Expected a pair of coordinates"

contour :: Expr -> Check [Point]
contour (List points@(_:_:_:_)) = traverse coordinates points
contour _ = Left "Expected a contour with at least three points"

figure :: Expr -> Check Figure
figure (Object p) = do
    center <- field p "center" >>= coordinates
    radius <- field p "radius" >>= number
    when (radius <= 0) (Left "Circle radius must be positive")
    pure (Circle center radius)
figure (List rings@(List (List _ : _) : _)) = Contours <$> traverse contour rings
figure ring@(List _) = Contours . pure <$> contour ring
figure _ = Left "Expected a contour, compound contours or a circle"

paint :: Maybe Expr -> Check Drawing
paint Nothing = Right []
paint (Just (List xs)) = traverse item xs
  where
    ink (String t) | T.length t == 9, T.isPrefixOf "#" t, T.all isHexDigit (T.drop 1 t) = Right t
    ink c = rgb c
    item (List [c, shape]) = (,) <$> ink c <*> figure shape
    item _ = Left "Expected a color and a figure"
paint _ = Left "Expected a drawing"

faceImage :: Props -> Check (Maybe FaceImage)
faceImage p = case M.lookup "image" p of
    Nothing | M.member "inset" p -> Left "Expected :image with :inset"
            | otherwise -> Right Nothing
    Just (NativeValue v) | Just asset <- extractValue v -> do
        sides <- case M.lookup "inset" p of
            Nothing -> Right [0,0,0,0]
            Just (List xs) -> traverse number xs
            _ -> Left "Expected four insets"
        case sides of
            [l,t,r,b] | all (>= 0) sides -> pure (Just (FaceImage asset l t r b))
            _ -> Left "Expected non-negative left, top, right and bottom insets"
    _ -> Left "Expected a texture-asset"

readMaterial :: Props -> Text -> FaceMaterial -> Check FaceMaterial
readMaterial p key fallback = case M.lookup key p of
    Nothing -> Right fallback
    Just (String "matte") -> Right Matte
    Just (String "glass") -> Right Glass
    Just (String "anodized-aluminum") -> Right AnodizedAluminum
    Just (String "aluminum") -> Right Aluminum
    Just (String "plastic") -> Right Plastic
    Just (String "copper") -> Right Copper
    Just (String "steel") -> Right Steel
    _ -> Left ("Unknown material for :" <> key)

edge :: Props -> Check Edge
edge p = do
    y <- field p "y" >>= number
    z <- field p "z" >>= number
    color <- field p "color" >>= rgb
    drawing <- paint (M.lookup "drawing" p)
    marking <- paint (M.lookup "marking" p)
    pitch <- traverse number (M.lookup "pitch" p)
    when (maybe False (<= 0) pitch) (Left "Pitch must be positive")
    picture <- faceImage p
    material <- readMaterial p "material" Matte
    details <- readRelief p
    pure (Edge (y,z) (Finish color drawing marking pitch picture material details))

readRelief :: Props -> Check [Relief]
readRelief p = case M.lookup "relief" p of
    Nothing -> Right []
    Just (List xs) -> traverse item xs
    _ -> Left "Expected a list of relief contours"
  where
    item (Object q) = do
        outline <- field q "outline" >>= figure
        _ <- boundaryPoints outline
        depth <- field q "depth" >>= number
        when (depth < 0) $ Left "Negative relief depth"
        tint <- field q "color" >>= rgb
        wall <- maybe (Right tint) rgb (M.lookup "wall" q)
        material <- case M.lookup "metallic" q of
            Nothing -> readMaterial q "material" Matte
            Just _ | M.member "material" q -> Left "Specify either :material or :metallic"
            Just (Bool b) -> Right (if b then Metal else Matte)
            _ -> Left "Expected boolean :metallic"
        wallFinish <- readMaterial q "wall-material" material
        Relief outline depth tint wall material wallFinish <$> readRelief q
    item _ = Left "Expected a relief contour"

readProfile :: Props -> Check [Edge]
readProfile p = field p "profile" >>= \case
    List xs -> traverse asEdge xs
    _ -> Left "Expected a list of edges"
  where
    asEdge (NativeValue v) | Just e <- extractValue v = Right e
    asEdge _ = Left "Expected edge-yz"

boundary :: Expr -> Check [Point]
boundary shape = figure shape >>= boundaryPoints

extrudeZ :: Props -> Check Scene
extrudeZ p = do
    outer <- field p "outline" >>= boundary
    holes <- case M.lookup "holes" p of
        Nothing -> Right []
        Just (List rings) -> traverse boundary rings
        _ -> Left "Expected a list of holes"
    h <- field p "height" >>= number
    side <- field p "color" >>= rgb
    base <- maybe (Right side) rgb (M.lookup "bottom" p)
    lid <- maybe (Right side) rgb (M.lookup "top" p)
    artwork <- paint (M.lookup "marking" p)
    underside <- paint (M.lookup "bottom-marking" p)
    material <- readMaterial p "material" Matte
    topMaterial <- readMaterial p "top-material" material
    pure <$> plateWithMaterial material topMaterial outer holes h side base lid artwork underside

turnProfile :: Props -> Check Scene
turnProfile p = do
    profile <- readProfile p
    when (any (not . null . relief . finish) profile) $
        Left "Relief requires a planar face"
    metal <- case M.lookup "metallic" p of
        Nothing -> Right False
        Just (Bool b) -> Right b
        _ -> Left "Expected boolean :metallic"
    when (metal && any ((/= Matte) . faceMaterial . finish) profile) $
        Left "Specify either edge materials or :metallic"
    solid <- revolveWithMetal metal profile
    pure [Part solid (0,0,0) False]

extrude :: Props -> Check Scene
extrude p = do
    width <- field p "width" >>= number
    when (width <= 0) (Left "Width must be positive")
    color <- field p "color" >>= rgb
    profile <- readProfile p
    radius <- maybe (Right 0) number (M.lookup "radius-z" p)
    holes <- case M.lookup "openings-z" p of
        Nothing -> Right []
        Just (List rings@(_:_)) -> traverse contour rings
        _ -> Left "Expected polygon contours in :openings-z"
    contents <- maybe (Right []) scene (M.lookup "inside" p)
    endMaterial <- readMaterial p "end-material" Matte
    solid <- extrusionWithMaterial endMaterial width color profile radius holes contents
    mapM_ (checkPitch width) [d | Edge _ Finish{pitch = Just d} <- profile]
    mapM_ (checkFace width solid) (pairs profile)
    pure [Part solid (0,0,0) False]
  where
    checkFace w solid (Edge (y,z) f,Edge (y2,z2) _)
        | null f.relief = pure ()
        | otherwise = do
            let h = sqrt ((y2-y)^(2::Int)+(z2-z)^(2::Int))
                step = maybe w id f.pitch
                margin = case solid of Box{radiusZ = r} -> r; _ -> 0
            case solid of
                Box{} | y /= y2 -> Left "Box relief requires a vertical side"
                _ -> pure ()
            checkLoops [(margin,0),(step-margin,0),(step-margin,h),(margin,h)] f.relief
    checkLoops rim details = do
        _ <- triangulatePlate (rim : map (reverse . reliefRing) details)
        mapM_ (\d -> checkLoops (reliefRing d) d.children) details
    checkPitch w d = let count = w/d in
        unless (count >= 1 && count <= 10000 && abs (count - fromIntegral (round count :: Int)) < 1e-7)
            (Left "Pitch must divide the width into 1 to 10000 tiles")

scene :: Expr -> Check Scene
scene (NativeValue v) | Just s <- extractValue v = Right s
scene _ = Left "Expected a solid"

position :: Props -> Check Scene
position p = do
    child <- field p "solid" >>= scene
    let offset k = maybe (Right 0) number (M.lookup k p)
    delta <- (,,) <$> offset "x" <*> offset "y" <*> offset "z"
    turn <- case M.lookup "reverse" p of
        Nothing -> Right False
        Just (Bool b) -> Right b
        _ -> Left "Expected boolean :reverse"
    pure (map (place delta turn) child)

sectionModule :: ModuleInfo Eval
sectionModule = nativeModule "vision.sections"
    [ ("edge-yz", named edge)
    , ("extrude-x", named extrude)
    , ("extrude-z", named extrudeZ)
    , ("revolve-z", named turnProfile)
    , ("place-part", named position)
    , ("assemble-parts", Special assemble)
    ]
  where
    wrap a = NativeValue (hostValue a)
    named f = NativeFunc $ \case
        Object p -> wrap <$> checked (f p)
        _ -> checked (Left "Expected named arguments")
    assemble [] = checked (Left "Empty assembly")
    assemble args = do
        parts <- traverse (eval >=> checked . scene) args
        pure (wrap (concat parts))

-- The root may itself be a link. Do not follow nested links while scanning.
sources :: FilePath -> IO [FilePath]
sources root = do
    names <- sort <$> listDirectory root
    fmap concat $ traverse visit [root </> f | f <- names]
  where
    visit f = do
        link <- pathIsSymbolicLink f
        dir <- doesDirectoryExist f
        if link then pure [] else if dir then sources f
            else pure [f]

-- Only assets found under the module root are addressable from Glue.
imageModule :: FilePath -> IO (ModuleInfo Eval)
imageModule root = assets root <$> sources root

assets :: FilePath -> [FilePath] -> ModuleInfo Eval
assets root files = nativeModule "vision.images" [("texture-asset", NativeFunc load)]
  where
    table = M.fromList [(T.pack (makeRelative root f),f) | f <- files,
        map toLower (takeExtension f) `elem` [".jpg",".jpeg",".png"]]
    load (String key) | Just file <- M.lookup key table = do
        bytes <- liftIO (BS.readFile file)
        mime <- checked $
            if BS.pack [255,216,255] `BS.isPrefixOf` bytes then Right "image/jpeg"
            else if BS.pack [137,80,78,71,13,10,26,10] `BS.isPrefixOf` bytes then Right "image/png"
            else Left ("Invalid image: " <> key)
        let uri = "data:" <> mime <> ";base64," <> TE.decodeUtf8 (Base64.encode bytes)
        pure (NativeValue (hostValue (ImageAsset uri)))
    load _ = checked (Left "Expected a local JPEG or PNG asset path")

loadScene :: FilePath -> Text -> Text -> IO Scene
loadScene root moduleName entry = loadEntry root moduleName entry scene

-- Evaluate the same catalog as the gallery, sharing its module cache and solids.
loadCatalog :: FilePath -> IO [(Text, Scene)]
loadCatalog root = loadEntry root "catalog" "models" $ \case
    List [] -> Left "Empty catalog.models"
    List entries -> traverse model entries
    _ -> Left "Expected a list in catalog.models"
  where
    model (Object p) = do
        name <- field p "name" >>= \case
            String t | not (T.null (T.strip t)) -> Right t
            _ -> Left "Expected a non-empty :name in catalog.models"
        solid <- field p "solid" >>= scene
        pure (name, solid)
    model _ = Left "Expected an object with :name and :solid in catalog.models"

loadEntry :: FilePath -> Text -> Text -> (Expr -> Check a) -> IO a
loadEntry root moduleName entry decode = do
    files <- sources root
    forms <- traverse (loadModuleFile >=> either fail pure) [f | f <- files, takeExtension f == ".glue"]
    registry <- either (fail . show) pure (buildRegistry forms)
    let env = envFromModules [builtin, moduleModule, bool, arithmetic, list, sectionModule, assets root files]
        runtime = Runtime env [] registry emptyCache env
        program = do
            _ <- eval (List [Symbol "import", Symbol moduleName])
            eval (Symbol entry) >>= checked . decode
    runEval program runtime >>= either (fail . show) (pure . fst)
