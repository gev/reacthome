module Vision.Svg (renderSvg, surface, decimal, document, cutout) where

import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showFFloat)
import Vision.Scene

decimal :: Double -> Text
decimal v = T.dropWhileEnd (== '.') . T.dropWhileEnd (== '0') . T.pack $
    showFFloat (Just 7) v ""

document :: Double -> Double -> Text -> Text
document width height content =
    "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" <> w <> "mm\" height=\"" <> h
    <> "mm\" viewBox=\"0 0 " <> w <> " " <> h <> "\">" <> content <> "</svg>"
  where
    w = decimal width
    h = decimal height

-- A hole and its outer ring must be painted together.
draw :: (Text, Figure) -> Text
draw (ink, shape) = case shape of
    Circle (x,y) r -> "<circle cx=\"" <> decimal x <> "\" cy=\"" <> decimal y
        <> "\" r=\"" <> decimal r <> finishTag
    Contours [ring] -> "<polygon points=\"" <> points ring <> finishTag
    Contours rings -> "<path fill-rule=\"evenodd\" d=\""
        <> foldMap (\ring -> "M" <> points ring <> "Z") rings <> finishTag
  where
    finishTag = "\" fill=\"" <> ink <> "\"/>"
    points = T.unwords . map (\(x,y) -> decimal x <> "," <> decimal y)

-- All openings share one vector path, also used for the GLB opacity mask.
cutout :: [[Point]] -> Text
cutout = foldMap (\ring -> "M" <> T.unwords [decimal x <> "," <> decimal y | (x,y) <- ring] <> "Z")

-- Both the vector projection and the glTF atlas use this surface description.
surface :: Double -> Double -> Finish -> Text
surface w h f =
    "<rect width=\"" <> decimal w <> "\" height=\"" <> decimal h <> "\" fill=\"" <> f.color <> "\"/>"
    <> picture
    <> T.concat [translated x 0 (foldMap draw f.drawing) | x <- offsets]
    <> foldMap draw f.marking
  where
    picture = case f.image of
        Nothing -> ""
        Just (FaceImage (ImageAsset uri) l t r b) ->
            "<image x=\"" <> decimal l <> "\" y=\"" <> decimal t
            <> "\" width=\"" <> decimal (w-l-r) <> "\" height=\"" <> decimal (h-t-b)
            <> "\" preserveAspectRatio=\"xMidYMid meet\" href=\"" <> uri <> "\"/>"
    offsets = case f.pitch of
        Nothing -> [0]
        Just d -> [fromIntegral i * d | i <- [0 .. round (w/d) - 1 :: Int]]

translated :: Double -> Double -> Text -> Text
translated _ _ "" = ""
translated x y body = "<g transform=\"translate(" <> decimal x <> " " <> decimal y <> ")\">" <> body <> "</g>"

-- Orthographic +Z. One local millimetre of V follows the corresponding YZ edge.
renderSvg :: Scene -> Either Text Text
renderSvg scene = case bounds scene of
    Nothing -> Left "Empty scene"
    Just ((lo,bottom,_),(hi,top,_)) ->
        Right $ document (hi-lo) (top-bottom) $
            translated (-lo) top (project "" scene)

project :: Text -> Scene -> Text
project prefix scene = T.concat (map snd (sortOn fst faces))
  where
    faces =
        [ (z + (za+zb)/2, translated x (-y) (rotate <> local <> "</g>"))
        | (i, Part sec (x,y,z) turn) <- zip [0 :: Int ..] scene
        , (Edge (ya,za) f, Edge (yb,zb) _) <- pairs sec.profile
        , ya > yb
        , let len = sqrt ((ya-yb)^(2::Int) + (za-zb)^(2::Int))
              rotate = if turn then "<g transform=\"rotate(180)\">" else "<g>"
              scaled = "<g transform=\"scale(1 " <> decimal ((ya-yb)/len) <> ")\">"
                    <> surface sec.width len f{marking = f.marking ++ f.reflection} <> "</g>"
              local = case sec of
                Section{} -> translated (-sec.width/2) (-ya) $
                    if null f.reflection then scaled else
                        "<svg width=\"" <> decimal sec.width <> "\" height=\"" <> decimal (ya-yb)
                        <> "\" overflow=\"hidden\">" <> scaled <> "</svg>"
                Plate{footprint = loops} ->
                    let name = "plate-" <> prefix <> T.pack (show i)
                        rings = [ [(u+sec.width/2,ya-v) | (u,v) <- ring] | ring <- loops ]
                        clip = "<clipPath id=\"" <> name <> "\"><path clip-rule=\"evenodd\" d=\""
                            <> cutout rings <> "\"/></clipPath>"
                        body = "<g clip-path=\"url(#" <> name <> ")\">" <> scaled <> "</g>"
                    in translated (-sec.width/2) (-ya) (clip <> body)
                Box{radiusZ = radius} ->
                    let key = prefix <> T.pack (show i)
                        name = "rim-" <> key
                        clip = "<clipPath id=\"" <> name <> "\"><rect width=\"" <> decimal sec.width
                            <> "\" height=\"" <> decimal len <> "\" rx=\"" <> decimal radius <> "\"/></clipPath>"
                        holes = "windows-" <> key
                        cover = "cover-" <> key
                        mask label path content =
                            "<clipPath id=\"" <> label <> "\"><path clip-rule=\"evenodd\" d=\""
                            <> path <> "\"/></clipPath>"
                            <> "<g clip-path=\"url(#" <> label <> ")\">" <> content <> "</g>"
                        frame = "M0,0H" <> decimal sec.width <> "V" <> decimal len <> "H0Z"
                        apertures = cutout sec.openings
                        contents = translated (sec.width/2) ya (project (key <> "-") sec.inside)
                        cap | null sec.openings = scaled
                            | otherwise = mask cover (frame <> apertures) scaled <> mask holes apertures contents
                        body = "<g clip-path=\"url(#" <> name <> ")\">" <> cap <> "</g>"
                    in translated (-sec.width/2) (-ya) (clip <> body)
                Revolution{} ->
                    draw (f.color, Circle (0,0) ya)
                    <> translated (-ya) (-ya) (foldMap draw (f.drawing ++ f.marking))
        ]
