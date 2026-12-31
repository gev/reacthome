module Vision.Glb (renderGlb) where

import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.List (mapAccumL, nub)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.IO (hClose, openBinaryTempFile)
import System.Process (readProcessWithExitCode)
import Vision.Scene
import Vision.Svg (cutout, decimal, document, surface)

-- Only decorated faces need their real footprint in the atlas.
data Tile = Tile Double Double Finish [[Point]] deriving (Eq, Ord, Show)
data Corner = Corner Vertex Vertex Tile Point
type Atlas = M.Map Tile Int

tile :: Double -> Double -> Finish -> Tile
tile w h f
    | null f.drawing && null f.marking && f.image == Nothing = Tile 1 1 f []
    | otherwise = Tile w h f []

corners :: Section -> Either Text [Corner]
corners (Revolution _ rings _) = Right $ concatMap lathe (zip rings (drop 1 rings))
corners (Box w end edges m radius holes _) = roundedBox w end m edges radius holes
corners (Plate w _ [Edge (lo,_) base,Edge (hi,_) side,Edge (_,h) lid,_] rings) = do
    caps <- triangulatePlate rings
    pure (concatMap ends caps ++ concatMap wall (concatMap pairs rings))
  where
    depth = hi-lo
    top (x,y) = Corner (x,y,h) (0,0,1) (tile w depth lid) (0.5+x/w,(hi-y)/depth)
    bottom (x,y) = Corner (x,y,0) (0,0,-1) (tile w depth base) (0.5+x/w,(y-lo)/depth)
    ends (a,b,c) = map top [a,b,c] ++ map bottom [c,b,a]
    plain = tile 1 1 side
    wall (p@(x,y),q@(u,v)) =
        let len = sqrt ((v-y)^(2::Int)+(u-x)^(2::Int))
            vertex (a,b) z = Corner (a,b,z) ((v-y)/len,(x-u)/len,0) plain (0.5,0.5)
        in [vertex p 0,vertex q 0,vertex q h,vertex p 0,vertex q h,vertex p h]
corners Plate{} = Left "Expected four bounding edges"
corners sec@(Section _ end _ m) = do
    caps <- triangulate (map point sec.profile)
    sides <- traverse wall (pairs sec.profile)
    pure (concatMap ends caps ++ concat sides)
  where
    half = sec.width/2
    solid = tile 1 1 (Finish end [] [] Nothing Nothing m [])
    cap side (y,z) = Corner (side*half,y,z) (side,0,0) solid (0.5,0.5)
    ends (a,b,c) = map (cap 1) [a,b,c] ++ map (cap (-1)) [c,b,a]
    wall (Edge (y,z) f, Edge (y',z') _) =
        let dy = y'-y
            dz = z'-z
            h = sqrt (dy*dy + dz*dz)
            make p = Corner p (0,dz/h,-dy/h) (tile sec.width h f)
            a = make (-half,y,z) (0,0)
            b = make (-half,y',z') (0,1)
            c = make (half,y',z') (1,1)
            d = make (half,y,z) (1,0)
        in if null f.relief then Right [a,b,c,a,c,d]
           else reliefFace sec.width 0 (y,z) (y',z') f

-- Cut a repeated face one pitch at a time. Each contour removes its
-- footprint from its parent and contributes an inset cap and side walls.
reliefFace :: Double -> Double -> Point -> Point -> Finish -> Either Text [Corner]
reliefFace w margin (y,z) (y2,z2) f = do
    let count = round (w/step) :: Int
        panel i =
            let x = fromIntegral i * step
                lo = if i == 0 then margin else 0
                hi = if i+1 == count then step-margin else step
            in cap x 0 (tile w h f{relief=[]}) [(lo,0),(hi,0),(hi,h),(lo,h)] f.relief
    concat <$> traverse panel [0..count-1]
  where
    h = sqrt ((y2-y)^(2::Int)+(z2-z)^(2::Int))
    step = maybe w id f.pitch
    a = (y2-y)/h
    b = (z2-z)/h
    point3 x d (u,v) = (x+u-w/2,y+a*v-b*d,z+b*v+a*d)
    patch m c = tile 1 1 (Finish c [] [] Nothing Nothing m [])
    cap x d texture rim nested = do
        tris <- triangulatePlate (rim : map (reverse . reliefRing) nested)
        let at p@(u,v) = Corner (point3 x d p) (0,b,-a) texture
                (if d == 0 then ((x+u)/w,v/h) else (0.5,0.5))
            top (p,q,r) = [at p,at r,at q]
        details <- traverse (feature x d) nested
        pure (concatMap top tris ++ concat details)
    feature x previous d = do
        let ring = reliefRing d
            wall (p@(u,v),q@(s,t)) =
                let len = sqrt ((s-u)^(2::Int)+(t-v)^(2::Int))
                    sign = signum (d.depth-previous)
                    normal = (sign*(v-t)/len,sign*a*(s-u)/len,sign*b*(s-u)/len)
                    at l pt = Corner (point3 x l pt) normal (patch d.wallMaterial d.wallColor) (0.5,0.5)
                in [at previous p,at d.depth p,at d.depth q,at previous p,at d.depth q,at previous q]
        top <- cap x d.depth (patch d.material d.tint) ring d.children
        pure (top ++ if d.depth == previous then [] else concatMap wall (pairs ring))

-- The lid and base share the same perimeter as the walls. Each quarter
-- circle has eight segments with continuous normals along the rounded edge.
roundedBox :: Double -> Text -> FaceMaterial -> [Edge] -> Double -> [[Point]] -> Either Text [Corner]
roundedBox w end endFinish [Edge (lo,b) base, Edge (hi,_) back, Edge (_,t) lid, Edge _ front] r holes =
    concat <$> traverse strip (pairs perimeter)
  where
    half = w/2
    depth = hi-lo
    height = t-b
    arc x y _ | r == 0 = [((x,y),(0,0))]
    arc x y k =
        [ ((x + r*nx, y + r*ny), (nx,ny))
        | i <- [0..8 :: Int]
        , let angle = fromIntegral (k+i) * pi / 16
              snap a = if abs a < 1e-12 then 0 else a
              nx = snap (cos angle)
              ny = snap (sin angle) ]
    perimeter = arc (half-r) (lo+r) (-8) ++ arc (half-r) (hi-r) 0
             ++ arc (r-half) (hi-r) 8 ++ arc (r-half) (lo+r) 16
    cover | null holes = tile w depth lid
          | otherwise = Tile w depth lid holes
    top (x,y) = Corner (x,y,t) (0,0,1) cover (0.5+x/w,(hi-y)/depth)
    -- The opposite cap uses the same XY cutouts but its V axis runs the other way.
    underside | null holes = tile w depth base
              | otherwise = Tile w depth base (map (map (\(u,v) -> (u,depth-v))) holes)
    bottom (x,y) = Corner (x,y,b) (0,0,-1) underside (0.5+x/w,(y-lo)/depth)
    center = (0,(lo+hi)/2)
    plain = Finish end [] [] Nothing Nothing endFinish []
    strip ((p@(x0,y),n),(q@(x1,y'),m)) =
        let f | y == hi && y' == hi = back
              | y == lo && y' == lo = front
              | otherwise = plain
            wall (x,v) (nx,ny) z =
                let u = (x+half)/w
                    vertical = if ny > 0 then (z-b)/height else (t-z)/height
                in Corner (x,v,z) (nx,ny,0) (tile w height f) (u,vertical)
            distance = sqrt ((y'-y)^(2::Int) + (x1-x0)^(2::Int))
            outward normal | r == 0 = ((y'-y)/distance,(x0-x1)/distance)
                           | otherwise = normal
            a = wall p (outward n) b
            c = wall q (outward m) t
        in do
            side <- if null f.relief
                then Right [a,wall q (outward m) b,c,a,c,wall p (outward n) t]
                else if y == hi then reliefFace w r (hi,b) (hi,t) f
                     else reliefFace w r (lo,t) (lo,b) f
            pure ([top center,top p,top q,bottom center,bottom q,bottom p] ++ side)
roundedBox _ _ _ _ _ _ = Left "Expected four rectangular edges"

-- Reuse the first direction at the seam. A band touching the axis
-- contributes one triangle per sector instead of a degenerate quad.
lathe :: (Edge, Edge) -> [Corner]
lathe (Edge (r,z) f, Edge (s,w) _) = concatMap sector (pairs directions)
  where
    directions = [(cos t, sin t) | i <- [0 .. 95 :: Int], let t = fromIntegral i * pi / 48]
    dr = s - r
    dz = w - z
    len = sqrt (dr*dr + dz*dz)
    diameter = 2 * max r s
    patch = tile diameter diameter f
    vertex radius height (u,v) =
        let x = radius * u
            y = radius * v
            normal = (u*dz/len, v*dz/len, -dr/len)
        in Corner (x,y,height) normal patch (0.5+x/diameter,0.5-y/diameter)
    sector (p,q) =
        let a = vertex r z p
            b = vertex r z q
            c = vertex s w q
            d = vertex s w p
        in (if r > 0 then [a,b,c] else []) ++ (if s > 0 then [a,c,d] else [])

-- librsvg only rasterizes the texture. Positions, normals and UVs come from Glue.
rasterize :: Int -> Int -> Int -> Text -> IO BS.ByteString
rasterize density w h svg = do
    tmp <- getTemporaryDirectory
    let allocate = do
            (path,handle) <- openBinaryTempFile tmp "vision-atlas.png"
            hClose handle
            pure path
    bracket allocate removeFile $ \path -> do
        (code,_,err) <- readProcessWithExitCode "rsvg-convert"
            ["-w",show (w*density),"-h",show (h*density),"-o",path] (T.unpack svg)
        unless (code == ExitSuccess) (fail err)
        BS.readFile path

atlas :: [Tile] -> IO (Atlas, Int, Int, BS.ByteString)
atlas tiles = do
    let w = 2 + maximum [ceiling width | Tile width _ _ _ <- tiles]
        placeTile top t@(Tile _ th _ _) = (top + ceiling th + 2, (t,top))
        (h,slots) = mapAccumL placeTile 0 tiles
        panel (Tile tw th f holes,top) =
            let name = "cover-" <> T.pack (show top)
                rect = "M-1,-1H" <> decimal (tw+1) <> "V" <> decimal (th+1) <> "H-1Z"
                paint = "<rect x=\"-1\" y=\"-1\" width=\"" <> decimal (tw+2)
                    <> "\" height=\"" <> decimal (th+2) <> "\" fill=\"" <> f.color <> "\"/>"
                    <> surface tw th f
                masked | null holes = paint
                       | otherwise =
                           "<clipPath id=\"" <> name <> "\"><path clip-rule=\"evenodd\" d=\""
                           <> rect <> cutout holes <> "\"/></clipPath>"
                           <> "<g clip-path=\"url(#" <> name <> ")\">" <> paint <> "</g>"
            in "<g transform=\"translate(1 " <> decimal (fromIntegral top+1) <> ")\">" <> masked <> "</g>"
        -- Limit the texture size when both caps and the contents need tiles.
        density
            | any (\(Tile _ _ f _) -> f.image /= Nothing) tiles = max 1 (min 6 limit)
            | any (\(Tile _ _ f holes) -> not (null holes) || f.faceMaterial == Glass) tiles = max 1 (min 16 limit)
            | otherwise = 16
        limit = 4096 `div` max w h
    png <- rasterize density w h (document (fromIntegral w) (fromIntegral h) (foldMap panel slots))
    pure (M.fromList slots,w,h,png)

-- Each distinct profile is emitted once, with interleaved POSITION/NORMAL/TEXCOORD_0.
renderGlb :: Scene -> IO BL.ByteString
renderGlb [] = fail "Empty scene"
renderGlb scene = do
    let unpack p@(Part sec pos turn) = case sec of
            Box{inside = children} -> p{section = sec{inside = []}} :
                concatMap (unpack . place pos turn) children
            _ -> [p]
        parts = concatMap unpack scene
        sections = nub (map section parts)
        ids = M.fromList (zip sections [0::Int ..])
    geometryBySection <- either (fail . T.unpack) pure (traverse corners sections)
    let finishOf (Corner _ _ (Tile _ _ f _) _) = f.faceMaterial
        -- All three corners of a triangle carry the same tile. Keep a single
        -- instanced mesh, with a separate primitive for each surface finish.
        used Metal = any (any ((== Metal) . finishOf)) geometryBySection ||
            or [metal | Revolution{metallic = metal} <- sections]
        used m = any (any ((== m) . finishOf)) geometryBySection
        finishes = zip [0::Int ..] (Matte : filter used [Glass .. maxBound])
        split Revolution{metallic = True} cs = [(i,cs) | (i,Metal) <- finishes]
        split _ cs = [(i,group) | (i,m) <- finishes,
            let group = filter ((== m) . finishOf) cs, not (null group)]
        groups = zipWith split sections geometryBySection
        meshes = map snd (concat groups)
    (slots,w,h,png) <- atlas (nub [t | cs <- geometryBySection, Corner _ _ t _ <- cs])
    let vertex (Corner (x,y,z) (nx,ny,nz) t@(Tile tw th _ _) (u,v)) =
            let a = (1 + u*tw) / fromIntegral w
                b = (fromIntegral (slots M.! t) + 1 + v*th) / fromIntegral h
            in foldMap (B.floatLE . realToFrac) [x/1000,y/1000,z/1000,nx,ny,nz,a,b]
        buffers = foldMap (foldMap vertex) meshes
        bytes = map ((32*) . length) meshes
        offsets = scanl (+) 0 bytes
        meshBytes = sum bytes
        byteSize = meshBytes + BS.length png
        geometry offset n = object
            ["buffer" .= (0::Int), "byteOffset" .= offset, "byteLength" .= n,
             "byteStride" .= (32::Int), "target" .= (34962::Int)]
        views = zipWith geometry offsets bytes ++ [object
            ["buffer" .= (0::Int), "byteOffset" .= meshBytes, "byteLength" .= BS.length png]]
        accessors i cs =
            let (xs,ys,zs) = unzip3 [xyz | Corner xyz _ _ _ <- cs]
                extreme f = [realToFrac (f col / 1000) :: Float | col <- [xs,ys,zs]]
                attr offset kind more = object $
                    ["bufferView" .= i, "byteOffset" .= (offset::Int), "count" .= length cs,
                     "componentType" .= (5126::Int), "type" .= (kind::Text)] ++ more
            in [attr 0 "VEC3" ["min" .= extreme minimum, "max" .= extreme maximum],
                attr 12 "VEC3" [], attr 24 "VEC2" []]
        primitive i (finishId, _) = object
            ["attributes" .= object ["POSITION" .= i, "NORMAL" .= (i+1), "TEXCOORD_0" .= (i+2)],
             "material" .= finishId]
        mesh i group = (i + 3 * length group, object
            ["primitives" .= zipWith primitive [i,i+3..] group])
        (_,objects) = mapAccumL mesh (0::Int) groups
        node (Part sec (x,y,z) turn) = object $
            ["mesh" .= (ids M.! sec), "translation" .= map (/1000) [x,y,z]]
            ++ ["rotation" .= [0,0,1,0::Int] | turn]
        mask = ["alphaMode" .= ("MASK" :: Text), "doubleSided" .= True]
        masked = or [not (null holes) | Box{openings = holes} <- sections]
        material name metalness roughness = object $ ["name" .= show name, "pbrMetallicRoughness" .= object
            ["baseColorTexture" .= object ["index" .= (0::Int)],
             "metallicFactor" .= (metalness::Double), "roughnessFactor" .= (roughness::Double)]] ++ if masked then mask else []
        surfaceMaterial Matte = material Matte 0 0.84
        surfaceMaterial Glass = material Glass 0 0.22
        surfaceMaterial Metal = material Metal 0.88 0.18
        surfaceMaterial AnodizedAluminum = material AnodizedAluminum 0.72 0.43
        surfaceMaterial Aluminum = material Aluminum 0.90 0.32
        surfaceMaterial Plastic = material Plastic 0 0.62
        surfaceMaterial Copper = material Copper 0.96 0.27
        surfaceMaterial Steel = material Steel 0.90 0.22
        materials = map (surfaceMaterial . snd) finishes
        json = object
            ["asset" .= object ["version" .= ("2.0"::Text)], "scene" .= (0::Int),
             "scenes" .= [object ["nodes" .= [0 .. length parts-1]]],
             "nodes" .= map node parts, "meshes" .= objects,
             "accessors" .= concat (zipWith accessors [0::Int ..] meshes),
             "buffers" .= [object ["byteLength" .= byteSize]], "bufferViews" .= views,
             "images" .= [object ["bufferView" .= length meshes, "mimeType" .= ("image/png"::Text)]],
             "textures" .= [object ["source" .= (0::Int)]], "materials" .= materials]
    pure (pack json (buffers <> B.byteString png))

pack :: Value -> B.Builder -> BL.ByteString
pack json payload = B.toLazyByteString $
    B.string8 "glTF" <> B.word32LE 2 <> word (12 + BL.length body) <> B.lazyByteString body
  where
    word = B.word32LE . fromIntegral
    body = B.toLazyByteString $
        chunk "JSON" 32 (encode json) <> chunk "BIN\0" 0 (B.toLazyByteString payload)
    chunk tag pad bytes =
        let n = BL.length bytes
            padding = (-n) `mod` 4
        in word (n+padding) <> B.string8 tag <> B.lazyByteString bytes
            <> B.lazyByteString (BL.replicate padding pad)
