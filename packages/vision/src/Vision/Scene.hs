-- | Millimetres. X along the rail, Y up, Z towards the viewer.
module Vision.Scene where

import Data.Text (Text)

type Point = (Double, Double)
type Vertex = (Double, Double, Double)
-- Local face coordinates, in millimetres. Nested contours use even-odd filling.
data Figure = Contours [[Point]] | Circle Point Double
    deriving (Eq, Ord, Show)

type Drawing = [(Text, Figure)]

-- Local assets are resolved by the runtime. SVG and GLB share the same bytes.
newtype ImageAsset = ImageAsset Text deriving (Eq, Ord, Show)

data FaceImage = FaceImage ImageAsset Double Double Double Double
    deriving (Eq, Ord, Show)

data Finish = Finish
    { color :: Text
    , drawing :: Drawing
    , marking :: Drawing
    , pitch :: Maybe Double
    , image :: Maybe FaceImage
    } deriving (Eq, Ord, Show)

-- | Finish applies from this vertex to the next (profile winds CCW).
data Edge = Edge { point :: Point, finish :: Finish }
    deriving (Eq, Ord, Show)

data Section = Section
    { width :: Double
    , endColor :: Text
    , profile :: [Edge]
    }
    | Box
    { width :: Double
    , endColor :: Text
    , profile :: [Edge]
    , radiusZ :: Double
    , openings :: [[Point]]
    , inside :: Scene
    }
    | Revolution
    { width :: Double
    , profile :: [Edge]
    } deriving (Eq, Ord, Show)

data Part = Part
    { section :: Section
    , origin :: Vertex
    , reversed :: Bool
    } deriving (Eq, Ord, Show)

type Scene = [Part]

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs xs@(a:as) = zip xs (as ++ [a])

-- | A half turn around Z, followed by translation. Applies to a whole group.
place :: Vertex -> Bool -> Part -> Part
place (tx,ty,tz) turn (Part solid (x,y,z) facing) =
    Part solid (tx + s*x, ty + s*y, tz + z) (turn /= facing)
  where s = if turn then -1 else 1

vertices :: Part -> [Vertex]
vertices (Part (Revolution _ rings) (x,y,z) _) =
    [(x + dx, y + dy, z + h) | Edge (r,h) _ <- rings,
        (dx,dy) <- [(r,0),(-r,0),(0,r),(0,-r)]]
vertices (Part solid (x,y,z) turn) =
    [(x + d, y + s*v, z + w) | d <- [-half, half], Edge (v,w) _ <- solid.profile]
  where
    half = solid.width / 2
    s = if turn then -1 else 1

bounds :: Scene -> Maybe (Vertex, Vertex)
bounds scene = case unzip3 (concatMap vertices scene) of
    ([],_,_) -> Nothing
    (xs,ys,zs) -> Just ((minimum xs, minimum ys, minimum zs), (maximum xs, maximum ys, maximum zs))

-- A positive radius rounds the four vertical edges of a rectangular solid.
-- Keep the full face coordinates so artwork stays in place as the radius changes.
extrusion :: Double -> Text -> [Edge] -> Double -> [[Point]] -> Scene -> Either Text Section
extrusion w _ edges _ _ _
    | any invalid (pairs edges) = Left "Image insets must fit the face"
  where
    invalid (Edge (y,z) f, Edge (y',z') _) = case f.image of
        Just (FaceImage _ l t r b) ->
            l+r >= w || (t+b)^(2::Int) >= (y'-y)^(2::Int) + (z'-z)^(2::Int)
        Nothing -> False
extrusion w end edges 0 [] [] = do
    _ <- triangulate (map point edges)
    pure (Section w end edges)
extrusion w end edges radius holes contents = case map point edges of
    [(l,b),(r,b'),(r',t),(l',t')]
        | l == l' && r == r' && b == b' && t == t' && t > b
        , radius >= 0 && 2 * radius < min w (r-l) -> do
            let fits (u,v) =
                    let dx = max 0 (abs (u-w/2) - w/2 + radius)
                        dy = max 0 (abs (v-(r-l)/2) - (r-l)/2 + radius)
                    in u > 0 && u < w && v > 0 && v < r-l && dx*dx+dy*dy <= radius*radius
                enclosed (x,y,z) = fits (x+w/2,r-y) && z > b && z < t
            if null holes /= null contents || not (all fits (concat holes))
                || not (all enclosed (concatMap vertices contents))
                then Left "Expected :openings-z within the caps and :inside within the box"
                else Right (Box w end edges radius holes contents)
    _ -> Left "Expected a rectangular profile from the lower left and a fitting :radius-z"

-- Revolve a meridian from the rear centre to the front rim. The last
-- finish covers the front disc. Only the two discs can carry artwork.
revolve :: [Edge] -> Either Text Section
revolve edges@(Edge (0,z0) _ : Edge (_,z1) _ : _ : _)
    | z0 == z1 && top > z0 && all ((> 0) . fst . point) (drop 1 edges) = do
        mapM_ checkBand (zip rings (drop 1 rings))
        if any foldsBack (zip3 rings (drop 1 rings) (drop 2 rings))
            then Left "Overlapping radial edges"
            else pure (Revolution (2 * maximum (map (fst . point) edges)) rings)
  where
    top = snd (point (last edges))
    rings = edges ++ [Edge (0,top) (Finish (color (finish (last edges))) [] [] Nothing Nothing)]
    foldsBack (Edge (r,z) _, Edge (s,w) _, Edge (t,u) _) =
        z == w && w == u && (s-r)*(t-s) < 0
    checkBand (Edge (r,z) f, Edge (s,w) _)
        | z > w || (r == s && z == w) = Left "Expected distinct rings in increasing Z order"
        | f.image /= Nothing = Left "Images require an extrusion"
        | f.pitch /= Nothing = Left "Pitch requires an extrusion"
        | r > 0 && s > 0 && not (null f.drawing && null f.marking) =
            Left "Only end discs accept artwork"
        | otherwise = Right ()
revolve _ = Left "Expected a rear centre, a rear rim and positive radii up to the front rim"

-- Ear clipping for simple concave sections. Both ends share the same triangles.
triangulate :: [Point] -> Either Text [(Point, Point, Point)]
triangulate ps
    | length ps < 3 = Left "A section needs at least three points"
    | any (uncurry (==)) (pairs ps) = Left "Zero-length profile edge"
    | otherwise = ears ps
  where
    cross (x,y) (a,b) (c,d) = (a-x)*(d-y) - (b-y)*(c-x)
    inside a b c p = all (>= -1e-10) [cross a b p, cross b c p, cross c a p]
    ears ring = case
        [ (a,b,c,rest)
        | (a:b:c:rest) <- take (length ring) (iterate rotate ring)
        , cross a b c > 1e-10
        , not (any (inside a b c) rest)
        ] of
        [] -> Left "Expected a simple counterclockwise YZ profile"
        ((a,b,c,[]):_) -> Right [(a,b,c)]
        ((a,b,c,rest):_) -> ((a,b,c):) <$> ears (a:c:rest)
    rotate [] = []
    rotate (x:xs) = xs ++ [x]
