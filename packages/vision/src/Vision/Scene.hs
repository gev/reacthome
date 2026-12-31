-- | Millimetres. X along the rail, Y up, Z towards the viewer.
module Vision.Scene where

import Data.List (sortOn, tails)
import Data.Set qualified as Set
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

data FaceMaterial = Matte | Glass | Metal | AnodizedAluminum | Aluminum | Plastic | Copper | Steel
    deriving (Eq, Ord, Show, Enum, Bounded)

-- Face-local contours. Depth is measured inward from the original surface,
-- so an island within a recess can rise back towards the viewer.
data Relief = Relief
    { outline :: Figure
    , depth :: Double
    , tint :: Text
    , wallColor :: Text
    , material :: FaceMaterial
    , wallMaterial :: FaceMaterial
    , children :: [Relief]
    } deriving (Eq, Ord, Show)

boundaryPoints :: Figure -> Either Text [Point]
boundaryPoints shape = case shape of
    Contours [ring] -> Right ring
    Circle (x,y) r -> Right [(x+r*cos a,y+r*sin a) | i <- [0..23 :: Int],
        let a = fromIntegral i * pi/12]
    _ -> Left "Expected a circle or a single contour"

-- Local U follows X, V follows the edge. The outward normal is -U cross V.
reliefRing :: Relief -> [Point]
reliefRing detail = case boundaryPoints detail.outline of
    Right ps -> if sum [x*v-y*u | ((x,y),(u,v)) <- pairs ps] > 0 then ps else reverse ps
    Left _ -> []

data Finish = Finish
    { color :: Text
    , drawing :: Drawing
    , marking :: Drawing
    , pitch :: Maybe Double
    , image :: Maybe FaceImage
    , faceMaterial :: FaceMaterial
    , relief :: [Relief]
    } deriving (Eq, Ord, Show)

-- | Finish applies from this vertex to the next (profile winds CCW).
data Edge = Edge { point :: Point, finish :: Finish }
    deriving (Eq, Ord, Show)

data Section = Section
    { width :: Double
    , endColor :: Text
    , profile :: [Edge]
    , endMaterial :: FaceMaterial
    }
    | Box
    { width :: Double
    , endColor :: Text
    , profile :: [Edge]
    , endMaterial :: FaceMaterial
    , radiusZ :: Double
    , openings :: [[Point]]
    , inside :: Scene
    }
    | Plate
    { width :: Double
    , endColor :: Text
    , profile :: [Edge]
    , footprint :: [[Point]]
    }
    | Revolution
    { width :: Double
    , profile :: [Edge]
    , metallic :: Bool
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
vertices (Part (Revolution _ rings _) (x,y,z) _) =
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
extrusion = extrusionWithMaterial Matte

extrusionWithMaterial :: FaceMaterial -> Double -> Text -> [Edge] -> Double -> [[Point]] -> Scene -> Either Text Section
extrusionWithMaterial _ w _ edges _ _ _
    | any invalid (pairs edges) = Left "Image insets must fit the face"
  where
    invalid (Edge (y,z) f, Edge (y',z') _) = case f.image of
        Just (FaceImage _ l t r b) ->
            l+r >= w || (t+b)^(2::Int) >= (y'-y)^(2::Int) + (z'-z)^(2::Int)
        Nothing -> False
extrusionWithMaterial material w end edges 0 [] [] = do
    _ <- triangulate (map point edges)
    pure (Section w end edges material)
extrusionWithMaterial material w end edges radius holes contents = case map point edges of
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
                else Right (Box w end edges material radius holes contents)
    _ -> Left "Expected a rectangular profile from the lower left and a fitting :radius-z"

-- Extrude an XY outline with through bores. Centre the local X span just
-- like an X extrusion, preserving the original coordinates via placement.
plate :: [Point] -> [[Point]] -> Double -> Text -> Text -> Text -> Drawing -> Either Text Part
plate outer holes h side base lid artwork =
    plateWithMarkings outer holes h side base lid artwork []

plateWithMarkings :: [Point] -> [[Point]] -> Double -> Text -> Text -> Text -> Drawing -> Drawing -> Either Text Part
plateWithMarkings = plateWithMaterial Matte Matte

plateWithMaterial :: FaceMaterial -> FaceMaterial -> [Point] -> [[Point]] -> Double -> Text -> Text -> Text
                  -> Drawing -> Drawing -> Either Text Part
plateWithMaterial material topMaterial outer holes h side base lid artwork underside = do
    let ring ccw ps =
            let area = sum [x*v-y*u | ((x,y),(u,v)) <- pairs ps]
            in if (area > 0) == ccw then ps else reverse ps
        (xs,ys) = unzip outer
        w = maximum xs - minimum xs
        cx = minimum xs + w/2
        lo = minimum ys
        hi = maximum ys
        center = map (\(x,y) -> (x-cx,y))
        loops = map center (ring True outer : map (ring False) holes)
        edge y z c ink finish = Edge (y,z) (Finish c [] ink Nothing Nothing finish [])
        edges = [edge lo 0 base underside material, edge hi 0 side [] material,
                 edge hi h lid artwork topMaterial, edge lo h side [] material]
    if h <= 0 || any ((< 3) . length) (outer:holes)
        then Left "Expected a positive height and closed contours"
        else do
            _ <- triangulatePlate loops
            pure (Part (Plate w side edges loops) (cx,0,0) False)

-- Revolve a meridian from the rear centre to the front rim. The last
-- finish covers the front disc. Only the two discs can carry artwork.
revolve :: [Edge] -> Either Text Section
revolve = revolveWithMetal False

revolveWithMetal :: Bool -> [Edge] -> Either Text Section
revolveWithMetal metal edges@(Edge (0,z0) _ : Edge (_,z1) _ : _ : _)
    | z0 == z1 && top > z0 && all ((> 0) . fst . point) (drop 1 edges) = do
        mapM_ checkBand (zip rings (drop 1 rings))
        if any foldsBack (zip3 rings (drop 1 rings) (drop 2 rings))
            then Left "Overlapping radial edges"
            else pure (Revolution (2 * maximum (map (fst . point) edges)) rings metal)
  where
    top = snd (point (last edges))
    lastFace = finish (last edges)
    rings = edges ++ [Edge (0,top) (Finish (color lastFace) [] [] Nothing Nothing lastFace.faceMaterial [])]
    foldsBack (Edge (r,z) _, Edge (s,w) _, Edge (t,u) _) =
        z == w && w == u && (s-r)*(t-s) < 0
    checkBand (Edge (r,z) f, Edge (s,w) _)
        | z > w || (r == s && z == w) = Left "Expected distinct rings in increasing Z order"
        | f.image /= Nothing = Left "Images require an extrusion"
        | f.pitch /= Nothing = Left "Pitch requires an extrusion"
        | r > 0 && s > 0 && not (null f.drawing && null f.marking) =
            Left "Only end discs accept artwork"
        | otherwise = Right ()
revolveWithMetal _ _ = Left "Expected a rear centre, a rear rim and positive radii up to the front rim"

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
        , not (any (\p -> p /= a && p /= b && p /= c && inside a b c p) rest)
        ] of
        [] -> Left "Expected a simple counterclockwise YZ profile"
        ((a,b,c,[]):_) -> Right [(a,b,c)]
        ((a,b,c,rest):_) -> ((a,b,c):) <$> ears (a:c:rest)
    rotate [] = []
    rotate (x:xs) = xs ++ [x]

-- Join each clockwise hole to a visible vertex. A bridge is walked both
-- ways on the cap and never becomes a side wall of the extrusion.
triangulatePlate :: [[Point]] -> Either Text [(Point, Point, Point)]
triangulatePlate [] = Left "Expected a plate outline"
triangulatePlate (rim:holes)
    | any ((< 3) . length) loops || length points /= Set.size (Set.fromList points)
        || any intersects (tails segments) =
        Left "Expected simple, disjoint contours"
    | any invalidHole holes =
        Left "Each hole must lie inside the outline and outside other holes"
    | otherwise = join rim (map rightmost (sortOn (negate . fst . maximum) holes))
  where
    loops = rim:holes
    points = concat loops
    segments = concatMap pairs loops
    invalidHole [] = True
    invalidHole ps@(p:_) = not (within rim p) ||
        any (\other -> other /= ps && within other p) holes
    intersects [] = False
    intersects (e:es) = any (crosses e) es
    turn (x,y) (u,v) (a,b) = (u-x)*(b-y) - (v-y)*(a-x)
    crosses (a,b) (c,d)
        | a == c || a == d || b == c || b == d = False
        | otherwise = straddles a b c d && straddles c d a b
    straddles a b c d =
        let p = turn a b c
            q = turn a b d
            between (x,y) (u,v) (s,t) = (s-x)*(s-u) <= 0 && (t-y)*(t-v) <= 0
        in p*q < 0 || (p == 0 && between a b c) || (q == 0 && between a b d)
    within ps (x,y) = odd (length [() | ((u,v),(s,t)) <- pairs ps,
        (v > y) /= (t > y), x < u + (s-u)*(y-v)/(t-v)])
    rightmost ps = let (a,b) = break (== maximum ps) ps in b ++ a
    join ps [] = triangulate ps
    join ps (qs:rest) = case bridges of
        [] -> Left "Cannot bridge the plate opening"
        (p,q,ring):_ ->
            let (a,b) = break (== p) ps in join (a ++ [p] ++ ring ++ [q] ++ b) rest
      where
        -- A row of sockets can hide every unused vertex from the rightmost
        -- corner. Try the other corners without changing the ring winding.
        bridges = [(p,q,ring) | i <- [0..length qs-1],
            let (before,after) = splitAt i qs
                ring = after ++ before,
            q:_ <- [ring], p <- sortOn (distance q) ps, visible q p]
        distance (x,y) (u,v) = (x-u)^(2::Int)+(y-v)^(2::Int)
        visible q@(x,y) p@(u,v) =
            let mid = ((u+x)/2,(v+y)/2)
            in length (filter (== p) ps) == 1 && within rim mid &&
               not (any (\hole -> within hole mid) holes) &&
               not (any (crosses (q,p)) (pairs ps ++ segments))
