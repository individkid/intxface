module Main where

import Naive
import Face
import Type
import System.Environment
import System.Random
import Data.IORef
import Data.Maybe
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Numeric.LinearAlgebra.Data as Matrix
import qualified GHC.Float as GHC
import qualified Data.List as List

data State = Numerical Dimension [Region] [Table] | Symbolic Dimension [Region] Space

-- state accessors
stateToPlanes :: State -> [Table]
stateToPlanes (Symbolic (Dimension d) _ s) = planesFromSpace d s
stateToPlanes (Numerical _ _ s) = s

stateToSpace :: State -> Space
stateToSpace (Symbolic _ _ s) = s
stateToSpace (Numerical (Dimension d) _ s) = spaceFromPlanes d s

stateToDual :: State -> Dual
stateToDual s = spaceToDual (stateToSpace s)

stateToDimension :: State -> Int
stateToDimension (Symbolic (Dimension n) _ _) = n
stateToDimension (Numerical (Dimension n) _ _) = n

stateToSubset :: State -> [Region]
stateToSubset (Symbolic _ p _) = p
stateToSubset (Numerical _ p _) = p

-- space accessors
stateToBoundaries :: State -> [Boundary]
stateToBoundaries s = boundariesOfSpace (stateToSpace s)

stateToRegions :: State -> [Region]
stateToRegions s = regionsOfSpace (stateToSpace s)

stateToVertices :: State -> [[Boundary]]
-- vertices are ordered by last boundary first, so adding a new boundary adds to end of vertex list
stateToVertices s = let
 rev = verticesOfBoundaries (stateToDimension s) (stateToBoundaries s)
 in List.sortBy stateToVerticesF rev
stateToVerticesF :: [Boundary] -> [Boundary] -> Ordering
stateToVerticesF u v = compare (reverse u) (reverse v)

-- mapped accessors
stateToPlaneMap :: State -> Map.Map Table Int
stateToPlaneMap s = Map.fromList (zip (stateToPlanes s) (iterate (1+) 0))

stateToRegionMap :: State -> Map.Map Region Int
stateToRegionMap s = Map.fromList (zip (stateToRegions s) (iterate (1+) 0))

stateToVertexMap :: State -> Map.Map [Boundary] Int
stateToVertexMap s = Map.fromList (zip (stateToVertices s) (iterate (1+) 0))

stateToFacetMap :: State -> Map.Map [Vertec] Int
-- with new vertices from new boundary added to end,
-- new facets are added to end also,
-- because stateToFacets is depth first with fixed number of facets per vertex.
-- existing facets will not change,
-- because new vertices will never be the smallest ones.
-- TODO check these assumptions by making them.
stateToFacetMap s = Map.fromList (zip (stateToFacets s) (iterate (1+) 0))

stateToMemberSet :: State -> Set.Set Region
stateToMemberSet s = Set.fromList (stateToSubset s)

stateToOpaqueSet :: State -> Set.Set Facet
stateToOpaqueSet s = Set.fromList (map (Facet . snd) (filter fst (zip (stateToOpaques s) (iterate (1+) 0))))

stateToPlanezMap :: State -> Map.Map Int Table
stateToPlanezMap s = Map.fromList (zip (iterate (1+) 0) (stateToPlanes s))

stateToRegionzMap :: State -> Map.Map Int Region
stateToRegionzMap s = Map.fromList (zip (iterate (1+) 0) (stateToRegions s))

stateToVertexzMap :: State -> Map.Map Int [Boundary]
stateToVertexzMap s = Map.fromList (zip (iterate (1+) 0) (stateToVertices s))

stateToFacetzMap :: State -> Map.Map Int [Vertec]
stateToFacetzMap s = Map.fromList (zip (iterate (1+) 0) (stateToFacets s))

stateToPlane :: State -> Table -> Int
stateToPlane s k = (stateToPlaneMap s) Map.! k

stateToRegion :: State -> Region -> Int
stateToRegion s k = (stateToRegionMap s) Map.! k

stateToVertex :: State -> [Boundary] -> Int
stateToVertex s k = (stateToVertexMap s) Map.! k

stateToFacet :: State -> [Vertec] -> Int
stateToFacet s k = (stateToFacetMap s) Map.! k

stateToMember :: State -> Region -> Bool
stateToMember s k = elem k (stateToMemberSet s)

stateToOpaque :: State -> Facet -> Bool
stateToOpaque s k = elem k (stateToOpaqueSet s)

stateToPlanez :: State -> Int -> Table
stateToPlanez s k = (stateToPlanezMap s) Map.! k

stateToRegionz :: State -> Int -> Region
stateToRegionz s k = (stateToRegionzMap s) Map.! k

stateToVertexz :: State -> Int -> [Boundary]
stateToVertexz s k = (stateToVertexzMap s) Map.! k

stateToFacetz :: State -> Int -> [Vertec]
stateToFacetz s k = (stateToFacetzMap s) Map.! k

-- topology accessors
stateToPoints :: State -> [Point]
stateToPoints s = let tables = stateToPointsG (stateToPlanez s) (stateToVertices s)
 in stateToPointsF (stateToDimension s) tables
stateToPointsF :: Int -> [[Table]] -> [Point]
stateToPointsF d w = map (\v -> fromMaybe (vectorToPoint (Matrix.vector [0.0,0.0,0.0])) (intersectPlanes d v)) w
stateToPointsG :: (Int -> Table) -> [[Boundary]] -> [[Table]]
stateToPointsG f w = map2 (\(Boundary x) -> f x) w

stateToFacets :: State -> [[Vertec]] -- covering simplical facets -- vetices * (2 * n) * (2 * (n-1)) * ... * (2 * 2)
stateToFacets s = let
 pairs :: [([Vertec],[Boundary])] = map (\x -> ([],x)) (stateToVertices s)
 reslt :: [([Vertec],[Boundary])]= concatMap (stateToFacetsI s) pairs
 in map (\(w,[]) -> w) reslt
stateToFacetsI :: State -> ([Vertec],[Boundary]) -> [([Vertec],[Boundary])]
stateToFacetsI s (w,[]) = [(w,[])]
stateToFacetsI s (w,b) = let
 regions = stateToFacetsJ s w
 vertecs = map (stateToFacetsF s w b) regions
 in concatMap (\(v,a) -> stateToFacetsI s (v:w,b\\[a])) [(v,a) | v <- w, a <- b]
stateToFacetsJ :: State -> [Vertec] -> [Region] -- regions attached to subfacets
stateToFacetsJ s w = let
 regions :: [[Region]] = map (stateToFacetsK s) w
 in Naive.fold' (\x y -> x +\ y) (tail regions) (head regions)
stateToFacetsK :: State -> Vertec -> [Region] -- regions attached to subfacet
stateToFacetsK s (Vertec v) = let
 bounds = stateToVertexz s v
 space = stateToSpace s
 in attachedRegions bounds space
stateToFacetsF :: State -> [Vertec] -> [Boundary] -> Region -> Vertec
-- extend boundaries to smallest other corner vertex
-- assume vertices are corners of region, boundaries are attached to region, and vertices are on boundaries
-- for example in 3 dimensions, 0 vertices 3 boundaries, there is one and only one vertex
-- for example in 3 dimensions, 1 vertex 2 boundaries, there is one and only one other corner of the region
-- for example in 3 dimensions, 2 vertices 1 boundary, there is at least one other corner of the region
-- for example in 3 dimensions, 3 vertices 0 boundaries, there is at least one other corner of the region
stateToFacetsF s v b r = let
 corners = attachedFacets (stateToDimension s) r (stateToSpace s)
 shareds = filter (stateToFacetsG b) corners
 others = filter (stateToFacetsH shareds) corners
 in Vertec (stateToVertex s (minimum others)) -- if attachedFacets produces sorted then can use head
stateToFacetsG :: [Boundary] -> [Boundary] -> Bool
stateToFacetsG b v = (v +\ b) == b
stateToFacetsH :: [[Boundary]] -> [Boundary] -> Bool
stateToFacetsH w v = not (any (v ==) w)

stateToAttached :: State -> Facet -> [Region]
stateToAttached s w = stateToFacetsJ s (stateToFacetz s ((\(Facet x) -> x) w))

stateToMembers :: State -> [Bool]
stateToMembers s = map (\x -> stateToMember s x) (stateToRegions s)

stateToOpaques :: State -> [Bool]
stateToOpaques s = map (stateToOpaquesF s) (stateToFacets s)
stateToOpaquesF :: State -> [Vertec] -> Bool
stateToOpaquesF s w = let
 [left,right] = stateToFacetsJ s w
 in (stateToMember s left) /= (stateToMember s right)

main :: IO ()
main = getArgs >>= mainF

mainF :: [String] -> IO ()
mainF [a] = do
 idx <- identWrap Type.Spacez a
 mainG (mkStdGen 0) (fromJust idx) (Numerical (Dimension 3) [] [])
mainF [a,b] = do
 idx <- identWrap Type.Spacez a
 dim <- newIORef b >>= hideInt
 mainG (mkStdGen 0) (fromJust idx) (Numerical (Dimension (fromJust dim)) [] [])
mainF [a,b,c] = do
 idx <- identWrap Type.Spacez a
 dim <- newIORef b >>= hideInt
 num <- newIORef c >>= hideInt
 mainG (mkStdGen (fromJust num)) (fromJust idx) (Numerical (Dimension (fromJust dim)) [] [])

mainG :: RandomGen g => g -> Int -> State -> IO ()
mainG g fdx state = do
 change <- readChange fdx
 str <- newIORef ""
 showChange change str
 val <- readIORef str
 putStrLn val
 mainH g fdx state change

mainH :: RandomGen g => g -> Int -> State -> Change -> IO ()
-- rand fill
mainH g fdx s (Change (ChangeA1 Type.Planes Type.Torand idx siz) ChangeA5Bs) = let
 (mid,h) = randomPlanes g (stateToDimension s) siz
 in mainI h fdx s idx siz mid
mainH g fdx s (Change (ChangeA1 Type.Subsets Type.Tofill _ _) ChangeA5Bs) = let
 space = stateToSpace s
 bounds = boundariesOfSpace space
 regions = regionsOfSpace space
 inside = filter (\x -> oppositeOfRegionExists bounds x space) regions
 state = case s of {(Numerical d _ s) -> Numerical d inside s; (Symbolic d _ s) -> Symbolic d inside s}
 in mainG g fdx state
-- write
mainH g fdx s (Change (ChangeA1 Type.Planes Type.Towrite idx siz) (ChangeA5B5 val)) = let
 mid = map (\(Augment (AugmentA1 n p)) -> (Dimension n, Matrix.fromList (map GHC.float2Double p))) val
 in mainI g fdx s idx siz mid
mainH g fdx s (Change (ChangeA1 Type.Halfs Type.Towrite idx siz) (ChangeA5B8 val)) = undefined
mainH g fdx s (Change (ChangeA1 Type.Duals Type.Towrite idx siz) (ChangeA5B8 val)) = undefined
mainH g fdx s (Change (ChangeA1 Type.Subsets Type.Towrite idx siz) (ChangeA5B11 val)) = let
 regions = checkSort (onsert (stateToSubset s) idx (map Region val))
 state = case s of {(Numerical d _ s) -> Numerical d regions s; (Symbolic d _ s) -> Symbolic d regions s}
 in mainG g fdx state
-- read
mainH g fdx s (Change (ChangeA1 Type.Planes Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Points Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Forms Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Halfs Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Duals Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Coins Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Facets Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Subsets Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Members Type.Toread idx siz) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Opaques Type.Toread idx siz) ChangeA5Bs) = undefined
-- invalid
mainH g fdx s (Change (ChangeA1 _ Type.Toresp _ _) _) = undefined
-- add sub
mainH g fdx s (Change (ChangeA1 Type.Facets Type.Toadd 0 siz) (ChangeA5B10 listeds)) = let
 space = mainJ s listeds (Naive.++)
 changes = concatMap (mainK s space) [False,True]
 in mapM_ (\x -> writeChange x fdx) changes >> mainG g fdx space
mainH g fdx s (Change (ChangeA1 Type.Facets Type.Tosub 0 siz) (ChangeA5B10 listeds)) = let
 space = mainJ s listeds (Naive.\\)
 changes = concatMap (mainK s space) [False,True]
 in mapM_ (\x -> writeChange x fdx) changes >> mainG g fdx space
-- fine form
mainH g fdx s (Change (ChangeA1 Type.Points Type.Tofine _ siz) (ChangeA5B6 val)) = undefined
mainH g fdx s (Change (ChangeA1 Type.Points Type.Toform idx siz) (ChangeA5B7 val)) = undefined
-- all
mainH g fdx s (Change (ChangeA1 Type.Planes Type.Toall _ _) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Points Type.Toall _ _) ChangeA5Bs) = let
 points = stateToPoints s
 doubles = map Matrix.toList points
 floats = map2 GHC.double2Float doubles
 numbers = map (\x -> Number (NumberA1 x)) floats
 change = Change (ChangeA1 Type.Points Type.Toresp 0 (length numbers)) (ChangeA5B6 numbers)
 in writeChange change fdx >> mainG g fdx s
mainH g fdx s (Change (ChangeA1 Type.Forms Type.Toall _ _) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Halfs Type.Toall _ _) ChangeA5Bs) = let
 space = stateToSpace s
 numbers = map3 (\(Region x) -> x) space
 paireds = map2 (\x -> Paired (PairedA1 (length x) x)) numbers
 nesteds = map (\[x,y] -> Nested (NestedA1 x y)) paireds
 change = Change (ChangeA1 Type.Halfs Type.Toresp 0 (length nesteds)) (ChangeA5B8 nesteds)
 in writeChange change fdx >> mainG g fdx s
mainH g fdx s (Change (ChangeA1 Type.Duals Type.Toall _ _) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Coins Type.Toall _ _) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Facets Type.Toall _ _) ChangeA5Bs) = let
 facets = stateToFacets s
 numbers = map2 (\(Vertec x) -> x) facets
 listeds = map (\x -> Listed (ListedA1 x)) numbers
 change = Change (ChangeA1 Type.Facets Type.Toresp 0 (length listeds)) (ChangeA5B10 listeds)
 in writeChange change fdx >> mainG g fdx s
mainH g fdx s (Change (ChangeA1 Type.Subsets Type.Toall _ _) ChangeA5Bs) = undefined
mainH g fdx s (Change (ChangeA1 Type.Members Type.Toall _ _) ChangeA5Bs) = let
 members = stateToMembers s
 numbers = map (\x -> if x then 1 else 0) members
 change = Change (ChangeA1 Type.Members Type.Toresp 0 (length numbers)) (ChangeA5B12 numbers)
 in writeChange change fdx >> mainG g fdx s
mainH g fdx s (Change (ChangeA1 Type.Opaques Type.Toall _ _) ChangeA5Bs) = let
 opaques = stateToOpaques s
 numbers = map (\x -> if x then 1 else 0) opaques
 change = Change (ChangeA1 Type.Opaques Type.Toresp 0 (length numbers)) (ChangeA5B12 numbers)
 in writeChange change fdx >> mainG g fdx s
-- invalid
mainH _ _ _ _ = return ()

mainI :: RandomGen g => g -> Int -> State -> Int -> Int -> [Table] -> IO ()
mainI g fdx s idx siz mid = let
 dim = stateToDimension s
 planes = stateToPlanes s
 repl = onsert planes idx mid
 src = spaceToPlace (stateToSpace s)
 dst = spaceToPlace (spaceFromPlanes dim repl)
 poly = stateToSubset s
 regs = takeRegions (map (\(b,c) -> (b, map (poly+\) c)) src) dst
 in mainG g fdx (Numerical (Dimension dim) regs repl)

mainJ :: State -> [Listed] -> ([Region] -> [Region] -> [Region]) -> State
mainJ s listeds f = let
 numbers = map (\(Listed (ListedA1 x)) -> x) listeds
 vertecs = map2 Vertec numbers
 indices = map (stateToFacet s) vertecs
 facets = map Facet indices
 regions = f (stateToSubset s) (concatMap (stateToAttached s) facets)
 in case s of {(Numerical d _ s) -> Numerical d regions s; (Symbolic d _ s) -> Symbolic d regions s}

mainK :: State -> State -> Bool -> [Change]
mainK s t a = let
 fun = if a then (\(y,z) -> z && (not y)) else (\(y,z) -> y && (not z))
 num = if a then 1 else 0
 left = stateToOpaques s
 right = stateToOpaques t
 pairs :: [(Int,(Bool,Bool))] = zip (iterate (1+) 0) (zip left right)
 indices = map fst (filter (\(x,p) -> fun p) pairs)
 in map (\x -> Change (ChangeA1 Type.Opaques Type.Toresp x 1) (ChangeA5B12 [num])) indices
