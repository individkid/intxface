module Main where

import Naive
import Face
import Type
import System.Environment
import System.Random
import Data.IORef
import Data.Maybe
import qualified Data.Map as Map
import qualified Numeric.LinearAlgebra.Data as Matrix
import qualified GHC.Float as GHC

data State = State
 [Table] -- pseudolines
 Space -- sidednesses
 [Region] -- polytope
 [[Boundary]] -- vertices
 (Map.Map [Boundary] Int) -- backref

main :: IO ()
main = getArgs >>= mainF

mainF :: [String] -> IO ()
mainF [a] = do
 idx <- identWrap Type.Spacez a
 mainG (mkStdGen 0) (fromJust idx) (State [] [] [] [] Map.empty)
mainF [a,b] = do
 idx <- identWrap Type.Spacez a
 num <- newIORef b >>= hideInt
 mainG (mkStdGen (fromJust num)) (fromJust idx) (State [] [] [] [] Map.empty)

mainG :: RandomGen g => g -> Int -> State -> IO ()
mainG g fdx state = do
 change <- readChange fdx
 str <- newIORef ""
 showChange change str
 val <- readIORef str
 putStrLn val
 mainH g fdx state change

mainH :: RandomGen g => g -> Int -> State -> Change -> IO ()
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Planes Type.Towrite idx siz) (ChangeA5B5 val)) = let
 numeric = scalarToPlane idx a val
 symbolic = spaceFromPlanes 3 numeric
 subsets = mainK symbolic b c
 coins = mainI symbolic subsets d
 backs = mainJ coins e
 in mainG g fdx (State numeric symbolic subsets coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Halfs Type.Towrite idx siz) (ChangeA5B6 val)) = let
 symbolic = nestedToHalf idx b val
 numeric = planesFromSpace 3 symbolic
 subsets = mainK symbolic b c
 coins = mainI symbolic subsets d
 backs = mainJ coins e
 in mainG g fdx (State numeric symbolic subsets coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Subsets Type.Towrite idx siz) (ChangeA5B7 val)) = let
 subsets = intToSubset idx c val
 coins = mainI b subsets d
 backs = mainJ coins e
 in mainG g fdx (State a b subsets coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Coins Type.Towrite idx siz) (ChangeA5B8 val)) = let
 coins = listedToCoin idx d val
 backs = mainJ coins e
 in mainG g fdx (State a b c coins backs)
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Planes Type.Toread idx siz) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Planes Type.Toresp idx siz) (ChangeA5B5 val)) fdx
 mainG g fdx state where
 val = planeToAugment idx siz a
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Halfs Type.Toread idx siz) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Halfs Type.Toresp idx siz) (ChangeA5B6 val)) fdx
 mainG g fdx state where
 val = halfToNested idx siz b
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Subsets Type.Toread idx siz) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Subsets Type.Toresp idx siz) (ChangeA5B7 val)) fdx
 mainG g fdx state where
 val = subsetToInt idx siz c
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Coins Type.Toread idx siz) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Coins Type.Toresp idx siz) (ChangeA5B8 val)) fdx
 mainG g fdx state where
 val = coinToListed idx siz d
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Points Type.Toread idx siz) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Points Type.Toresp idx siz) (ChangeA5B9 val)) fdx
 mainG g fdx state where
 val = mainM idx siz a d
mainH g fdx state@(State a b c d e) (Change (ChangeA1 Type.Facets Type.Toread 0 0) ChangeA5Bs) = do
 writeChange (Change (ChangeA1 Type.Facets Type.Toresp 0 0) (ChangeA5B10 val)) fdx
 mainG g fdx state where
 val = map (\x -> Listed (ListedA1 (length x) x)) (mainN b c e)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Subsets Type.Toadd idx 0) ChangeA5Bs) = let
 corners = mainN b c e
 (boundary,region) = mainL b c d (corners !! idx)
 regions = mainLG b boundary region c
 coins = mainI b regions d
 backs = mainJ coins e
 in mainG g fdx (State a b regions coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Subsets Type.Tosub idx 0) ChangeA5Bs) = let
 corners = mainN b c e
 (boundary,region) = mainL b c d (corners !! idx)
 regions = mainLH region c
 coins = mainI b regions d
 backs = mainJ coins e
 in mainG g fdx (State a b regions coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Planes Type.Toform idx siz) (ChangeA5B11 val)) = let
 numeric = matrixToPlane idx a val
 symbolic = spaceFromPlanes 3 numeric
 subsets = mainK symbolic b c
 coins = mainI symbolic subsets d
 backs = mainJ coins e
 in mainG g fdx (State numeric symbolic subsets coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Planes Type.Torand idx siz) ChangeA5Bs) = let
 (numeric,h) = randomToPlane g idx a siz
 symbolic = spaceFromPlanes 3 numeric
 subsets = mainK symbolic b c
 coins = mainI symbolic subsets d
 backs = mainJ coins e
 in mainG h fdx (State numeric symbolic subsets coins backs)
mainH g fdx (State a b c d e) (Change (ChangeA1 Type.Subsets Type.Torand idx siz) (ChangeA5Bs)) = let
 (insets,h) = percentToSubset g not siz b
 (outsets,i) = percentToSubset h id idx b
 subsets = concat [insets,outsets]
 coins = mainI b subsets d
 backs = mainJ coins e
 in mainG i fdx (State a b subsets coins backs)
mainH _ _ _ _ = return ()

mainI :: Space -> [Region] -> [[Boundary]] -> [[Boundary]]
-- cumulative, append only
mainI space regions coins = let
 tofold = map (mainIF space regions) regions
 in foldr (Prelude.++) coins tofold
mainIF :: Space -> [Region] -> Region -> [[Boundary]]
mainIF space regions region = let
 attached = attachedBoundaries region space
 triplets = subsets 3 attached
 in filter (mainIG space regions) triplets
mainIG :: Space -> [Region] -> [Boundary] -> Bool
mainIG space regions boundaries = let
 attached = attachedRegions boundaries space
 shared = filter (\x -> elem x regions) attached
 count = length shared
 in (count /= 0) && (count /= (length regions))

mainJ :: [[Boundary]] -> (Map.Map [Boundary] Int) -> (Map.Map [Boundary] Int)
-- append or modify, never remove
mainJ coins backs = foldr (\(x,y) z -> Map.insert y x z) backs (zip [0..] coins)

mainK :: Space -> Space -> [Region] -> [Region]
-- change regions as little as possible
mainK symbolic b c = let
 place = spaceToPlace symbolic
 embed = embedSpace c (spaceToPlace b)
 in takeRegions embed place

mainL :: Space -> [Region] -> [[Boundary]] -> [Int] -> (Boundary,Region)
mainL space regions coins corners = let
 triplets = map (\x -> coins !! x) corners
 boundaries = foldr (Naive.++) [] triplets
 shared = foldr (Naive.+\) boundaries triplets
 attached = attachedRegions shared space
 in (head shared, head (filter (mainLF (length boundaries) boundaries space) attached))
mainLF :: Int -> [Boundary] -> Space -> Region -> Bool
mainLF total boundaries space region = (length ((attachedBoundaries region space) Naive.+\ boundaries)) == total
mainLG :: Space -> Boundary -> Region -> [Region] -> [Region]
mainLG space boundary region regions = ((oppositeOfRegion [boundary] region space):regions)
mainLH :: Region -> [Region] -> [Region]
mainLH region regions = filter (\x -> x /= region) regions

mainM :: Int -> Int -> [Table] -> [[Boundary]] -> [Number]
mainM idx siz planes coins = let
 nopoint = vectorToPoint (Matrix.vector [0.0,0.0,0.0])
 subcoins = take siz (drop idx coins)
 triples = map (\x -> map (\(Boundary y) -> planes !! y) x) subcoins
 points = map (\x -> fromMaybe nopoint (intersectPlanes 3 x)) triples
 in map (\x -> Number (NumberA1 (map GHC.double2Float (Matrix.toList x)))) points

mainN :: Space -> [Region] -> (Map.Map [Boundary] Int) -> [[Int]]
mainN space regions backs = let
 boundaries :: [Boundary] = boundariesOfSpace space
 pairs :: [(Region,Boundary)] = concat (map (\x -> map (\y -> (x,y)) (attachedBoundaries x space)) regions)
 polygons :: [(Region,Boundary)] = filter (\(x,y) -> not (elem (oppositeOfRegion [y] x space) regions)) pairs
 triangles :: [[[Boundary]]] = concat (map (mainNG space) (map (mainNF space regions) polygons))
 in map2 (\x -> fromMaybe 0 (Map.lookup x backs)) triangles
mainNF :: Space -> [Region] -> (Region,Boundary) -> [[Boundary]]
-- find corners of polygon
mainNF space regions (region,boundary) = let
 attached = attachedBoundaries region space
 triples = filter (\x -> elem boundary x) (subsets 2 attached)
 corners = filter (\x -> oppositeOfRegionExists x region space) triples
 in map (filter (\x -> x /= boundary)) corners
mainNG :: Space -> [[Boundary]] -> [[[Boundary]]]
-- find triangles of corners
mainNG _ [first,second,third] = [[first,second,third]]
mainNG space corners = let
 (first:second:rest) = corners
 ordered = zip [0..] (mainNH corners)
 one = foldr (\(x,y) z -> if (y == first) then x else z) 0 ordered
 other = foldr (\(x,y) z -> if (y == second) then x else z) 0 ordered
 before = map snd (filter (\(x,_) -> x == other || x <= one) ordered)
 after = map snd (filter (\(x,_) -> x == other || x >= one) ordered)
 in (mainNG space before) Prelude.++ (mainNG space after)
mainNH :: [[Boundary]] -> [[Boundary]]
-- successor shares boundaries with predecessor
mainNH vertices = let
 boundaries = foldr (Naive.++) [] vertices
 (boundary:_) = foldr (Naive.+\) boundaries vertices
 ((one:others):rest) = map (\x -> x Naive.\\ [boundary]) vertices
 corners = mainNK (mainNI ((one:others):rest)) (one,(one:others)) (one,(one:others)) []
 in map (\x -> boundary:x) corners
mainNI :: [[Boundary]] -> (Map.Map Boundary [[Boundary]])
-- map boundaries of corners to corner pairs
mainNI corners = foldr (\x a -> foldr (\y b -> mainNJ y x (Map.lookup y b) b) a x) Map.empty corners
mainNJ :: Boundary -> [Boundary] -> (Maybe [[Boundary]]) -> (Map.Map Boundary [[Boundary]]) -> (Map.Map Boundary [[Boundary]])
mainNJ boundary corner (Just sofar) backref = Map.insert boundary (corner:sofar) backref
mainNJ boundary corner Nothing backref = Map.insert boundary [corner] backref
mainNK :: (Map.Map Boundary [[Boundary]]) -> (Boundary,[Boundary]) -> (Boundary,[Boundary]) -> [[Boundary]] -> [[Boundary]]
-- recurse to find next tuple to append to list
mainNK backref first next@(boundary,corner) done
 | next == first = done
 | otherwise = mainNK backref first (other,found) (found:done) where
 found = head (filter (\x -> x /= corner) (fromMaybe [] (Map.lookup boundary backref)))
 other = head (filter (\x -> x /= boundary) found)

scalarToPlane :: Int -> [Table] -> [Augment] -> [Table]
scalarToPlane idx planes scalars
 | lim <= num = take idx planes Prelude.++ rep Prelude.++ drop lim planes
 | idx <= num = take idx planes Prelude.++ rep
 | otherwise = undefined where
 num = length planes; lim = idx + (length scalars)
 rep = map (\(Augment (AugmentA1 dim floats)) -> (Dimension dim,Matrix.fromList (map GHC.float2Double floats))) scalars
nestedToHalf :: Int -> Space -> [Nested] -> Space
nestedToHalf idx space nesteds
 | lim <= num = take idx space Prelude.++ rep Prelude.++ drop lim space
 | idx <= num = take idx space Prelude.++ rep
 | otherwise = undefined where
 num = length space; lim = idx + (length nesteds)
 rep = map (\(Nested (NestedA1 _ listeds)) -> map (\(Listed (ListedA1 _ vals)) -> map Region vals) listeds) nesteds
intToSubset :: Int -> [Region] -> [Int] -> [Region]
intToSubset idx subset vals
 | lim <= num = take idx subset Prelude.++ rep Prelude.++ drop lim subset
 | idx <= num = take idx subset Prelude.++ rep
 | otherwise = undefined where
 num = length subset; lim = idx + (length vals)
 rep = map Region vals
listedToCoin :: Int -> [[Boundary]] -> [Listed] -> [[Boundary]]
listedToCoin idx coins listeds
 | lim <= num = take idx coins Prelude.++ rep Prelude.++ drop lim coins
 | idx <= num = take idx coins Prelude.++ rep
 | otherwise = undefined where
 num = length coins; lim = idx + (length listeds)
 rep = map (\(Listed (ListedA1 _ vals)) -> map Boundary vals) listeds
planeToNumber :: Int -> Int -> [Plane] -> [Number]
planeToNumber idx siz planes = let
 num = length planes; lim = idx + siz
 sub = map (\x -> map GHC.double2Float (Matrix.toList x)) (drop num (take lim planes))
 in map (\x -> Number (NumberA1 x)) sub
planeToAugment :: Int -> Int -> [Table] -> [Augment]
planeToAugment idx siz planes = let
 num = length planes; lim = idx + siz
 sub = map (\(Dimension x,y) -> (x,map GHC.double2Float (Matrix.toList y))) (drop num (take lim planes))
 in map (\(x,y) -> Augment (AugmentA1 x y)) sub
halfToNested :: Int -> Int -> Space -> [Nested]
halfToNested idx siz space = let
 num = length space; lim = idx + siz
 sub = map (\z -> map (\y -> map (\(Region x) -> x) y) z) (drop num (take lim space))
 in map (\x -> Nested (NestedA1 (length x) (map (\y -> Listed (ListedA1 (length y) y)) x))) sub
subsetToInt :: Int -> Int -> [Region] -> [Int]
subsetToInt idx siz subset = let
 num = length subset; lim = idx + siz
 in map (\(Region x) -> x) (drop num (take lim subset))
coinToListed :: Int -> Int -> [[Boundary]] -> [Listed]
coinToListed idx siz coin = let
 num = length coin; lim = idx + siz
 sub = map (\y -> map (\(Boundary x) -> x) y) (drop num (take lim coin))
 in map (\x -> Listed (ListedA1 (length x) x)) sub
matrixToPlane :: Int -> [Table] -> [Modify] -> [Table]
matrixToPlane idx planes modifies
 | lim <= num = take idx planes Prelude.++ rep Prelude.++ drop lim planes
 | otherwise = undefined where
 num = length planes; lim = idx + (length modifies)
 mat :: Modify -> [Double]
 mat (Modify (ModifyA1 floats)) = map GHC.float2Double floats
 func :: (Modify,Table) -> Table
 func (val,cur) = transformPlane 3 (mat val) cur
 rep = map func (zip modifies (take num (drop idx planes)))
randomToPlane :: RandomGen g => g -> Int -> [Table] -> Int -> ([Table],g)
randomToPlane g idx planes siz
 | lim <= num = (take idx planes Prelude.++ rep Prelude.++ drop lim planes, h)
 | otherwise = undefined where
 num = length planes; lim = idx + siz
 (rep,h) = randomPlanes g 3 siz
percentToSubset :: RandomGen g => g -> (Bool -> Bool) -> Int -> Space -> ([Region],g)
percentToSubset g f per space = let
 bounds = boundariesOfSpace space
 regions = regionsOfSpace space
 onside = filter (\x -> f (oppositeOfRegionExists bounds x space)) regions
 onper :: Double = (fromIntegral per) / 100.0
 func :: RandomGen g => g -> (Bool,g)
 func g = let (a,h) = randomR (1.0,99.0) g in (a>onper,h)
 (onbool,h) = catalyze func g (length onside)
 in (map snd (filter fst (zip onbool onside)), h)
