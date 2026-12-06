module Day6 where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.List.Split
import qualified Data.List.Split as L
import Debug.Trace (traceShow, traceShowId)
import Data.List
import Data.Maybe
import Data.Graph (graphFromEdges)
import Control.Arrow (ArrowChoice(right))
import qualified Data.IntMap as M
import GHC.Generics (Generic(from))

type AdjM = Map Int [Int]
type Lights = Map (Int, Int) Int

main :: IO()
main = do
    input <- readFile "inputs/day6.txt"
    let adjM =  createMap $ lines input
    let side= round $ sqrt $ fromIntegral $ length $ Map.keys adjM
    let mid = side `div` 2
    let res = foldl (addDepth adjM) (buildOuter adjM) [1..mid]
    print $ Map.lookup (mid,mid) res    
    print $ p2 adjM




createMap :: [String] -> AdjM
createMap  = foldr addRow Map.empty

buildOuter :: AdjM ->  Lights
buildOuter am = initL
    where
        (Just (corner, under:right:_)) = find ((==2) . length . snd) $  Map.toList am
        initL :: Lights = Map.fromAscList [((0,0), corner), ((0,1), right), ((1,0), under)]

addDepth :: AdjM ->Lights -> Int -> Lights
addDepth adjM lights depth = Map.union added lights
    where
        Just above = Map.lookup (depth -1, depth) lights
        Just left =  Map.lookup (depth, depth -1) lights
        Just aboveS = Map.lookup above adjM
        Just leftS = Map.lookup left adjM
        Just before = Map.lookup (depth-1, depth-1) lights
        (share:_):_ =  filter (notElem before ) $ filter ((==2). length) $ group $ sort (aboveS ++ leftS)
        Just shareS = Map.lookup share adjM
        right:under:_ = filter (\x -> x/=above && x/= left) shareS
        added =  Map.fromList [((depth, depth), share), ((depth, depth +1), right), ((depth+1, depth),under)]

sideLen :: Int
sideLen = 41 -- 41

sideLenMinus = sideLen -1

p2 :: AdjM -> Maybe (Int, Int)
p2 am = fromJust $ find (isJust) $ map (checkVersion . (buildInnerAll am ) . (buildOuterFull am) . buildStart) allvariations
    where
    corners = filter ((==2) . length . snd) $  Map.toList am    
    allvariations = concat $ map (\(c, adj) -> [(c,adj), (c,reverse adj)]) corners

buildStart :: (Int, [Int]) -> Lights
buildStart (c, under:right:_) =  Map.fromAscList [((0,0), c), ((0,1), right), ((1,0), under)]

checkVersion :: Lights -> Maybe (Int, Int)
checkVersion lights = if length (group deltas) ==1 then Just (addPos pos2026c diff) else Nothing
    where
        Just (pos1, _) = find ((==1).snd) $ Map.toList  lights
        pos1c = toCartesian pos1
        Just (pos2, _) = find ((==2).snd) $ Map.toList  lights
        pos2c = toCartesian pos2
        Just (pos3, _) = find ((==3).snd) $ Map.toList  lights
        pos3c = toCartesian pos3
        Just (pos2026, _) = find ((==2026).snd) $ Map.toList  lights
        pos2026c = toCartesian pos2026 
        deltas = [deltaManhat pos1c (47,30), deltaManhat pos2c (29,59), deltaManhat pos3c (56,35)]
        addPos (x1,y1) (x2,y2) = (x1+x2, y1+y2)
        minPos (x1,y1) (x2,y2) = (x1-x2, y1-y2)
        diff = minPos (47,30) pos1c


deltaManhat :: (Int, Int) -> (Int, Int) -> Int
deltaManhat (a,b) (x,y) = abs (a-x) +abs(b-y)

toCartesian :: (Int, Int)-> (Int, Int)
toCartesian (x, y) =(y, sideLenMinus -x) 

buildOuterFull :: AdjM -> Lights -> Lights
buildOuterFull am lights = below
    where
        above = buildRow am lights beforeA (0,)
        left = buildRow am above beforeL (,0)
        right = buildRow am left beforeR (,sideLen-1)
        below = buildRow am right beforeU (sideLen-1,)

beforeL :: (Int,Int) -> (Int,Int)
beforeL (0,0) = (0,1)
beforeL (a,b) = (a-1, b)

beforeA :: (Int,Int) -> (Int,Int)
beforeA (0,0) = (1,0)
beforeA (a,b) = (a, b-1)

beforeR :: (Int,Int) -> (Int,Int)
beforeR (0,sideLenMinus) = (0,sideLenMinus -1)
beforeR (a,b) = (a-1, b)

beforeU :: (Int,Int) -> (Int,Int)
beforeU (sideLenMinus,0) = (sideLenMinus -1,0)
beforeU (a,b) = (a, b-1)

buildFull :: AdjM -> Lights
buildFull am = buildInnerAll am $ buildOuterFull am $ buildOuter am

buildInnerAll:: AdjM -> Lights -> Lights
buildInnerAll am lights = foldl (buildInnerRow am) lights [1..sideLenMinus-1] 

buildInnerRow :: AdjM -> Lights -> Int -> Lights
buildInnerRow am lights layer = foldl (buildInnerPos am ) lights  (map (layer,)[1..sideLenMinus -1])  
    
buildInnerPos :: AdjM -> Lights -> (Int, Int) -> Lights
buildInnerPos am lights (row, col) = Map.insert (row,col) share lights 
    where
        Just above = Map.lookup (row -1, col) lights
        Just left =  Map.lookup (row, col -1) lights
        Just aboveS = Map.lookup above am
        Just leftS = Map.lookup left am
        Just before = Map.lookup (row-1, col-1) lights
        (share:_):_ =  filter (notElem before ) $ filter ((==2). length) $ group $ sort (aboveS ++ leftS)
        --Just shareS = Map.lookup share am
        --right:under:_ = filter (\x -> x/=above && x/= left) shareS
        --added =  Map.fromList [((depth, depth), share), ((depth, depth +1), right), ((depth+1, depth),under)]


buildRow :: AdjM -> Lights -> ((Int, Int) -> (Int,Int)) -> (Int -> (Int, Int)) ->Lights
buildRow am lights fback fpos= foldl (addHorizontal am fback) lights (map fpos[1..sideLen -1])

addHorizontal :: AdjM -> ((Int, Int) -> (Int,Int)) -> Lights ->(Int,Int) -> Lights
addHorizontal am f lights  pos = Map.insert pos next lights
    where
        Just before = Map.lookup (f pos) lights
        Just before2 = Map.lookup (f(f pos)) lights
        Just beforeS = Map.lookup before am
        next:_ =filter ((<=3).length .fromJust . flip Map.lookup am  )$ delete before2 beforeS


addRow :: String -> AdjM -> AdjM
addRow row m = foldr (addBoth . (from, )) m tos
    where
        (l, r) = break (=='-') row
        from = read l :: Int
        tos  =  map read $ L.splitOn "," $ tail r
        addBoth (a, b) accm = Map.insertWith (++) b [a] (Map.insertWith (++) a [b] accm)