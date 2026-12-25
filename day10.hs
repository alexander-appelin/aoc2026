module Day10 where
import Data.List.Split (splitOn)
import Data.Function
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Maybe (fromJust)
import Debug.Trace (traceShow)
import Data.List

main :: IO()
main = do
    input <-  readFile "inputs/day10.txt"
    let regions = splitOn "\n\n" input
    let regionMaps = map toMatrix regions
    --putStr $ unlines $ unenumerate (Map.toList (head regionMaps))
    print $ p1 regionMaps

type Pos = (Integer,Integer)

type Visited = Set Pos

type BackPointers = Map Pos Pos

type Matrix = Map Pos Char


toMatrix :: String -> Matrix
toMatrix str = Map.fromList $ concat $ zipWith (\rowN row -> map (\(col, char) -> ((rowN, col), char)) row) [0..] (map (zip [0..]) (lines str))

unenumerate :: [((Integer, Integer), Char)] -> [String]
unenumerate = map (map snd) . groupBy ((==) `on` (fst . fst))

p1 :: [Matrix] -> Integer
p1 regions = product $ map solveRegion regions

solveRegion :: Matrix -> Integer
solveRegion m = sum times 
    where
        starts = findStarts m
        times = map (bfs m) starts 

findStarts :: Matrix -> [Pos]
findStarts m = map fst $ filter ((=='@') . snd) (Map.toList m)

adj :: [Pos]
adj = [(-1,0), (0,1), (1,0), (0,-1)]

addPos :: Pos -> Pos -> Pos
addPos (x1,y1) (x2, y2) = (x1+x2, y1+y2)

outGoingEdges :: Matrix -> Pos -> [Pos]
outGoingEdges m p = filter (\x -> case Map.lookup x m of
    Nothing -> False
    Just c -> c == '.' || c=='S'
        ) (map (addPos p)adj)


backTrackFrom :: BackPointers -> Pos -> Integer
backTrackFrom backP p = if before == (-1,-1) then 0 else 1 + backTrackFrom backP before
    where
        before = fromJust $ Map.lookup p backP


bfs :: Matrix -> Pos -> Integer
bfs m start = backTrackFrom spt goal
    where
        (spt, goal) = go [(start, (-1,-1))] Set.empty Map.empty
        go :: [(Pos, Pos)] -> Visited ->  BackPointers -> (BackPointers, Pos)
        go ((back@(next, from)):rest) visited backP
            | Set.member next visited = go rest visited backP
            | fromJust (Map.lookup next m) == 'S' = ((Map.insert next from backP), next)
            | otherwise = let adds = map (,next)(outGoingEdges m next) 
                            in go (rest ++ adds) (Set.insert next visited) (Map.insert next from backP)
            


