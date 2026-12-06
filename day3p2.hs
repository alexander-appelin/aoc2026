module Day3 where
import Data.Map(Map)
import qualified Data.Map as Map
import Data.Foldable1 (foldl1', foldr1')
import Debug.Trace (traceShow)
import Data.List

type Maps = (Map Int [Int], Map Int [Int])

main :: IO()
main = do
    input <- readFile "inputs/day3.txt"
    let zipped = zipWith (\ i row -> (i, zip ([0 .. ] :: [Int]) row)) ([0..]::[Int]) (lines input)
    let side = length $ lines input
    let side2 = length $ head (lines input )
    print (solve2 (createMap zipped) side)


solve2 :: Map (Int, Int) Char -> Int -> Int
solve2 maps side = length [v | (Just v) <- [sqsFromSide key1 key2 maps| key1<- Map.keys maps,key2 <- Map.keys maps]]


sqsFromSide :: (Int, Int) -> (Int, Int) -> Map (Int,Int) Char -> Maybe [(Int, Int)]
sqsFromSide p1@(y1, x1) p2@(y2,x2) maps = do
    let deltaY = y2 - y1
    let deltaX = x1 - x2
    let (trx, try) = (x1 + deltaY, y1 + deltaX)
    let (brx, bry) = (trx -deltaX, try + deltaY)
    if deltaX < 0 || deltaY <= 0 then Nothing else do
        xs1 <- Map.lookup (try, trx) maps
        xs2 <-  Map.lookup (bry, brx) maps
        return [p1, p2, (trx, try), (brx, bry) ]


createMap :: [(Int, [(Int, Char)])] -> Map (Int, Int) Char
createMap rows =  Map.fromList $ [valid | valid@(_, '#') <-concatMap (\(y,r) ->  map (\(x, c) -> ((y, x), c)) r) rows]

addRowToMap :: [(Int, (Int, Char))] -> Maps
addRowToMap  = foldr addToMap (Map.empty, Map.empty)

addToMap :: (Int, (Int, Char)) -> Maps -> Maps
addToMap (y, (x, '#')) (yMap, xMap) = (Map.insertWith (++) y [x] yMap, Map.insertWith (++) x [y] xMap)
addToMap _ acc = acc