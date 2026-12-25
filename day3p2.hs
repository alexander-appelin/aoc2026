module Day3 where
import Data.Map(Map)
import qualified Data.Map as Map


main :: IO()
main = do
    input <- readFile "inputs/day3.txt"
    let zipped = zipWith (\ i row -> (i, zip ([0 .. ] :: [Int]) row)) ([0..]::[Int]) (lines input)
    let side = length $ lines input
    print $ solve2 (createMap zipped)


solve2 :: Map (Int, Int) Char -> Int
solve2 maps = length [v | (Just v) <- [sqsFromSide key1 key2 maps| key1<- Map.keys maps,key2 <- Map.keys maps]]


sqsFromSide :: (Int, Int) -> (Int, Int) -> Map (Int,Int) Char -> Maybe [(Int, Int)]
sqsFromSide p1@(y1, x1) p2@(y2,x2) maps = do
    let deltaY = y2 - y1
    let deltaX = x1 - x2
    let (trx, try) = (x1 + deltaY, y1 + deltaX)
    let (brx, bry) = (trx -deltaX, try + deltaY)
    if deltaX < 0 || deltaY <= 0 then Nothing else do
        _ <- Map.lookup (try, trx) maps
        _ <- Map.lookup (bry, brx) maps
        return [p1, p2, (trx, try), (brx, bry) ]


createMap :: [(Int, [(Int, Char)])] -> Map (Int, Int) Char
createMap rows =  Map.fromList $ [valid | valid@(_, '#') <-concatMap (\(y,r) ->  map (\(x, c) -> ((y, x), c)) r) rows]