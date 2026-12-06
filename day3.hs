
{- HLINT ignore "Fuse foldr/map" -}
{- HLINT ignore "Use catMaybes" -}
module Day3 where
import Data.Map(Map)
import qualified Data.Map as Map
import Data.Foldable1 (foldl1', foldr1')
import Debug.Trace (traceShow)
import Data.List

type Maps = (Map Int [Int], Map Int [Int])

enumerate :: [[a]] -> [[(a, Int, Int)]]
enumerate xs = undefined

--cursed solution dont read
main :: IO()
main = do
    input <- readFile "inputs/day3.txt"
    let zipped = zipWith (\ i row -> (i, zip ([0 .. ] :: [Int]) row)) ([0..]::[Int]) (lines input)
    let side = length $ lines input
    let side2 = length $ head (lines input)

    print $ "p1: " ++ show ( solve (createMap zipped) side)
    --p2 in da3p2.hs

solve :: Maps ->Int -> Int
solve maps side = length $ filter ((0 /=) . length ) $ concat $ sqs
    where
        sqs = [sq | Just sq <- map (\x -> sqsInRow x maps) [0..side]]


sqsInRow :: Int -> Maps -> Maybe [[(Int, Int)]]
sqsInRow row maps@(ym, xm) = do
    xs <- Map.lookup row ym
    let sqs = [sq | Just sq <- map (\x -> sqsFromPos row x maps) xs]
    return $ concat sqs


sqsFromPos :: Int -> Int -> Maps -> Maybe [[(Int, Int)]]
sqsFromPos y x maps@(ym, xm) = do
    ys <- Map.lookup x xm
    let sqs = [sq | Just sq <- map (\y2 -> sqsFromSide (y, x) (y2, x) maps) (tail $ dropWhile (/= y) ys)]
    return sqs

sqsFromSide :: (Int, Int) -> (Int, Int) -> Maps -> Maybe [(Int, Int)]
sqsFromSide p1@(y1, x1) p2@(y2, _) (ym,xm) = do
    let delta = y2 - y1
    let xR = x1 + delta
    xs1 <- Map.lookup y1 ym
    xs2 <- Map.lookup y2 ym
    if  elem xR xs1 && elem xR xs2
        then return [p1, p2, (y1, xR), (y2, xR)]
        else Nothing

createMap :: [(Int, [(Int, Char)])] -> Maps
createMap rows = foldr (\(ym, xm) (yma, xma) -> (Map.union ym yma, Map.unionWith (++) xm xma)) (Map.empty, Map.empty) $ map (\(y,r) -> addRowToMap (map (\t -> (y,t)) r))  rows

addRowToMap :: [(Int, (Int, Char))] -> Maps
addRowToMap  = foldr addToMap (Map.empty, Map.empty)

addToMap :: (Int, (Int, Char)) -> Maps -> Maps
addToMap (y, (x, '#')) (yMap, xMap) = (Map.insertWith (++) y [x] yMap, Map.insertWith (++) x [y] xMap)
addToMap _ acc = acc