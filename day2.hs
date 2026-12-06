module Day1RR where
import Data.Map (Map)
import Data.List(sortBy)
import qualified Data.List as L
import qualified Data.Map as Map
import Debug.Trace (traceShow)
import Data.Ord (comparing)


main :: IO()
main = do
    input <- readFile "inputs/day2.txt"
    print $ "p1: " ++ show (solve input)
    print $ "p2 " ++ show (solve (order input))

order ::[Char] -> [Char]
order = sortBy (comparing cOrder)

solve ::[Char] -> Int
solve chars = go chars (val 'r') 0
    where
        go :: [Char] -> Int -> Int -> Int
        go [] _ acc = acc
        go (x:xs) current acc = go xs next (acc +inc)
            where
                next = val x
                inc = mod' (next - current) 6

val ::Char -> Int
val 'r' = 0
val 'o' = 1
val 'y' = 2
val 'g' = 3
val 'b' = 4
val 'v' = 5

cOrder :: Char -> Int
cOrder 'r' = -6
cOrder x = -val x

mod' :: Int -> Int -> Int
mod' 0 b = b
mod' a b = mod a b


