{- HLINT ignore "Use map" -}

module Main where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (sortBy)


main :: IO ()
main = do
    input <- readFile "inputs/day1.txt"
    let counts = foldr ( flip (Map.insertWith (+)) 1 . read) Map.empty (lines input)
    let idsAsc = map fst $ sortBy (\(_,b) (_,d) -> compare b d) $ Map.toList counts
    print counts
    print $ "p1: " ++ show (product $ take 3 (reverse idsAsc))
    print $ "p2: " ++ show (product $ take 3 idsAsc)



