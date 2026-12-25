module Day7 where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust)

type Id = String

type Cordinate = (Integer, Integer)

data Instruction =  At Cordinate | Offset Cordinate Id | Between Id Id deriving (Show)

type IMap = Map Id Instruction 

main :: IO() 
main = do
    input <- readFile "inputs/day7.txt"
    let parsed = Map.fromList $ map parseRow $ lines input
    let i  = fromJust (Map.lookup "SHOVEL" parsed)
    print $ "p1: " ++ show (solve parsed i)

solve :: IMap -> Instruction -> Cordinate
solve im instruction = case instruction of 
    At cord       -> cord
    Between a b   -> calcBetween aCord bCord
        where 
        (Just ia) = Map.lookup a im
        aCord = solve im ia 
        (Just ib) = Map.lookup b im
        bCord = solve im ib
    Offset (x, y) a -> (x+ xa, y +ya)
        where
            (Just ia) = Map.lookup a im
            (xa, ya) = solve im ia 

calcBetween :: Cordinate -> Cordinate -> Cordinate
calcBetween (x1,y1) (x2, y2) = (div (x1 +x2 ) 2, div (y1 +y2) 2)


parseRow :: String -> (Id ,Instruction)
parseRow row
    | "at" `elem` items = (first, At cord)
    | "between" `elem` items = (first, Between (items !! 2) (items !! 4))
    | "from" `elem` items = (first, Offset (toSign leftS, toSign rightS) (last items) )
    where
        (first:items) = words row
        (left, _:right) = break (==',') (last items)
        cord = (read left, read right) 
        (leftS, _:rightS) = break (==',') (items !! 1)

        toSign :: String -> Integer
        toSign ('+':rest) = read rest 
        toSign ('-':rest) = - read rest 
