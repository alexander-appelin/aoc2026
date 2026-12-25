module Day7 where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Foldable
import Debug.Trace
import Data.Set (Set)
import qualified Data.Set as Set




type Id = String

type Cordinate = (Integer, Integer)

data Instruction =  At Cordinate | Offset Cordinate Id | Between Id Id deriving (Show)

type IMap = Map Id [Instruction]

--not yet working!!!
main :: IO()
main = do
    input <- readFile "inputs/day7.txt"
    let parsed = Map.fromListWith (++) $ concatMap parseRow (lines input) --[[(id, Cordinate)]]

    print $ solve2 parsed "X" Set.empty

solve1 :: IMap -> Set Id -> Instruction -> Maybe Cordinate
solve1 im before instruction =  case instruction of
    At cord       -> Just cord
    Between a b   -> do
        aRes <- solve2 im a before
        bRes <- solve2 im b before
        return (calcBetween aRes bRes)
    Offset (x, y) a -> do
        if Set.member a before then Nothing else do
            (ax, ay) <- solve2 im a before
            return (ax + x, ay + y)



solve2 :: IMap -> Id -> Set Id ->  Maybe Cordinate
solve2 im from before = do
    paths <- Map.lookup from im
    msum $ map (solve1 im (Set.insert from before) ) paths


calcBetween :: Cordinate -> Cordinate -> Cordinate
calcBetween (x1,y1) (x2, y2) = (div (x1 +x2 ) 2, div (y1 +y2) 2)


parseRow :: String -> [(Id ,[Instruction])]
parseRow row
    | "at" `elem` items = [(first, [At cord])]
    | "between" `elem` items = [(first, [Between (items !! 2) (items !! 4)])]
    | "from" `elem` items = [(first, [Offset (toSignLeft, toSignRight) (last items)]), (last items,[Offset (-toSignLeft, -toSignRight) first] )]
    where
        (first:items) = words row
        (left, _:right) = break (==',') (last items)
        cord = (read left, read right)
        (leftS, _:rightS) = break (==',') (items !! 1)

        toSign :: String -> Integer
        toSign ('+':rest) = read rest
        toSign ('-':rest) = - read rest

        toSignLeft = toSign leftS
        toSignRight = toSign rightS
