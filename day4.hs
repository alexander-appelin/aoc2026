module Day4 where
import Data.Maybe

main :: IO ()
main = do
    input <- readFile "inputs/day4.txt"
    print $ "p1: " ++  show (sum $ map tryAll $ lines input)
    print $ "p2: " ++ show (tryAll $ concat $ lines input)


tryAll :: String -> Int
tryAll row = 1 + length ( takeWhile not (map (\x -> trypatt (take x row) (drop x row) ) [1..(length row)]))

trypatt :: String -> String -> Bool
trypatt pat row = case combine pat toCheck of
    Nothing -> False
    Just newPat -> null rest || trypatt newPat rest
    where
        size = length pat
        toCheck = take size row
        rest = drop size row


combine :: String ->String -> Maybe String
combine a b = if invalid then Nothing else Just valid
    where
        comb = zipWith combineChar a b
        invalid = any isNothing comb
        valid = catMaybes comb

combineChar :: Char -> Char -> Maybe Char
combineChar a b | a == b = Just a
                |  a == '?' = Just b
                |  b == '?' = Just a
                | otherwise = Nothing