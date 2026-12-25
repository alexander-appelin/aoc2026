module Day11 where


main ::IO()
main = do
    input <- readFile "inputs/day11.txt"
    print $ go 2026 $ lines input


go :: Integer ->  [String] -> Integer
go before [] = before
go before (row:rest) =  case  words row of 
    [_, _, v1, op, v2] -> go (readAddOp op (readOrTake v1 before) (readOrTake v2 before)) rest
    [_, _, v1, vop, v2, _, c1, cop, c2 ] -> if can then go res rest else go before rest
        where
            res = readAddOp vop (readOrTake v1 before) (readOrTake v2 before)
            can = readCmpOp cop (readOrTake c1 before) (readOrTake c2 before)


readOrTake :: String -> Integer -> Integer
readOrTake "acc" take = take 
readOrTake val take = read val 

readAddOp :: String -> (Integer -> Integer -> Integer)
readAddOp "+" = (+)
readAddOp "-" = (-)

readCmpOp :: String -> (Integer -> Integer -> Bool)
readCmpOp "<" = (<)
readCmpOp ">" = (>)