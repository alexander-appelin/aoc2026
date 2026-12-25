module Day8 where


main :: IO()
main = do
    input <-lines <$> readFile "inputs/day8.txt"
    let seed = last $ words (head input)
    let start = read $ last $ words (input !! 1)
    let len :: Int = read $ last $ words (last input)
    print $ "p1: "++ take len (drop (start -1) (seed ++createStr seed 1))
    print $ "p2: " ++ map ( calcChar. (+100000000000000)) [start-1..start + len-1]


createStr :: String -> Int ->  String
createStr seed step= add ++ createStr new (step +1)
    where
        add = reverse (take step $ drop (step -1) seed)
        new = seed ++ add

startSeed = "jshtfdmc"
startLen = length startSeed

calcChar :: Int -> Char
calcChar x = if before < startLen then startSeed !! before else calcChar before
    where
        before = steps x

steps :: Int -> Int
steps x = go x startLen  0
    where
        go :: Int -> Int -> Int -> Int
        go to cur step
            | cur > to = if to < startLen then to else (cur - to) + step -2
            | otherwise = go to (cur + step +1) (step +1)
