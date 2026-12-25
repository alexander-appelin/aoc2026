module Day9 where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust, fromJust)
import Data.List
import Debug.Trace
import Data.Foldable



main ::IO()
main = do
    input <- readFile "inputs/day9.txt"
    let cols = map (zip [0..]) $ lines input
    let matrix :: Matrix = Map.fromList $ concat $ zipWith (\rowN row -> map (\(col, char) -> ((rowN, col), char)) row) [0..] cols
    print $ "p1: " ++ show(valueMatrix (createM matrix))
    print $ "p2:" ++ show (p2  matrix)
type Pos = (Integer,Integer)

type Matrix = Map Pos Char




p2 :: Matrix -> Integer
p2 m = if length left > 0 then p2 newM else valueMatrix newM
    where
        startM = createM m
        unknowns = map fst $ filter ( (=='.') . snd) $ Map.toList startM
        newM = foldr' addNoCycle startM unknowns
        left = (filter ((=='.').snd) (Map.toList newM)) 


addNoCycle :: Pos -> Matrix -> Matrix
addNoCycle p m
    |  c /= '.' =  m
    | length next >1 = m
    | length next == 1 = head next
    | length next == 0 && length finished == 1 = head finished --all (==True) (map ((flip checkCycle) m)  (Map.keys (head expanded)))
    | otherwise = m
    where
        c = fromJust $ Map.lookup p m
        avalibles = map snd $ filter fst $ map (tryPlaceOne m p) ['F', '7', 'L','J','|','-']
        expanded = map (createM . flip (Map.insert p) m ) avalibles
        next = filter (not . checkCycle p) $ expanded

        finished = filter (\e -> cycleLength p e == (fromIntegral(length ((filter (/='#'))((Map.elems e))))) )expanded

cycleLength :: Pos -> Matrix -> Integer
cycleLength p m = go nextPos (negPos nextDir) 1
    where
        startC = fromJust $ Map.lookup p m
        nextDir:_ =  avalible startC
        nextPos = addPos p nextDir


        go :: Pos -> Pos -> Integer ->  Integer
        go at from acc
            | at == p = acc 
            | curC == '.' = 0
            | otherwise = traceShow (at,curC) go nextPos' (negPos nextDir') (acc + 1)
         --(at == p) || ((curC /= '.') && go nextPos' (negPos nextDir'))
            where
                curC = fromJust $ Map.lookup at m
                nextDir':_ = delete from $ avalible curC
                nextPos' = addPos at nextDir'


checkCycle :: Pos -> Matrix -> Bool
checkCycle p m = go nextPos (negPos nextDir)
    where
        startC = fromJust $ Map.lookup p m
        nextDir:_ =  avalible startC
        nextPos = addPos p nextDir


        go :: Pos -> Pos -> Bool
        go at from = (at == p) || ((curC /= '.') && go nextPos' (negPos nextDir'))
            where
                curC = fromJust $ Map.lookup at m
                nextDir':_ = delete from $ avalible curC
                nextPos' = addPos at nextDir'


avalible :: Char -> [Pos]
avalible c = case c of
    'F' -> [right, under]
    '7' -> [left, under]
    'L' -> [above, right]
    'J' -> [above, left]
    '|' -> [above, under]
    '-' -> [left, right]
    _   -> []
    where
        [above, right, under, left] = adj



adj :: [Pos]
adj = [(-1,0), (0,1), (1,0), (0,-1)]



valueMatrix :: Matrix -> Integer
valueMatrix m = sum listv
    where
        listM = Map.toList m
        listv = map (uncurry values) listM
        values (x, y) c = (x+1 + y *1000) * valueC c

valueC :: Char -> Integer
valueC c = case c of
    'F' -> 5
    '7' -> 7
    'L' -> 11
    'J' -> 13
    '|' -> 2
    '-' -> 3

    _ -> 0




createM :: Matrix -> Matrix
createM m = if m == newM then m else createM newM
    where
        toLook = map fst $ filter ((=='.').snd) $ Map.toList m
        toAdd =  map (\(p, Just c) -> (p, c)) $ filter (isJust. snd) $ map (\pos -> (pos,canPlaceOne m pos) ) toLook
        newM = foldr (uncurry Map.insert) m toAdd



checkDir :: Char -> Pos -> Bool
checkDir c p = case c of
    'F' -> p `elem` [right, under]
    '7' -> p `elem` [left, under]
    'L' -> p `elem` [above, right]
    'J' -> p `elem` [above, left]
    '|' -> p `elem` [above, under]
    '-' -> p `elem` [left, right]

    where
        [above, right, under, left] = adj

canPlaceOne :: Matrix -> Pos -> Maybe Char
canPlaceOne m p = if length tries == 1 then Just (snd (head tries)) else Nothing
    where
        tries = filter ((==True).fst) $ map (tryPlaceOne m p) ['F', '7', 'L','J','|','-']



tryPlaceOne :: Matrix -> Pos -> Char  -> (Bool, Char)
tryPlaceOne m p c = (all (tryPlaceDir m c p) adj, c)


tryPlaceDir :: Matrix -> Char -> Pos -> Pos -> Bool
tryPlaceDir m c p dir = case above of
    '#' -> not want
    '.' -> True
    r -> checkDir r (negPos dir) == want
    where
        want = checkDir c dir
        above = Map.findWithDefault '#' (addPos p dir) m



negPos :: Pos -> Pos
negPos (x,y) = (-x,-y)
--chckDir '|' (-1,0) -> True

addPos :: Pos -> Pos -> Pos
addPos (x1,y1) (x2, y2) = (x1+x2, y1+y2)

