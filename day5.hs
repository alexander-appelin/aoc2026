module Day5 where
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Void
import Combinatorics (variateRep)
import Numeric
import Data.Set (Set)
import qualified Data.Set as Set
import Data.List (group, sort)
type Parser = Parsec Void String

 
data Button = App Int | Mul Int | Div Int | Rep Int Int | Oct | Bksp deriving (Show)


main :: IO()
main = do
    input <- readFile "inputs/day5.txt"
    print $ "p1: " ++ show (sum $ map head $ group $ sort $ map eval $ createComb $ map (parseOrDie parseButton) (words input))
    print $ "p2: " ++ show (sum $ Set.unions $ map (evalFromState 0  (map (parseOrDie parseButton) (words input)) Set.empty)  [Rep 0 7, App 1, App 6])

evalFromState :: Int -> [Button] -> Set Int-> Button ->  Set Int
evalFromState i bs s b =  if  Set.member r s then s else foldr (\x acc -> evalFromState r bs acc x) (Set.insert r s) bs 
    where
        r = performeButton i b 

createComb :: [Button] -> [[Button]]
createComb buttons = concatMap (`variateRep` buttons) [0..3]

eval :: [Button] -> Int
eval  = foldl performeButton 0


performeButton :: Int -> Button -> Int
performeButton i button = case button of
    App v -> let r = read (show i ++ show v) in if length (show r) >4 then i else r 
    Mul v -> let r = v * i in if length (show r) >4 then i else r  
    Div v ->  let r =  div i v in if length (show r) >4 then i else r  
    Rep v u ->   let r =  read (map (\c -> if c == head (show v) then head (show u) else c) (show i)) in if length (show r) >4 then i else r   
    Oct -> let r =   read $ showOct i "" in if length (show r) >4 then i else r  
    Bksp -> let r =    if length (show i) == 1 then 0 else read $ init $ show i in if length (show r) >4 then i else r  


parseButton :: Parser Button
parseButton = choice [
    try (Div <$>(string "[/" *> L.decimal <* char ']')),
    try (Mul <$>(string "[*" *> L.decimal <* char ']')),
    try (App <$> (char '[' *> L.decimal <* char ']')),
    try (Rep <$>(string "[" *> L.decimal <* string "->") <*> (L.decimal <* char ']')),
    try (Oct <$ string "[oct]"),
    try (Bksp <$ string "[bksp]")]


parseOrDie :: Parser a -> String -> a
parseOrDie p str = case parse p "parsing" str of
    Left e -> error $ errorBundlePretty e
    Right res -> res