module Main where

import Numeric (showOct)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Data.Set as S

main :: IO ()
main = do
    let path = "inputs/day5input.txt"
    fs <- readFile path
    bs <- either (fail . errorBundlePretty) return $ parse pButtons path fs
    
    putStrLn "Task 1: "
    print $ task1 bs

    putStrLn "Task 2: "
    print $ task2 bs

(.>) :: (a -> b) -> (b -> c) -> a -> c
(.>) = flip (.)

-- Parser and Button ADT
data Button = 
    Dig Char | Mul Int  | Div Int | Map Char Char | Oct | Bksp
    deriving (Show, Eq)

pButtons :: Parsec Void String [Button]
pButtons = space *> many (pButton <* space) <* eof
    where 
        pButton = between (char '[') (char ']') $ choice
            [ Mul <$> (char '*' *> L.decimal)
            , Div <$> (char '/' *> L.decimal)
            , Oct  <$ string "oct"
            , Bksp <$ string "bksp"
            , try (Map <$> digitChar <* string "->" <*> digitChar)
            , Dig <$> digitChar
            ]

-- Part 1

task1 :: [Button] -> Int
task1 = lenThreeSeqs         -- Get every button sequence of length <= 3
    .> map evalButtonSeq           -- Evaluate every program 
    .> S.fromList .> S.toList -- Remove duplicate results
    .> sum

lenThreeSeqs :: [Button] -> [[Button]]
lenThreeSeqs bs = map (: []) bs        ++
    [ [b1, b2]     | b1 <- bs, b2 <- bs ] ++
    [ [b1, b2, b3] | b1 <- bs, b2 <- bs, b3 <- bs ]

-- Microwave states are strings of digits
type MState = String

-- State transitions for the microwave
trans :: Button -> MState -> MState
trans (Dig c)   "" = [c]
trans (Dig c)  "0" = [c]
trans (Dig c)   xs = xs ++ [c]
trans (Mul n)   xs = show $ n * read xs
trans (Div n)   xs = show $ div (read xs) n
trans (Map c d) xs = map (\i -> if i==c then d else i) xs
trans Oct       xs = showOct (read xs :: Int) ""
trans Bksp      "" = "0"
trans Bksp     [_] = "0"
trans Bksp      xs = init xs

-- O(n) in the length of the button sequence
evalButtonSeq :: [Button] -> Int
evalButtonSeq = read . foldl (flip trans) "0"

-- Part 2

type MStates = S.Set MState

task2 :: [Button] -> Int
task2 = reachFrom (S.singleton "0") -- Compute the set of all states reachable from "0"
    .> S.toList 
    .> map (read :: String -> Int) 
    .> sum

-- trans, but does nothing if the state exceeds 4 digits
transCapped :: Button -> MState -> MState
transCapped b s = if length out > 4 then s else out
    where out = trans b s

-- The set of microwave states reachable from s by (optionally) pressing button b
reachFromButton :: MStates -> Button -> MStates
reachFromButton s b = s `S.union` S.map (transCapped b) s

-- Find a fixed point of all the microwave states under reachFromButton
-- For smaller numbers of instructions, this will halt once all 10k states have been saturated
reachFrom :: MStates -> [Button] -> MStates
reachFrom s [] = s
reachFrom s bs = if next `S.isSubsetOf` s then s -- Terminate if we've found a fixed point
    else reachFrom (next `S.union` s) bs
        where 
            next = step s bs
            -- Extension of reachFromButton to lists of buttons
            step t = foldr (S.union . reachFromButton t) t
