module Main where

import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char

main :: IO ()
main = do
    let path = "inputs/day2input.txt"
    fileString <- readFile path
    case parse colours path fileString of
        Left err -> putStr (errorBundlePretty err)
        Right cs -> print $ maxDist $ instrCounts cs

-- Parser
type Parser = Parsec Void String

colour :: Parser Int
colour = choice
    [ 0 <$ char 'r'
    , 1 <$ char 'o'
    , 2 <$ char 'y'
    , 3 <$ char 'g'
    , 4 <$ char 'b'
    , 5 <$ char 'v'
    ] <?> "colour (r, o, y, g, b or v)"

colours :: Parser [Int]
colours = many colour <* optional newline <* eof

-- Task 1
distance :: [Int] -> Int
distance = distanceFrom 0

fromTo :: Int -> Int -> Int
fromTo x y
    | x < y  = y - x
    | x == y = 6
    | x > y  = (6+y) - x
    | otherwise = 0

distanceFrom :: Int -> [Int] -> Int
distanceFrom _ []      = 0
distanceFrom d (c:cs) = fromTo d c + distanceFrom c cs

-- Task 2

instrCounts :: [Int] -> (Int, Int, Int, Int, Int, Int)
instrCounts xs = (instrs 0, instrs 1, instrs 2, instrs 3, instrs 4, instrs 5)
    where instrs i = length $ filter (==i) xs

maxDist :: (Int, Int, Int, Int, Int, Int) -> Int
maxDist (r, o, y, g, b, v) = 6*(r + o + y + g + b + v) - 5