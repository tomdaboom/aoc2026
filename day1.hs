module Main where

import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Data.Map as M
import Data.List (sortBy)


main :: IO ()
main = do
    fileString <- readFile "inputs/day1input.txt"

    let presult = parse numbers  "inputs/day1input.txt" fileString
    case presult of
        Left err -> putStr (errorBundlePretty err)
        Right ns -> do 
            putStr "Part 1: "
            print $ product $ topThree $ numbersToCount ns
            putStr "Part 2: "
            print $ product $ botThree $ numbersToCount ns

    return ()

-- Parser
type Parser = Parsec Void String

numbers :: Parser [Int]
numbers = L.decimal `sepEndBy` newline

numbersToCount :: [Int] -> M.Map Int Int
numbersToCount []     = M.empty
numbersToCount (x:xs) = 
    let ks = numbersToCount xs in
    case M.lookup x ks of
        Nothing -> M.insert x 1 ks
        Just n  -> M.insert x (n+1) ks

comparator :: (Ord a, Ord k) => M.Map k a -> k -> k -> Ordering
comparator imap i j = compare (M.lookup j imap) (M.lookup i imap)

topThree :: M.Map Int Int -> [Int]
topThree imap = take 3 $ sortBy (comparator imap) (M.keys imap)

botThree :: M.Map Int Int -> [Int]
botThree imap = take 3 $ sortBy (flip $ comparator imap) (M.keys imap)