module Main where

import qualified Data.Map as M
import Data.List (sortBy)

main :: IO ()
main = do
    let path = "inputs/day1input.txt"
    ns <- map read . lines <$> readFile path

    let freqmap = numbersToCount ns 
            
    putStr "Part 1: "
    print $ topThree freqmap
    
    putStr "Part 2: "
    print $ botThree freqmap

-- Convert numbers to a map of frequencies
numbersToCount :: [Int] -> M.Map Int Int
numbersToCount = foldr go M.empty where
    go x ks = case M.lookup x ks of
        Nothing -> M.insert x 1 ks
        Just n  -> M.insert x (n+1) ks

-- Compare two IDs according to a given frequency map
comparator :: (Ord a, Ord k) => M.Map k a -> k -> k -> Ordering
comparator imap i j = compare (M.lookup j imap) (M.lookup i imap)

-- Get the product of the first three after sorting according to a comparator
prodThree :: (Int -> Int -> Ordering) -> M.Map Int Int -> Int
prodThree cmp imap = product $ take 3 $ sortBy cmp (M.keys imap)

-- Part 1
topThree :: M.Map Int Int -> Int
topThree imap = prodThree (comparator imap) imap

-- Part 2
botThree :: M.Map Int Int -> Int
botThree imap = prodThree (flip $ comparator imap) imap
