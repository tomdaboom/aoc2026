module Main where

import Data.List (elemIndex)

main :: IO ()
main = do
    let path = "inputs/day2input.txt"
    cs <- map charToNum <$> readFile path

    putStr "Part 1: "
    print $ distance cs

    putStr "Part 2: "
    print $ maxDist $ length cs

-- Each colour is embedded as an integer from 0 to 5
charToNum :: Char -> Int
charToNum c = case elemIndex c "roygbv" of { Just i -> i; Nothing -> -1 }

-- Task 1
distance :: [Int] -> Int
distance = distanceFrom 0 where
    -- Total the distances from the colours list
    distanceFrom _ []     = 0 -- We start at red
    distanceFrom d (c:cs) = dist d c + distanceFrom c cs

    -- The distance you need to travel to get from colour x to colour y
    dist x y = case compare x y of
        LT -> y - x
        _  -> (y - x) + 6

-- Task 2
maxDist :: Int -> Int
maxDist n = 6*n - 5