module Main where

main :: IO ()
main = do
    let path = "inputs/day2input.txt"
    fileString <- readFile path
    let cs = charToNum <$> fileString

    putStr "Part 1: "
    print $ distance cs

    putStr "Part 2: "
    print $ maxDist $ length cs

-- Each colour is embedded as an integer from 0 to 5
charToNum :: Char -> Int
charToNum 'r' = 0
charToNum 'o' = 1
charToNum 'y' = 2
charToNum 'g' = 3
charToNum 'b' = 4
charToNum 'v' = 5
charToNum  _  = -1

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