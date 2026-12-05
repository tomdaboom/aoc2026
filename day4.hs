module Main where

main :: IO ()
main = do
    let path = "inputs/day4input.txt"
    fs <- readFile path

    let codes   = lines fs
    let bigCode = filter (/= '\n') fs

    putStr "Task 1: "
    print $ sum $ map minCode codes

    putStr "Task 2: "
    print $ minCode bigCode

type Code = [Char]
type Idxs = [(Char, Int)]

-- Convert a code into a list of indices of non-? colours
toIndices :: Code -> Idxs
toIndices cs = [ (c, i) | (c, i) <- zip cs [0..], c /= '?' ]

-- Check if there exists a string of length l that generates an index-representation of a given code
-- Runs in time O(n*t) = O(n^2), where n is the length of the input code and t is the number of nonempty input colours
validLength :: Int -> Idxs -> Bool
validLength _ []         = True
validLength l ((c,i):is) = 
    and [ mod i l /= mod j l | -- mod i l is c's index in any solution string of length l
        (d, j) <- is, d /= c ] -- if mod j l == mod i l, and d /= c, then (c,i) and (d,j) conflict in l
    && validLength l is        -- Check if l works for the rest of the indices

-- Find the smallest i that satisfies validLength i
-- Runs in time O(l * n^2) = O(n^3), where l is the size of the minimum code
-- In practice, for large n, l is much smaller than n
minCode :: Code -> Int
minCode cs = go 1 where 
    is   = toIndices cs
    go l = if validLength l is then l else go (l+1)