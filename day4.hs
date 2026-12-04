module Main where

main :: IO ()
main = do
    let path = "inputs/day4input.txt"
    fs <- readFile path

    let codes   = map trunc $ lines fs
    let bigCode = trunc $ filter (/= '\n') fs

    putStr "Task 1: "
    print $ sum $ map minCode codes

    putStr "Task 2: "
    print $ minCode bigCode

type Code = [Char]
type Idxs = [(Char, Int)]

-- Peel off any leading/tailing ?s from the a given code
trunc :: Code -> Code
trunc = truncHead . reverse . truncHead . reverse where
    truncHead []         = []
    truncHead ('?' : cs) = truncHead cs
    truncHead cs@(_ : _) = cs

-- Convert a code into a list of indices of non-? colours
-- These are given in right-to-left order
toIndices :: Code -> Idxs
toIndices cs = reverse [ (c, i) | (c, i) <- zip cs [0..], c /= '?' ]

-- Check if there exists a string that generates a given code
-- Runs in time O(n^2), where n is the length of the input code
validLength :: Int -> Idxs -> Bool
validLength _ []         = True
validLength l ((c,i):is) = 
    -- Check that every character in cs doesn't force a disagreement with c at i 
    and [ mod i l /= mod j l | (d, j) <- is, d /= c ]  
    -- Recursively check if l works for the prefix of indices
    && validLength l is 

-- Find the smallest i that satisfies nWorksForIndices i
-- Runs in time O(l * n^2) <= O(n^3), where l is the size of the minimum code
-- In practice, l is lots smaller than n
minCode :: Code -> Int
minCode cs = go 1 where 
    is = toIndices cs
    go l
        | validLength l is = l
        | otherwise        = go (l+1)