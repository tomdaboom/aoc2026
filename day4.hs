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
validLength :: Int -> Idxs -> Bool
validLength _ []         = True
validLength n ((c,i):is) = validLength n is &&        -- Recursively check if n works for the prefix of indices
    and [ mod i n /= mod j n | (d, j) <- is, d /= c ] -- Check that every character in cs doesn't force a disagreement with c at i 

-- Find the smallest i that satisfies nWorksForIndices i
minCode :: Code -> Int
minCode cs = go 1 where 
    is = toIndices cs
    go n
        | validLength n is = n
        | otherwise        = go (n+1)