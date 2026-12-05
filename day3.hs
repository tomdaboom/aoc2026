module Main where
import qualified Data.Set as S

main :: IO ()
main = do
    let path = "inputs/day3input.txt"
    grid <- lines <$> readFile path
    
    let dim   = length grid -- dim = sqrt n, where n is the size of the input
    let trees = stringToTrees grid

    putStr "Task 1: "
    print $ squares dim trees

    putStr "Task 2: "
    print $ rotSquares dim trees

type Trees = S.Set (Int, Int)

-- Coords of every tree
stringToTrees :: [String] -> Trees
stringToTrees ls = S.fromList [ (r, c) | (r, l) <- zip [0..] ls, (c, v) <- zip [0..] l, v == '#' ]

-- Does the tree with bottom-left corner (r,c) subtend a square with sidelength n? 
-- Runs in O(log t), where t <= dim^2 is the number of trees
formsSquare :: (Int, Int) -> Int -> Trees -> Bool
formsSquare (r, c) n ts = 
    S.member (r+n, c)   ts && 
    S.member (r, c+n)   ts && 
    S.member (r+n, c+n) ts

-- This runs in O(t * dim * log t) = O(dim^2 * dim * log(dim^2)) = O(dim^4) = O(n^2) in the worst case
-- Could run faster by binding two coordinates then checking for the remaining two corners, 
-- but this works pretty well anyway and is simpler in Haskell
squares :: Int -> Trees -> Int
squares dim ts = length [ () |
    x <- S.toList ts,    -- Every tree
    i <- [1..dim],       -- Every possible sidelength
    formsSquare x i ts ] -- Does this form a square? 

-- Does the tree with bottom-left corner (r,c) and bottom-right corner located at (r,c) + (x,y) form a square?
-- Also runs in O(log t)
formsRotSquare :: (Int, Int) -> (Int, Int) -> Trees -> Bool
formsRotSquare (r, c) (x, y) ts = 
    S.member (r+x, c+y)     ts && 
    S.member (r+y, c-x)     ts && 
    S.member (r+y+x, c-x+y) ts

-- Similar derivation gives O(n^(5/2)) in the worst case
rotSquares :: Int -> Trees -> Int
rotSquares dim ts = length [ () |
    x <- S.toList ts,             -- Every tree
    i <- [1..dim], j <- [0..dim], -- Every possible offset to the bottom-right corner
    formsRotSquare x (i, j) ts ]  -- Does this form a square?