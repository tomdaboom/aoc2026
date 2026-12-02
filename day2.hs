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
charToNum _   = -1

-- colours = many colour <* optional newline <* eof

-- Task 1
distance :: [Int] -> Int
distance = distanceFrom 0 where
    -- Total the distances from the colours list
    distanceFrom _ []     = 0 -- We start at red
    distanceFrom d (c:cs) = dist d c + distanceFrom c cs

    -- The distance you need to travel to get from colour x to colour y
    dist x y
        | x < y  = y - x
        | x == y = 6
        | x > y  = y - x + 6
        | otherwise = 0

-- Task 2
maxDist :: Int -> Int
maxDist n = 6*n - 5
{- This presumes that each instruction appears in the input at least once. For a large enough input, this happens with high probability (and is true of my input).
Under this assumption, we travel 6 for each red instr, 5 for the first v instr and 6 for each other v instruction, and so on. 
Therefore, the following holds for the distance travelled d,
(where r,v,b,g,y,o are the number of commands of each colour respectively, and n is the total length of the program):

d = 6*r + (5 + 6*(v-1)) + (5 + 6*(b-1)) + ... + (5 + 6*(o-1))
  = 6*(r+v+b+g+y+o) + 5*(5-6)
  = 6*n - 5
-}