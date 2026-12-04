module Main (main) where

--import Data.List (takeWhile, zip)

main :: IO ()
main = do
    let origPattern = "roygbv"
    -- The robot always makes >=1 step, even if the 1st char of the pattern matches
    -- the 1st char of the instruction, so actually the pattern is "rotated" by 1 char:
    let pattern = drop 1 origPattern ++ take 1 origPattern
    input <- readFile "02input"
    let instr = init input  -- the last character is a newline
    print $ calcDistance instr pattern 1


-- instructions -> pattern -> distance so far -> total distance
calcDistance :: [Char] -> [Char] -> Int -> Int
calcDistance [] pattern d = d - 1
calcDistance instr [] d = error "empty pattern"
calcDistance (x:xs) (p:ps) d
    | x == p    = calcDistance xs (ps ++ [p]) (d + 1)
    | otherwise = calcDistance (x:xs) (ps ++ [p]) (d + 1)
