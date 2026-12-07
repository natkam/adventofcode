module Main where

import Data.List (elemIndex, sortBy)
import Data.Ord (comparing)

import Utils (rotate)

main :: IO ()
main = do
  input <- readFile "02input"
  let instr = init input -- the last character is a newline

  let pattern = "roygbv"
  print $ solve instr pattern

  -- The input starts with an `r`, so first, the robot should follow all the `r`-s,
  -- and then the chars in the *reversed* pattern:
  let order = (reverse . rotate) pattern  -- "rvbgyo"

  let sorted = sortByPattern order instr
  print $ solve sorted pattern

  -- A smarter way, perhaps:
  -- 1. For each `r`, add `length order`.
  -- 2. Add `length order - 1` for the 1st occurrence of `v`, and `length order`
  --    for every consecutive occurrence of `v`.
  -- 3. Repeat step 2. for all remaining letters in the `order` string.
  -- Problem: if a char from `order` is missing from the input, at the 1st occurrence
  --    of the consecutive char, we have to add `length order - 2` instead of `... - 1`.
  --    If two consecutive chars are missing, then `... - 3`, etc.


-- instructions -> pattern -> distance so far -> total distance
calcDistance :: [Char] -> [Char] -> Int -> Int
calcDistance [] _ d = d - 1
calcDistance _ [] _ = error "empty pattern"
calcDistance (x : xs) (p : ps) d
  | x == p = calcDistance xs (ps ++ [p]) (d + 1)
  | otherwise = calcDistance (x : xs) (ps ++ [p]) (d + 1)


-- [Part 2] Sort the input list by the order defined by the pattern
-- pattern -> input -> sorted input
sortByPattern :: Eq a => [a] -> [a] -> [a]
sortByPattern pattern = sortBy (comparing rank)
    where
      rank c = elemIndex c pattern

-- Version that handles elements in input missing in the pattern,
-- putting them at the end of the sorted list, in the original order:
sortByPatternSafe :: Eq a => [a] -> [a] -> [a]
sortByPatternSafe pattern = sortBy (comparing rank)
    where
      rank c = maybe (length pattern) id (elemIndex c pattern)

-- Returns the correct solution:
-- The robot always takes the first step, even if the 1st char of the pattern matches
-- the 1st char of the instruction, so actually we start with the distance 1, and the
-- pattern is "rotated" by 1 char:
solve :: [Char] -> [Char] -> Int
solve instr pattern = calcDistance instr (rotate pattern) 1


-- [Part 2] Warning! This only works if all chars from the pattern occur in the string.
-- pattern -> char c from pattern -> count of c's in input -> total steps due to c
addCharSteps :: [Char] -> Char -> Int -> Int
addCharSteps pattern c count
  | count < 0 = error "invalid char count"
  | count == 0 = 0
  | count == 1 = if c == 'r' then len else len - 1
  | otherwise = len * (count - 1) + addCharSteps pattern c 1
  where
    len = length pattern
--    indexC = maybe 0 id (elemIndex c pattern)
