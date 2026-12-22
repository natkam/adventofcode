module Main where

import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Utils (rotate)

main :: IO ()
main = do
  instr <- concat . lines <$> readFile "02input" -- get rid of the newline(s) at the end

  let pat = "roygbv"
  print $ solve instr pat

  -- The input starts with an `r`, so first, the robot should follow all the `r`-s,
  -- and then the chars in the *reversed* pattern:
  let order = reverse (rotate pat) -- "rvbgyo"

  let sorted = sortByPattern order instr
  print $ solve sorted pat

calcDistance ::
  -- | instructions
  String ->
  -- | pattern
  String ->
  -- | distance so far
  Int ->
  -- | total distance
  Int
calcDistance [] _ d = d - 1
calcDistance _ [] _ = error "empty pattern"
calcDistance instr@(x : xs) @pat (p : _) d = calcDistance rest (rotate pat) (d + 1)
  where
    rest = if x == p then xs else instr

-- | Returns the correct solution:
-- The robot always takes the first step, even if the 1st char of the pattern matches
-- the 1st char of the instruction, so actually we start with the distance 1, and the
-- pattern is "rotated" by 1 char:
solve :: String -> String -> Int
solve instr pat = calcDistance instr (rotate pat) 1

-- | [Part 2] Sort the input list by the order defined by the pattern.
-- Note: if there were any elements in the input that did not occur in the pattern,
-- they would be put at the front of the output in their original order.
sortByPattern ::
  (Eq a) =>
  -- | pattern
  [a] ->
  -- | input
  [a] ->
  -- | sorted input
  [a]
sortByPattern pat = sortOn rank
  where
    rank c = elemIndex c pat

-- | Version that handles elements in input missing in the pattern,
-- putting them at the end of the sorted list, in the original order:
_sortByPatternSafe :: (Eq a) => [a] -> [a] -> [a]
_sortByPatternSafe pat = sortOn rank
  where
    rank c = fromMaybe (length pat) (elemIndex c pat)

-- [Part 2] A smarter way, perhaps:
-- 1. For each `r`, add `length order`.
-- 2. Add `length order - 1` for the 1st occurrence of `v`, and `length order`
--    for every consecutive occurrence of `v`.
-- 3. Repeat step 2. for all remaining letters in the `order` string.
-- Problem: if a char from `order` is missing from the input, at the 1st occurrence
--    of the consecutive char, we have to add `length order - 2` instead of `... - 1`.
--    If two consecutive chars are missing, then `... - 3`, etc.

-- [Part 2] Warning! This only works if all chars from the pattern occur in the string.
_addCharSteps ::
  -- | pattern
  String ->
  -- | char c from pattern
  Char ->
  -- | count of c's in input
  Int ->
  -- | total steps due to c
  Int
_addCharSteps pat c count
  | count < 0 = error "invalid char count"
  | count == 0 = 0
  | count == 1 = if c == 'r' then len else len - 1
  | otherwise = len * (count - 1) + _addCharSteps pat c 1
  where
    len = length pat
