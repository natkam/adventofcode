module Main where

import Data.List (elemIndex, sortBy, sortOn)
import Data.Ord (comparing)

import Utils (counter, rotate)

main :: IO ()
main = do
  input <- readFile "02input"
  let instr = init input -- the last character is a newline

  -- The robot always takes the first step, even if the 1st char of the pattern matches
  -- the 1st char of the instruction, so actually we start with the distance 1, and the
  -- pattern is "rotated" by 1 char:
  let pattern = "roygbv"
  print $ calcDistance instr (rotate pattern) 1

  print $ counter instr
  let orderedPattern = zip pattern [0..]
  -- FIXME
  let sorted = sortBy (comparing (elemIndex orderedPattern . fst)) (counter instr)
  print $ sorted


-- instructions -> pattern -> distance so far -> total distance
calcDistance :: [Char] -> [Char] -> Int -> Int
calcDistance [] _ d = d - 1
calcDistance _ [] _ = error "empty pattern"
calcDistance (x : xs) (p : ps) d
  | x == p = calcDistance xs (ps ++ [p]) (d + 1)
  | otherwise = calcDistance (x : xs) (ps ++ [p]) (d + 1)
