module Main where

import Data.List (sortBy)
import Data.Ord (comparing)

import Utils (counter)

main :: IO ()
main = do
  input <- readFile "01input"

  let ids = map read (lines input) :: [Int]
  let counted = sortBy (comparing snd) $ counter ids

  let mostCommon = solve $ drop (length counted - 3) counted
  print mostCommon

  let leastCommon = solve $ take 3 counted
  print leastCommon

-- Multiply the first elements of all the tuples in the list
solve :: [(Int, Int)] -> Int
solve = foldl (flip ((*) . fst)) 1
