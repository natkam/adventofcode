module Main (main) where

import Data.List (sort)
import Data.List.NonEmpty (group, head)

main :: IO ()
main = do
  input <- readFile "01input"

  let ids = map read (lines input) :: [Int]
  let grouped = group . sort $ ids
  let counted = sort $ map (\x -> (length x, Data.List.NonEmpty.head x)) grouped

  let mostCommon = solve $ drop (length counted - 3) counted
  print mostCommon

  let leastCommon = solve $ take 3 counted
  print leastCommon

-- Multiply the second elements of all the tuples in the list
solve :: [(Int, Int)] -> Int
solve = foldl (flip ((*) . snd)) 1
