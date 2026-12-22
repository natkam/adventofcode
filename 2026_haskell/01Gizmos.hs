module Main where

import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Utils (counter)

main :: IO ()
main = do
  input <- readFile "01input"

  let ids = map read (lines input) :: [Int]
  let counted = sortBy (comparing snd) $ Map.toList (counter ids)

  let mostCommon = productOfKeys $ take 3 (reverse counted)
  print mostCommon

  let leastCommon = productOfKeys $ take 3 counted
  print leastCommon

-- Multiply the first elements of all the tuples in the list
productOfKeys :: [(Int, Int)] -> Int
productOfKeys = product . map fst
