module Main where

import qualified Data.IntSet as IntSet (foldl', fromList, size)
import Data.List (permutations, subsequences)
import Numeric (showOct)

main :: IO ()
main = do
  --  input <- readFile "05input"
  let input = "[9] [*9] [/2] [1->9] [oct] [bksp]" -- 42 subsequences (20+15+6+1); should be more!
  let buttons = map (init . drop 1) (words input)

  print $ length (getSequences buttons) -- 84 + 36 + 9 + 1
  print $ getSequences buttons
  let combinations = concatMap permutations (getSequences buttons)
  print $ length combinations -- 84 * 6 = 504

  let set = IntSet.fromList $ map (foldl' apply 0) combinations
  print (IntSet.size set, set) -- 13, should be 22
  print $ IntSet.foldl' (+) 0 set -- 8459: too low!

apply :: Int -> [Char] -> Int
apply n "bksp" =
  case show n of
    [x] -> 0
    xs -> asInt $ init xs
-- Note: showOct :: Integral a => a -> ShowS; type ShowS = String -> String; hence `showOct n ""`
apply n "oct" = asInt $ showOct n ""
apply n ('*' : xs) = n * asInt xs
apply n ('/' : xs) = n `div` asInt xs
apply n [x] = asInt $ show n ++ [x]
apply n [a, '-', '>', b] = asInt [(\j -> if j == a then b else j) i | i <- show n]
apply _ _ = error "invalid pattern"

asInt :: [Char] -> Int
asInt = read

-- WRONG! should also include sequences where buttons are repeated!
getSequences :: [a] -> [[a]]
getSequences lst = filter ((<= 3) . length) (subsequences lst)
