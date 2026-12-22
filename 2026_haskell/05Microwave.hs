{-# OPTIONS_GHC -Wall #-}

module Main where

import Data.Char (digitToInt, isDigit)
import qualified Data.IntSet as IntSet
import Data.List (permutations, subsequences)
import Numeric (showOct)

-- | A button on the microwave's keypad.
data Button
  = -- | Appends a digit.
    Digit Int
  | -- | Removes the rightmost digit. If the screen shows a single digit, replaces it with 0.
    Backspace
  | -- | Converts to octal representation.
    Oct
  | -- | Multiplies by the value of the argument.
    Mul Int
  | -- | Divides by the value of the argument, rounded down.
    Div Int
  | -- | Replaces all instances of 'A' with 'B', for `Replace A B`.
    Replace Char Char
  deriving (Show)

main :: IO ()
main = do
  input <- readFile "05input"
  -- strip the square brackets from each button string:
  let buttons = map (parseButton . init . drop 1) (words input)

  -- number of combinations with repetitions: \binom{n + k - 1}{k};
  -- for n=9, k in [0..3]: 1 + 9 + 45 + 165 = 220
  let combinations = concat (take 4 (combsBySize buttons)) -- length: 220
  let samples = concatMap permutations combinations -- length: 1090

  let reachable = IntSet.fromList $ map (foldl' apply 0) samples
  -- print (IntSet.size reachable, reachable) -- 93 numbers
  print $ IntSet.foldl' (+) 0 reachable

parseButton :: String -> Button
parseButton "bksp" = Backspace
parseButton "oct" = Oct
parseButton ('*' : xs) = Mul (read xs)
parseButton ('/' : xs) = Div (read xs)
parseButton [x] | isDigit x = Digit (digitToInt x)
parseButton [a, '-', '>', b] = Replace a b
parseButton s = error ("invalid button: " ++ show s)

-- | Applies the button's action to the integer @n@.
apply :: Int -> Button -> Int
apply n Backspace = n `div` 10
-- Note: showOct :: Integral a => a -> ShowS; type ShowS = String -> String;
-- hence `showOct n ""`
apply n Oct = asInt $ showOct n ""
apply n (Mul k) = n * k
apply n (Div k) = n `div` k
apply n (Digit k) = n * 10 + k
apply n (Replace a b) = asInt (map replace (show n))
  where
    replace c
      | c == a = b
      | otherwise = c

asInt :: String -> Int
asInt = read

-- WRONG! should also include sequences where buttons are repeated!
_combsUpTo3 :: [a] -> [[a]]
_combsUpTo3 lst = filter ((<= 3) . length) (subsequences lst)

-- source: https://rosettacode.org/wiki/Combinations_with_repetitions#Dynamic_Programming
_combsWithRep :: [a] -> Int -> [[a]]
_combsWithRep xs k = combsBySize' xs !! k
  where
    combsBySize' = foldr f ([[]] : repeat [])
    f x = scanl1 $ (++) . map (x :)

-- | Generates a list whose n-th element is the list of all combinations
-- with repetitions of size n.
--
-- >>> take 3 (combsBySize [1, 2])
-- [[[]],[[1],[2]],[[1,1],[1,2],[2,2]]].
combsBySize :: [a] -> [[[a]]]
combsBySize = foldr extendBy ([[]] : repeat [])

-- | Returns a list of lists of lists:
--
-- * 0th elem: unchanged 0th elem of the list passed as the argument;
-- * 1st elem: prepend x to each elem of the 0th list and concat 0th ++ 1st;
-- * 2nd elem: prepend x to each elem of the list from previous step, concat it with 2nd;
--
-- etc., meaning that each consecutive elem of the returned list is longer, because it
-- "contains" all the previous elements (with x prepended the respective number of times).
extendBy :: a -> [[[a]]] -> [[[a]]]
extendBy x = scanl1 $ (++) . map (x :)
