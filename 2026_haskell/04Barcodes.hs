module Main where

import Data.List (dropWhileEnd, elemIndex, splitAt, stripPrefix)

main :: IO ()
main = do
  let inputs = ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]
  let correct = 16

--  print $ foldl' (+) 0

  input <- readFile "04input"
  let line = head (lines input)
  let str = stripQs line

  print (splitAt 1 str, splitAt 2 str, splitAt 3 str)
  let filled = getPrefix "v" "o"
  print (str, filled)
  let filled = uncurry getPrefix (splitAt 2 str)
  print (str, filled)

------ Works for input strings without any '?' chars

-- input -> prefix -> length of the prefix
shortestSeq :: [Char] -> [Char] -> Int
shortestSeq [] _ = error "empty input, should not happen"
shortestSeq (x : xs) [] = shortestSeq (x : xs) [x]
shortestSeq xs prefix =
  case stripPrefix prefix xs of
    Nothing -> error "invalid prefix, should not happen"
    Just "" -> length xs
    Just (y : ys)
      | and (zipWith (==) xs (cycle prefix)) -> length prefix
      | otherwise -> shortestSeq xs (prefix ++ [y])

------ For inputs with '?' chars:

-- strip the leading and trailing '?' chars from a string
stripQs :: [Char] -> [Char]
stripQs str = dropWhile (== '?') (dropWhileEnd (== '?') str)

-- prefix -> rest -> prefix with chars filled where necessary
getPrefix :: [Char] -> [Char] -> [Char]
getPrefix prefix rest = takeWhile (/= sentinel) (zipWith getColor (cycle prefix) rest)
  where
    sentinel = '@' -- signals mismatching chars
    getColor a b
      | a == b = b
      | b == '?' = a
      | a == '?' = b
      | otherwise = sentinel

checkSequence :: [Char] -> Int -> Bool
checkSequence [] _ = False
checkSequence xs i
  | i > lenxs = error "index out of range"
  | i == lenxs = True -- the whole input is also its own prefix
  | otherwise = length seq == lenxs - i
  where
    lenxs = length xs
    seq = uncurry getPrefix (splitAt i xs)

solveLine :: [Char] -> Int
solveLine line =
  case stripQs line of
    [] -> 1
    x : [] -> 1
    xs -> 1 + length (takeWhile not (map (checkSequence xs) [1..(length xs)]))
