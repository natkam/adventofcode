module Main where

import Data.List (dropWhileEnd, elemIndex, stripPrefix)

main :: IO ()
main = do
  input <- readFile "04input"
  let codes = lines input
  -- part 1
  print $ sum $ map solveLine codes
  -- part 2
  print $ solveLine (concat codes)

getSeq :: [Char] -> [Char] -> Bool
getSeq prefix [] = True
getSeq prefix rest = sentinel `notElem` matchedPrefix && getSeq matchedPrefix updatedRest
  where
    sentinel = '@' -- signals mismatching chars
    getColor a b
      | a == b = b
      | b == '?' = a
      | a == '?' = b
      | otherwise = sentinel
    matchedPrefix = zipWith getColor prefix rest
    updatedRest = drop (length prefix) rest

checkSeq :: [Char] -> Int -> Bool
checkSeq [] _ = False
checkSeq input i
  | i > len || i < 1 = error "invalid index i"
  | i == len = True -- the whole input is also its own prefix
  | otherwise = uncurry getSeq (splitAt i input)
  where
    len = length input

solveLine :: [Char] -> Int
solveLine line =
  case stripQs line of
    [] -> 1
    [x] -> 1
    xs -> 1 + length (takeWhile not (map (checkSeq xs) [1 .. (length xs)]))
  where
    -- strip the leading and trailing '?' chars from a string
    stripQs str = dropWhile (== '?') (dropWhileEnd (== '?') str)

------ Works for input strings without any '?' chars

-- input -> prefix -> length of the prefix
shortestSeq :: [Char] -> [Char] -> Int
shortestSeq [] _ = error "empty input, should not happen"
shortestSeq (x : xs) [] = shortestSeq (x : xs) [x]
shortestSeq xs prefix =
  case stripPrefix prefix xs of
    Nothing -> error "invalid prefix, should not happen"
    Just [] -> length xs
    Just (y : ys)
      | and (zipWith (==) xs (cycle prefix)) -> length prefix
      | otherwise -> shortestSeq xs (prefix ++ [y])
