{-# OPTIONS_GHC -Wall #-}

module Main where

import Control.Monad (zipWithM)
import Data.List (dropWhileEnd, find, stripPrefix)
import Data.Maybe (fromMaybe)

main :: IO ()
main = do
  codes <- lines <$> readFile "04input"
  -- part 1
  print $ sum $ map solveLine codes
  -- part 2
  print $ solveLine (concat codes)

-- | Can the @prefix@ (possibly repeated) generate the @rest@?
-- Whether the consecutive chars of both strings match is determined by `matchColor`.
checkMatch :: [Char] -> [Char] -> Bool
checkMatch _ [] = True
checkMatch prefix rest =
  case zipWithM matchColor prefix chunk of
    Nothing -> False
    Just matched -> checkMatch matched remaining
  where
    (chunk, remaining) = splitAt (length prefix) rest

-- | Determines the "combined" value of two chars, treating '?' as a wildcard.
-- If the chars are not equal and neither is a '?', returns Nothing.
matchColor :: Char -> Char -> Maybe Char
matchColor a b
  | a == b = Just b
  | a == '?' = Just b
  | b == '?' = Just a
  | otherwise = Nothing

checkSeq :: [Char] -> Int -> Bool
checkSeq [] _ = False
checkSeq input i
  | i > len || i < 1 = error "invalid index i"
  | i == len = True -- the whole input is also its own prefix
  | otherwise = uncurry checkMatch (splitAt i input)
  where
    len = length input

solveLine :: [Char] -> Int
solveLine line = fromMaybe 1 (find (checkSeq xs) [1 .. length xs])
  where
    xs = stripQs line

-- | Strips the leading and trailing '?' chars from a string.
stripQs :: String -> String
stripQs = dropWhile (== '?') . dropWhileEnd (== '?')

------ Works for input strings without any '?' chars

_shortestSeq ::
  -- | input
  [Char] ->
  -- | prefix
  [Char] ->
  -- | length of the prefix
  Int
_shortestSeq [] _ = error "empty input"
_shortestSeq input@(x : _) [] = _shortestSeq input [x]
_shortestSeq xs prefix =
  case stripPrefix prefix xs of
    Nothing -> error "invalid prefix"
    Just [] -> length xs
    Just (y : _)
      | and (zipWith (==) xs (cycle prefix)) -> length prefix
      | otherwise -> _shortestSeq xs (prefix ++ [y])
