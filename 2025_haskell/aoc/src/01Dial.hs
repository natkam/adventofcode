module Main (main) where

import Data.List (group)

main :: IO ()
main = do
  input <- readFile "01input"
  putStrLn input
