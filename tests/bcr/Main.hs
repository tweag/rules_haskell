module Main (main) where

import Greeting (greet)

main :: IO ()
main = putStrLn (greet "rules_haskell")
