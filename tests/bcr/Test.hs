module Main (main) where

import Greeting (greet)
import System.Exit (exitFailure)

main :: IO ()
main
  | greet "world" == "Hello, world!" = pure ()
  | otherwise = exitFailure
