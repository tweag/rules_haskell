{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import TH (addOne, answer)

main :: IO ()
main = unless ($(answer) == addOne 41) exitFailure
