module Main (main) where

import Marker (marker)
import TH (markerAtCompileTime)

-- The test is that this links and that `TH` compiles, see `test_ld.sh`.
main :: IO ()
main = print (markerAtCompileTime, marker)
