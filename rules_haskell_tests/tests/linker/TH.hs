{-# LANGUAGE TemplateHaskell #-}

module TH (markerAtCompileTime) where

import Language.Haskell.TH (integerL, litE)
import Marker (marker)

-- To run this splice, GHC links `Marker` into a temporary shared library and
-- loads it, see `test_ld.sh`. The value of `marker` depends on where that
-- library is loaded, so we only force it, to keep the output reproducible.
markerAtCompileTime :: Integer
markerAtCompileTime = $(marker `seq` litE (integerL 42))
