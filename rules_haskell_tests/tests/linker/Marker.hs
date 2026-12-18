module Marker (marker) where

import Foreign.Ptr (Ptr, WordPtr, ptrToWordPtr)

-- Defined by the test linker, see `test_ld.sh`.
foreign import ccall "&rules_haskell_test_linker" markerPtr :: Ptr ()

marker :: WordPtr
marker = ptrToWordPtr markerPtr
