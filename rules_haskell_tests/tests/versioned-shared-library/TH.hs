{-# LANGUAGE TemplateHaskell #-}

module TH (addOne, answer) where

import Foreign.C.Types (CInt (..))
import Language.Haskell.TH (Exp, Q, integerL, litE)

foreign import ccall "versioned_add_one" addOne :: CInt -> CInt

-- Calls the C library at compile time.
answer :: Q Exp
answer = litE (integerL (toInteger (addOne 41)))
