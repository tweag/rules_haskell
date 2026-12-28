{-# LANGUAGE CPP #-}

module Main where

main :: IO ()
#if MIN_VERSION_base(4,0,0)
main = pure ()
#else
main = fail "MIN_VERSION_base(4,0,0) is false"
#endif
