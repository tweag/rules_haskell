{-# LANGUAGE CPP #-}

module Lib (answer) where

#include <clib.h>

answer :: Int
answer = CLIB_ANSWER
