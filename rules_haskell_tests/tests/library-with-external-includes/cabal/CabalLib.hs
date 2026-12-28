{-# LANGUAGE CPP #-}

module CabalLib (answer) where

#include <clib.h>

answer :: Int
answer = CLIB_ANSWER
