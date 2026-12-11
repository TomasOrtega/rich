{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map as M

-- | Fibonacci numbers.
fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

data Shape = Circle Double | Rect Double Double deriving (Show, Eq)

area :: Shape -> Double
area (Circle r) = pi * r ^ 2
area (Rect w h) = w * h

main :: IO ()
main = do
  print (take 10 fibs, 'c', "str", 0x1F)
  mapM_ (putStrLn . show) [Circle 1.0, Rect 2 3]
