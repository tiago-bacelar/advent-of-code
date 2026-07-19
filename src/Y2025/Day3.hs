{-# LANGUAGE TupleSections #-}

module Y2025.Day3 where
import Day
import Utils

import Data.List
import Data.MemoTrie (memo)

day3 = Day 3 (split solve1 solve2) where

readInput :: [String] -> [[Int]]
readInput = map (map (readInt . singleton))

maxBat :: [Int] -> Int
maxBat [x] = 0
maxBat (x:xs) = (10*x + maximum xs) `max` maxBat xs

solve1 = sum . map maxBat . readInput

{-
maxBatN :: Int -> [Int] -> Int
maxBatN 0 _ = 0
maxBatN n (x:xs) | l < n     = 0
                 | l == n    = sum $ zipWith (*) (reverse (x:xs)) (iterate (10*) 1)
                 | otherwise = (10^(n-1)*x + maxBatN (n-1) xs) `max` maxBatN n xs
    where l = length (x:xs)
-}

maxBat12 xs = aux (12,0)
    where l = length xs
          aux = memo seed
          seed (0,_) = 0
          seed (n,i) | l-i < n   = 0
                     | l-i == n  = sum $ zipWith (*) (reverse (drop i xs)) (iterate (10*) 1)
                     | otherwise = (10^(n-1)*(xs!!i) + aux (n-1, i+1)) `max` aux (n,i+1)

solve2 = sum . map maxBat12 . readInput
