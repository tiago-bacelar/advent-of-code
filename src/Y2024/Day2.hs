{-# LANGUAGE TupleSections #-}

module Y2024.Day2 where

import Day
import Utils
import Data.Char
import Data.List
import List
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day2 = Day 2 (split solve1 solve2) where

readInput = map (map readInt . splitStr " ")


isSafe :: [Int] -> Bool
isSafe = uncurry (||) . split (all $ uncurry (&&) . split (>=1) (<=3)) (all $ uncurry (&&) . split (<= -1) (>= -3)) . map (uncurry (-)) . consecPairs

solve1 = count isSafe . readInput


replicateSecond :: ([a], b) -> [(a,b)]
replicateSecond (xs, ys) = map (,ys) xs

solve2 = count (or . map (isSafe . uncurry deleteAt) . replicateSecond . split (flip take [0..] . length) id) . readInput
