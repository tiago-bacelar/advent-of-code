{-# LANGUAGE TupleSections #-}

module Y2024.Day1 where
import Day
import Utils
import Data.Char
import Data.List
import List
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day1 = Day 1 (split solve1 solve2 . readInput)

readInput = transpose . map (map readInt . splitStr " ")


--solve1 = sum . map ()
solve1 = sum . map (abs . uncurry (-) . toPair) . transpose . map sort


replicateSecond :: ([a], b) -> [(a,b)]
replicateSecond (xs, ys) = map (,ys) xs

calcScore :: (Int,[Int]) -> Int
calcScore (x, l) = x * count (== x) l

solve2 = sum . map calcScore . replicateSecond . toPair
