module Y2024.Day25 where

import Day
import Utils
import Data.List

readInput :: [String] -> ([[Int]],[[Int]])
readInput = square (map (map (+ (-1)) . map (count (=='#')) . transpose)) . split (filter ((=='#').head.head)) (filter ((=='.').head.head)) . map init . groupsOf 8

day25 = Day 25 (split solve1 solve2 . readInput)


fits :: [Int] -> [Int] -> Bool
fits lock key = all ((<= 5) . uncurry (+)) $ zip lock key

solve1 (locks, keys) = count id [fits l k | l <- locks, k <- keys]


solve2 = undefined
