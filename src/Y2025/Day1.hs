module Y2025.Day1 where
import Day
import Utils
import Cp (cond)

day1 = Day 1 (split solve1 solve2) where

readInput :: [String] -> [Int]
readInput = map (uncurry (*) . (cond (=='R') (const 1) (const $ -1) >< readInt) . split head tail)

solve1 :: [String] -> Int
solve1 = count (==0) . map (`mod` 100) . scanl (+) 50 . readInput

solve2 :: [String] -> Int
solve2 = sum . map snd . scanl (\(s,_) d -> ((s+d) `mod` 100, f s d)) (50,0) . readInput
    where f 0 d = (abs d) `div` 100
          f s d = if s+d > 0
                  then (s+d) `div` 100
                  else (-s-d) `div` 100 + 1
