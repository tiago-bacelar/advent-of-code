module Y2024.Day19 where

import Day
import Utils
import Data.List
import Data.MemoTrie (memo)

day19 = Day 19 (split solve1 solve2 . readInput)

readInput = split (splitStr ", " . head) (drop 2)


possible :: [String] -> String -> Bool
possible towels = ans
    where ans = memo seed
          seed "" = True
          seed stripes = or $ map (\t -> t `isPrefixOf` stripes && ans (drop (length t) stripes)) towels

solve1 = uncurry count . (possible >< id)


ways :: [String] -> String -> Int
ways towels = ans
    where ans = memo seed
          seed "" = 1
          seed stripes = sum $ map (\t -> if t `isPrefixOf` stripes then ans (drop (length t) stripes) else 0) towels

solve2 = sum . uncurry map . (ways >< id)
