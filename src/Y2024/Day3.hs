module Y2024.Day3 where
import Day
import Utils
import Data.List
import Data.Char
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day3 = Day 3 (split solve1 solve2) where

readInput = concat . intersperse "\n"
mulRegex = "mul\\(([0-9]{1,3}),([0-9]{1,3})\\)"


solve1 = sum . map (uncurry (*) . square readInt . split (!! 1) (!! 2)) . matches mulRegex . readInput


solve2 = solve1 . map (head . splitStr "don't()") . splitStr "do()" . readInput
