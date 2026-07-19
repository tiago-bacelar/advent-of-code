module Y2023.Day1 where
import Day
import Utils
import Data.Char
import Data.List
import List
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day1 = Day 1 (split solve1 solve2)


firstLast :: [a] -> [a]
firstLast [x] = [x,x]
firstLast (x:xs) = [x, last xs]

solve1 = sum . map ((read :: String -> Int) . firstLast . filter isDigit)


toNum :: String -> Int
toNum "zero" = 0
toNum "one" = 1
toNum "two" = 2
toNum "three" = 3
toNum "four" = 4
toNum "five" = 5
toNum "six" = 6
toNum "seven" = 7
toNum "eight" = 8
toNum "nine" = 9
toNum d = read d

aux :: String -> [String]
aux i = getAllTextMatches (i =~ "[0-9]|zero|one|two|three|four|five|six|seven|eight|nine") :: [String]

solve2 = map aux
  
