module Y2024.Day7 where
import Day
import Utils

day7 = Day 7 (split solve1 solve2) where

readInput = map ((readInt >< map readInt . splitStr " ") . toPair . splitStr ": ")

operators1 = [(*), (+)]

possible :: [(Int -> Int -> Int)] -> (Int, [Int]) -> Bool
possible operators (n, [x]) = n == x
possible operators (n, x:y:xs) | n < x = False
                               | otherwise = or [possible operators (n, (o x y) : xs) | o <- operators]

solve1 = sum . map fst . filter (possible operators1) . readInput


operators2 = [(*), (+), curry (readInt . uncurry (++) . square show)]

solve2 = sum . map fst . filter (possible operators2) . readInput
