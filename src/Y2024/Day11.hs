module Y2024.Day11 where
import Day
import Utils
import qualified Data.Map as Map

day11 = Day 11 (split solve1 solve2 . readInput)

readInput = map readInt . splitStr " " . head


step :: Int -> [Int]
step 0 = [1]
step n | even $ length $ str = map readInt $ toList2 $ halfSplit str
       | otherwise = [2024 * n]
    where str = show n

solve1 = length . (!! 25) . iterate (>>= step)


solve2 = sum . map snd . Map.toList . asMap . (!! 75) . iterate (freqMapBind (toFreqMap . step)) . toFreqMap
