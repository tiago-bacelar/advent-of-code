module Y2025.Day2 where
import Day
import Utils

day2 = Day 2 (split solve1 solve2) where

readInput :: [String] -> [(Int,Int)]
readInput = map (toPair . map readInt . splitStr "-") . splitStr "," . head


isRepeatedN :: Int -> Int -> Bool
isRepeatedN n x = d `mod` n == 0 && x `mod` q == 0
    where d = ceiling $ logBase 10 (fromIntegral x)
          q = sum [10^(i*d `div` n) | i <- [0..n-1]]

isInvalidID1 :: Int -> Bool
isInvalidID1 x = isRepeated 2 x

solve1 :: [String] -> Int
solve1 = sum . filter isInvalidID1 . concat . map (\(x,y) -> [x..y]) . readInput


isRepeated :: Int -> Int -> Bool
isRepeated n x = d `mod` n == 0 && x `mod` q == 0
    where d = ceiling $ logBase 10 (fromIntegral x)
          q = sum [10^(i*d `div` n) | i <- [0..n-1]]

isInvalidID2 :: Int -> Bool
isInvalidID2 x = or $ map (`isRepeated` x) [2..d]
    where d = ceiling $ logBase 10 (fromIntegral x)


solve2 :: [String] -> Int
solve2 = sum . filter isInvalidID2 . concat . map (\(x,y) -> [x..y]) . readInput
