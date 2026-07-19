module Y2024.Day10 where
import Day
import Utils
import Data.Maybe
import Data.Set (Set, singleton, empty, union, size)
import Data.Vector (Vector, (!), (!?), fromList, toList)
import Cp (singl)

type Grid a = Vector (Vector a)

day10 = Day 10 (split solve1 solve2 . readInput)


readInput :: [String] -> Grid Int
readInput = fromList . map (fromList . map (readInt . singl))


scoreGrid :: Grid Int -> Grid (Int, Set (Int,Int))
scoreGrid grid = ans
    where w = length $ grid ! 0
          h = length grid
          ans = fromList [fromList [(grid ! y ! x, calcScore (x,y) (grid ! y ! x)) | x <- [0..w-1]] | y <- [0..h-1]]
          calcScore pos 9 = singleton pos
          calcScore (x,y) e = foldr union empty $ map snd $ filter ((==e+1) . fst) $ map fromJust $ filter isJust $ map (\(i,j) -> ans !? j >>= (!? i)) [(x-1,y), (x+1,y), (x,y-1), (x,y+1)]

solve1 = sum . map (size . snd) . filter ((==0) . fst) . concat . map toList . toList . scoreGrid


scoreGrid2 :: Grid Int -> Grid (Int, Int)
scoreGrid2 grid = ans
    where w = length $ grid ! 0
          h = length grid
          ans = fromList [fromList [(grid ! y ! x, calcScore (x,y) (grid ! y ! x)) | x <- [0..w-1]] | y <- [0..h-1]]
          calcScore pos 9 = 1
          calcScore (x,y) e = sum $ map snd $ filter ((==e+1) . fst) $ map fromJust $ filter isJust $ map (\(i,j) -> ans !? j >>= (!? i)) [(x-1,y), (x+1,y), (x,y-1), (x,y+1)]


solve2 = sum . map snd . filter ((==0) . fst) . concat . map toList . toList . scoreGrid2
