module Y2024.Day12 where
import Day
import Utils
import Data.Set as Set (Set, insert, singleton, empty, union, difference, size, fromList, member, elemAt)
import Data.Vector as Vector (Vector, (!), (!?), length, fromList, toList)

day12 = Day 12 (split solve1 solve2 . readInput)

regions :: Vector (Vector Char) -> [Set (Int,Int)]
regions v = generateRegions (Set.fromList [(x,y) | x <- [0..w-1], y <- [0..h-1]]) empty
    where w = Vector.length $ v ! 0
          h = Vector.length v
          neighbours (x,y) = filter (\(x2,y2) -> maybe False (==(v ! y ! x)) ((v !? y2) >>= (!? x2))) (adjacent (x,y))
          generateRegions s vis | size s == 0 = []
                                | otherwise = ans : generateRegions (difference s ans) new_vis
                                    where (ans, new_vis) = (Set.fromList >< id) $ dfs_visited neighbours vis (elemAt 0 s)

readInput :: [String] -> [Set (Int,Int)]
readInput = regions . Vector.fromList . map Vector.fromList


perimeter :: Set (Int,Int) -> Int
perimeter s = foldr (\(x,y) -> (+) (count (not . flip member s) [(x-1,y),(x+1,y),(x,y-1),(x,y+1)])) 0 s

solve1 = sum . map (uncurry (*) . split size perimeter)


sides :: Set (Int,Int) -> Int
sides s = foldr (\(x,y) -> (+) (turns (x,y) $ filter (flip member s) [(x-1,y),(x+1,y),(x,y-1),(x,y+1)])) 0 s
    where turns _ [] = 4
          turns _ [a] = 2
          turns (x,y) [(x1,y1),(x2,y2)] | x1 == x2 || y1 == y2 = 0
                                        | otherwise = 1 + count (flip member s) [(x,y-dy),(x-dx,y)] + count (not . flip member s) [(x+dx,y+dy)]
                                            where (dx,dy) = (sum [x1-x, x2-x], sum [y1-y, y2-y])
          turns (x,y) [(x1,y1),(x2,y2),(x3,y3)] = count (not . flip member s) (if dx == 0 then [(x-1,y+dy),(x+1,y+dy)] else [(x+dx,y-1),(x+dx,y+1)])
            where (dx,dy) = (sum [x1-x,x2-x,x3-x], sum [y1-y,y2-y,y3-y])
          turns (x,y) [a,b,c,d] = count (not . flip member s) [(x-1,y-1),(x-1,y+1),(x+1,y-1),(x+1,y+1)]

solve2 = sum . map (uncurry (*) . split size sides)
