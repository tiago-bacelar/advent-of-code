module Y2024.Day8 where
import Day
import Utils
import qualified Data.Map as Map

day8 = Day 8 (split solve1 solve2) where

size = 50

readInput :: [String] -> [(Char, [(Int,Int)])]
readInput = Map.foldrWithKey (curry (:)) [] . foldr (\(pos, a) -> Map.insertWith (++) a [pos]) Map.empty . filter ((/='.') . snd) . concat . matrixIndexMap (,)

solveN antinodeCheck input = count (\pos -> any (antinodeCheck pos) i) [(x,y) | x <- [0..size-1], y <- [0..size-1]]
    where i = map snd $ readInput input


isAntinode :: (Int,Int) -> [(Int,Int)] -> Bool
isAntinode (x,y) poss = or [(x + x2 == 2*x1) && (y+y2 == 2*y1) | (x1,y1) <- poss, (x2,y2) <- poss, (x1,y1) /= (x2,y2)]

solve1 = solveN isAntinode


isAntinode2 :: (Int,Int) -> [(Int,Int)] -> Bool
isAntinode2 (x,y) poss = or [colinear (x2-x1,y2-y1) (x1-x,y1-y) | (x1,y1) <- poss, (x2,y2) <- poss, (x1,y1) /= (x2,y2)]
    where colinear (a,b) (c,d) = a*d == b*c

solve2 = solveN isAntinode2
