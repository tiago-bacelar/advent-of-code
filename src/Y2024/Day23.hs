module Y2024.Day23 where

import Day
import Utils
import Data.List hiding (singleton, union)
import Data.Set as Set (Set, member, union, insert, toList, singleton, size)
import Data.Map as Map (Map, empty, toList, insertWith, (!), keys)

readInput :: [String] -> Map String (Set String)
readInput = foldr (uncurry (insertWith union) . (id >< singleton)) empty . uncurry (++) . split id (map swap) . map (toPair . splitStr "-")

day23 = Day 23 (split solve1 solve2 . readInput)


groupsOf3 :: Map String (Set String) -> [(String,String,String)]
groupsOf3 m = [(x,y,z) | (x,ys) <- Map.toList m, y <- Set.toList ys, z <- Set.toList (m ! y), member x (m ! z), x < y, y < z]

solve1 = count (elem 't' . map head . toList3) . groupsOf3


allGroups :: Map String (Set String) -> [String] -> [Set String]
allGroups m [] = []
allGroups m (x:xs) = singleton x : map maybeAdd (allGroups m xs)
    where maybeAdd ys = if all (flip member (m ! x)) ys then Set.insert x ys else ys

solve2 m = concat $ intersperse "," $ sort $ Set.toList $ head $ sortOn ((0-) . size) $ allGroups m (keys m)
