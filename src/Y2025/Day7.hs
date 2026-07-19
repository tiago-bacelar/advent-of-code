{-# LANGUAGE TupleSections #-}

module Y2025.Day7 where
import Day
import Utils

import Data.List
import Data.Maybe
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)

day7 = Day 7 (split solve1 solve2) where

readInput :: [String] -> (Int, [[Bool]])
readInput = split (fromJust . findIndex ('S'==) . head) (map (map ('^'==)) . tail)


solve1 input = snd $ foldl processLine ([start],0) splitters
    where (start, splitters) = readInput input
          processLine (rays,c) splits = (removeDups . concat >< (c+) . sum) $ unzip $ map (\i -> if splits !! i then ([i-1,i+1],1) else ([i],0)) rays


addDups :: (Ord a, Num b) => [(a,b)] -> [(a,b)]
addDups = M.toList . foldr (uncurry (M.insertWith (+))) M.empty

solve2 input = sum $ map snd $ foldl processLine [(start,1)] splitters
    where (start, splitters) = readInput input
          processLine rays splits = addDups $ rays >>= (\(i,c) -> if splits !! i then [(i-1,c),(i+1,c)] else [(i,c)])
