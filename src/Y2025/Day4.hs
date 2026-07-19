{-# LANGUAGE TupleSections #-}

module Y2025.Day4 where
import Day
import Utils

import Data.List
import Data.MemoTrie (memo)

day4 = Day 4 (split solve1 solve2) where

readInput :: [String] -> [[Bool]]
readInput = map (map (== '@'))

removable :: [[Bool]] -> [[Bool]]
removable grid = [[b && isRemovable x y | (x,b) <- zip [0..] row] | (y,row) <- zip [0..] grid]
    where isRemovable x y = count (\(x',y') -> grid !! y' !! x') (adjacentDiagInBounds (135,135) (x,y)) < 4

solve1 = count id . concat . removable . readInput


remove :: [[Bool]] -> [[Bool]] -> [[Bool]]
remove grid rs = zipWith (zipWith f) grid rs
    where f b r = b && not r

solve2 = sum . unfoldr aux . readInput
    where aux grid | removedNo == 0 = Nothing
                   | otherwise      = Just (removedNo,next)
            where rs = removable grid
                  removedNo = count id $ concat rs
                  next = remove grid rs
