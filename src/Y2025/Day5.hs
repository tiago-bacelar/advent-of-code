{-# LANGUAGE TupleSections #-}

module Y2025.Day5 where
import Day
import Utils

import Data.List
import Data.MemoTrie (memo)

day5 = Day 5 (split solve1 solve2) where

readInput :: [String] -> ([(Int,Int)],[Int])
readInput = split (map (toPair . map readInt . splitStr "-") . take 177) (map readInt . drop 178)


inRange :: (Int,Int) -> Int -> Bool
inRange (a,b) x = a <= x && x <= b

solve1 input = count (\i -> any (`inRange` i) ranges) ingredients
    where (ranges, ingredients) = readInput input


addRange :: (Int,Int) -> [(Int,Int)] -> [(Int,Int)]
addRange r [] = [r]
addRange (a,b) ((c,d):rs) | b + 1 < c = (a,b) : (c,d) : rs
                          | d + 1 < a = (c,d) : addRange (a,b) rs
                          | otherwise = addRange (min a c, max b d) rs

size :: (Int,Int) -> Int
size (a,b) = b - a + 1 

solve2 = sum . map size . foldr addRange [] . fst . readInput
