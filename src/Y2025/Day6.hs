{-# LANGUAGE TupleSections #-}

module Y2025.Day6 where
import Day
import Utils

import Data.List
import Data.MemoTrie (memo)

day6 = Day 6 (split solve1 solve2) where

readInput :: [String] -> ([[Int]],[Char])
readInput = split (transpose . map (map readInt . splitStr " ") . take 4) (map head . splitStr " ". (!! 4))


op :: Char -> Int -> Int -> Int
op '+' = (+)
op '*' = (*)

operation :: [Int] -> Char -> Int
operation ps c = foldr1 (op c) ps

solve1 = sum . uncurry (zipWith operation) . readInput


splitBy :: (a -> Bool) -> [a] -> [[a]]
splitBy _ [] = []
splitBy isSep lst = first:splitBy isSep (dropWhile isSep rest)
    where (first, rest) = break isSep lst 

readInput2 :: [String] -> ([[Int]],[Char])
readInput2 = split (map (map readInt) . splitBy (all (' '==)) . transpose . take 4) (map head . splitStr " ". (!! 4))

solve2 = sum . uncurry (zipWith operation) . readInput2
