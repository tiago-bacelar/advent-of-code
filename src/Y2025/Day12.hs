{-# LANGUAGE TupleSections #-}

module Y2025.Day12 where
import Day
import Utils

import Data.List
import Data.Maybe
import qualified Data.Scientific as Sci
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)

day12 = Day 12 (split solve1 solve2) where

type Shape = [[Bool]]

readShape :: [String] -> Shape
readShape = map (map (=='#')) . take 3 . drop 1

readArea :: String -> ((Int,Int),[Int])
readArea = (toPair . map readInt . splitStr "x" >< map readInt . splitStr " ") . toPair . splitStr ": "

readInput :: [String] -> ([Shape],[((Int,Int),[Int])])
readInput = split (map readShape . groupsOf 5 . take 30) (map readArea . drop 30)


presentArea :: Shape -> Int
presentArea = sum . map (count id)

solveArea :: [Shape] -> ((Int,Int),[Int]) -> Bool
solveArea presents ((n,m),ps) = sum (zipWith (*) (map presentArea presents) ps) <= n*m

solve1 input = count (solveArea presents) areas
    where (presents, areas) = readInput input


solve2 = undefined
