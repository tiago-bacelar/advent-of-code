{-# LANGUAGE TupleSections #-}

module Y2025.Day9 where
import Day
import Utils

import Data.List
import Data.Maybe
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)

day9 = Day 9 (split solve1 solve2) where

readInput :: [String] -> [(Int,Int)]
readInput = map (toPair . map readInt . splitStr ",")


sqArea :: (Int,Int) -> (Int,Int) -> Int
sqArea (a,b) (c,d) = (abs (a-c) + 1) * (abs (b-d) + 1)

solve1 = maximum . map (uncurry sqArea) . distinctPairs . readInput


inside :: ((Int,Int),(Int,Int)) -> ((Int,Int),(Int,Int)) -> Bool
inside ((x1,y1),(x2,y2)) ((x3,y3),(x4,y4))
  = min x1 x2 < max x3 x4 && min x3 x4 < max x1 x2 && min y1 y2 < max y3 y4 && min y3 y4 < max y1 y2

solve2 input = maximum $ map (uncurry sqArea) $ filter valid $ distinctPairs reds
    where reds = readInput input
          valid corners = all (not . inside corners) $ consecPairsLoop reds
