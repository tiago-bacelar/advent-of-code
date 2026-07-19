{-# LANGUAGE TupleSections #-}

module Y2025.Day11 where
import Day
import Utils

import Data.List
import Data.Maybe
import qualified Data.Scientific as Sci
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)

day11 = Day 11 (split solve1 solve2) where

readInput :: [String] -> M.Map String [String]
readInput = M.fromList . map ((id >< splitStr " ") . toPair . splitStr ": ")


noPaths :: M.Map String [String] -> String -> Int
noPaths conns = aux
    where aux = memo seed
          seed "out" = 1
          seed s = sum $ map aux $ conns M.! s

solve1 = (`noPaths` "you") . readInput


paths :: M.Map String [String] -> [String] -> String -> FreqMap [Bool]
paths conns stops = aux
    where aux = memo seed
          seed "out" = toFreqMap [[False,False]]
          seed s = toFreqMapWeighted $ map (zipWith (||) mask >< id) $ conns M.! s >>= (M.toList . asMap . aux)
            where mask = map (s==) stops

solve2 input = (M.! [True,True]) $ asMap $ paths conns ["dac", "fft"] "svr"
    where conns = readInput input
