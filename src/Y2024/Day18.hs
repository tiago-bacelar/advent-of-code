{-# LANGUAGE TupleSections #-}

module Y2024.Day18 where

import Day
import Utils
import Data.List
import Data.Maybe
import Data.Set as Set (fromList, member)

day18 = Day 18 (split solve1 solve2 . readInput)

readInput = map (square readInt . toPair . splitStr ",")
maxX = 70
maxY = 70


search = (\ws -> filter (not . flip member ws) . adjacentInBounds (maxX+1,maxY+1)) . fromList

solve1 = fmap snd . find (((maxX,maxY)==) . fst) . flip weighted_bfs (0,0) . fmap (map (,1)) . search . take 1024


possible = elem (maxX,maxY) . flip bfs (0,0) . search

solve2 l = fmap (l!!) $ lower_bound (not . possible . flip take l . (+1)) 0 (length l - 1)
