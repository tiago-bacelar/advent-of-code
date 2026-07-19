{-# LANGUAGE TupleSections #-}

module Y2025.Day8 where
import Day
import Utils

import Data.List
import Data.Maybe
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)

day8 = Day 8 (split solve1 solve2) where

readInput :: [String] -> [(Int,Int,Int)]
readInput = map (toPair3 . map readInt . splitStr ",")


distsq :: (Int,Int,Int) -> (Int,Int,Int) -> Int
distsq (a,b,c) (d,e,f) = (a-d)^2 + (b-e)^2 + (c-f)^2

updateIDs :: (Int,Int) -> [Int] -> [Int]
updateIDs (a,b) l = map (\x -> if x == oldID then newID else x) l
    where oldID = l !! a
          newID = l !! b

solve1 input = product $ take 3 $ sortOn negate $ map snd $ M.toList $ asMap $ toFreqMap $ foldl' (flip updateIDs) [0..length boxes-1] connections
    where boxes = readInput input
          connections = take 1000 $ map (square fst) $ sortOn (uncurry distsq . square snd) $ distinctPairs $ zip [0..] boxes


isOver :: [Int] -> Bool
isOver (x:xs) = all (x==) xs

--optimize with binary search? (i already drop the first 1000, but i have a feeling its not enough)
solve2 input = uncurry (*) . square fstOf3 . fst . fromJust . find (isOver . snd) $ drop 1000 $ zip (undefined : map (square snd) conns) $ scanl' (flip updateIDs) [0..length boxes-1] $ map (square fst) conns
    where boxes = readInput input
          conns = sortOn (uncurry distsq . square snd) $ distinctPairs $ zip [0..] boxes
