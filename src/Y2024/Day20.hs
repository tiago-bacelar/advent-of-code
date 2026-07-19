{-# LANGUAGE TupleSections #-}

module Y2024.Day20 where

import Day
import Utils
import Data.Maybe
import Data.List (nub)
import Data.Set (Set, fromList, member)
import Data.Map (Map, empty, insert, (!))

readInput :: [String] -> (Set (Int,Int), (Int,Int), (Int,Int))
readInput = split3 (fromList . map fst . filter ((=='#') . snd) . concat . matrixIndexMap (,)) (fromJust . matrixFindIndex (=='S')) (fromJust . matrixFindIndex (=='E'))
size = (141,141)

day20 = Day 20 (solveDay20 . readInput)
solveDay20 (walls, start, finish) = (solve1,solve2) where
    
    path :: [(Int,Int)]
    path = dfs (filter (not . flip member walls) . adj) start --dfs is enough since there is only one path

    scores :: Map (Int,Int) Int
    scores = foldr (uncurry insert) empty $ zip (reverse path) [0..]

    adj = adjacentInBounds size

    cheats2 :: Set (Int,Int) -> (Int,Int) -> [((Int,Int),Int)]
    cheats2 _walls pos = nub [(pos2,2) | pos1 <- filter (flip member _walls) $ adj pos, pos2 <- filter (/=pos) $ adj pos1, not $ member pos2 walls]

    solve1 = length $ [(pos,posf) | pos <- path, (posf,d) <- cheats2 walls pos, (scores ! pos) - (scores ! posf + d) >= 100]


    cheats20 :: Set (Int,Int) -> (Int,Int) -> [((Int,Int),Int)]
    cheats20 _walls = filter (not . flip member _walls . fst) . takeWhile ((<=20) . snd) . weighted_bfs (map (,1) . adj)

    solve2 = length $ [(pos,posf) | pos <- path, (posf,d) <- cheats20 walls pos, (scores ! pos) - (scores ! posf + d) >= 100]
