{-# LANGUAGE TupleSections #-}

module Y2024.Day16 where

import Day
import Utils
import Data.List
import Data.Maybe
import Data.Vector as Vector (Vector, (!), (!?), fromList, toList)
import qualified Data.Map as Map

day16 = Day 16 (split solve1 solve2 . readInput)

type Grid = Vector (Vector Char)
type State = ((Int,Int),(Int,Int))

readInput = split3 (fromList . map fromList) (split (fromJust . matrixFindIndex (== 'S')) (const (1,0))) (fromJust . matrixFindIndex (== 'E'))
size = 141


moves :: Grid -> State -> [(State, Int)]
moves grid ((x,y),(dx,dy)) | grid ! (y+dy) ! (x+dx) == '#' = rotations
                           | otherwise = (((x+dx,y+dy),(dx,dy)),1) : rotations
    where rotations = map (,1000) $ [((x,y),(dy,-dx)), ((x,y),(-dy,dx))]

solve1 (grid, start, end) = snd $ fromJust $ find ((== end) . fst . fst) $ weighted_bfs (moves grid) $ start


solve2 (grid, start, end) = length $ nub $ map (fst . fst) $ filter inBestPath $ takeWhileInc ((/=end) . fst . fst) $ weighted_bfs (moves grid) start
    where bestScore = solve1 (grid, start, end)
          inBestPath ((pos,(dx,dy)), d) = bestScore == d + (fromJust $ Map.lookup (pos,(-dx,-dy)) fromEnd)
          fromEnd = Map.fromListWith min $ (>>= weighted_bfs (moves grid)) $ map (end,) [(0,1),(0,-1),(1,0),(-1,0)]
