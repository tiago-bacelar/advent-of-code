{-# LANGUAGE TupleSections #-}

module Y2024.Day6 where
import Day
import Utils
import Data.List
import Data.Maybe
import qualified Data.Set as Set
import Data.Vector (Vector, (!), fromList)

day6 = Day 6 (split solve1 solve2) where

--returns a pair (x,y), meaning the found elem is at m !! y !! x
findMatrixIndex :: (a -> Bool) -> [[a]] -> Maybe (Int,Int)
findMatrixIndex f [] = Nothing
findMatrixIndex f (l:ls) = maybe (fmap (id >< (+1)) $ findMatrixIndex f ls) (Just . (,0)) (findIndex f l)

readInput :: [String] -> ([String],((Int,Int),(Int,Int)))
readInput = split id ((,(0,-1)) . fromJust . findMatrixIndex (=='^'))


type Grid = Vector (Vector Bool)
toGrid = fromList . map (fromList . map (=='#'))

step :: Grid -> ((Int,Int),(Int,Int)) -> ((Int,Int),(Int,Int))
step grid ((x,y),(vx,vy)) | grid ! y2 ! x2 = ((x,y),(-vy,vx))
                          | otherwise = ((x2,y2),(vx,vy))
    where (x2, y2) = (x+vx, y+vy)

isEdge (x,y) = x == 0 || y == 0 || x == 129 || y == 129

patrol grid = takeWhileInc (not . isEdge . fst) . iterate (step grid)

solve1 = Set.size . Set.fromList . map fst . uncurry patrol . (toGrid >< id) . readInput



isLoop :: Grid -> ((Int,Int),(Int,Int)) -> Bool
isLoop grid = hasRepeated Set.empty . map snd . patrol grid
    where hasRepeated prevs [] = False
          hasRepeated prevs (x:xs) | Set.member x prevs = True
                                   | otherwise = hasRepeated (Set.insert x prevs) xs

setMatrixAt :: a -> (Int,Int) -> [[a]] -> [[a]]
setMatrixAt x (i,j) = updateAt (setAt x i) j

allBlocks (grid, (pos,v)) = [(setMatrixAt '#' (i,j) grid, (pos,v)) | i <- [0..129], j <- [0..129], (i,j) /= pos]

solve2 = count (uncurry isLoop . (toGrid >< id)) . allBlocks . readInput
