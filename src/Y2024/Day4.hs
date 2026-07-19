module Y2024.Day4 where
import Day
import Utils
import Data.Char
import Data.List
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day4 = Day 4 (split solve1 solve2) where


allDirections :: [[[a]] -> [[a]]]
allDirections = concat [[x, map reverse . x] | x <- [id, transpose, diagonals, diagonals . rotate]]

solve1 = sum . map (length . matches "XMAS") . concat . listSplit allDirections


--for 3x3 grids
isXMAS :: [[Char]] -> Bool
isXMAS = all (any (=="MAS") . listSplit [id, reverse]) . listSplit [diagonal, diagonal . rotate]

grids :: Int -> Int -> [[a]] -> [[[a]]]
grids w h xss = listSplit [map (take w . drop i) . take h . drop j | i <- [0..lx-w], j <- [0..ly-h]] xss
    where lx = length xss
          ly = length $ head xss

solve2 = count isXMAS . grids 3 3
