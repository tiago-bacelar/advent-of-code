{-# LANGUAGE TupleSections #-}

module Y2025.Day10 where
import Day
import Utils

import Data.List
import Data.Maybe
import Data.String
import qualified Data.Scientific as Sci
import qualified Data.Set as S
import qualified Data.Map as M
import Data.MemoTrie (memo)
import qualified Numeric.Optimization.MIP.Solver as MIP
import qualified Numeric.Optimization.MIP.Base as MIP
import Numeric.Optimization.MIP ((.==.))

day10 = Day 10 (split solve1 solve2) where

before :: Char -> String -> String
before c = takeWhile (/=c)

after :: Char -> String -> String
after c = tail . dropWhile (/=c)

type Machine = ([Bool],[[Int]],[Int])

readInput :: [String] -> [Machine]
readInput = map (split3 (map (=='#') . before ']' . tail) (map (map readInt . splitStr "," . before ')') . splitStr ") (" . after '(') (map readInt . splitStr "," . before '}' . after '{'))


solveMachine1 :: Machine -> Int
solveMachine1 (goal, buttons, _) = snd $ fromJust $ find ((==goal) . fst) $ weighted_bfs adj (map (const False) goal)
    where adj state = [(foldr (updateAt not) state ls, 1) | ls <- buttons]

solve1 = sum . map solveMachine1 . readInput


solveMachine2 :: Machine -> IO Int
solveMachine2 (_, buttons, goal) = (fromJust . (>>= Sci.toBoundedInteger) . MIP.solObjectiveValue) <$> MIP.solve MIP.lpSolve MIP.def problem
    where problem = MIP.def { MIP.objectiveFunction = obj, MIP.constraints = constrs, MIP.varDomains = doms }
          obj = MIP.ObjectiveFunction Nothing MIP.OptMin (sum $ map MIP.varExpr vars)
          constrs = [sum [MIP.varExpr v | (v,b) <- zip vars buttons, i `elem` b] .==. fromIntegral y | (i,y) <- zip [0..] goal]
          doms = M.fromList $ [(v, (MIP.IntegerVariable, (MIP.Finite 0, MIP.PosInf))) | v <- vars]
          vars = map (fromString . ('x':) . show) [0..length buttons - 1]

solve2 = fmap sum . sequence . map solveMachine2 . readInput
