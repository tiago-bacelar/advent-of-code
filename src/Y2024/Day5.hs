{-# LANGUAGE TupleSections #-}

module Y2024.Day5 where
import Day
import Utils
import Data.Char
import Data.List
import Data.Maybe
import Text.Regex.TDFA
import Text.Regex.TDFA.Text ()

day5 = Day 5 (split solve1 solve2) where

readInput :: [String] -> ([(Int,Int)],[[Int]])
readInput = split (map (toPair . map readInt . splitStr "|") . take 1176) (map (map readInt . splitStr ",") . drop 1177)


passesRule (a,b) update = fromMaybe True comp
    where comp = do {
        posA <- findIndex (==a) update;
        posB <- findIndex (==b) update;
        return (posA <= posB);
    }

passesAllRules (rules, update) = all (flip passesRule update) rules

replicateFirst :: (a, [b]) -> [(a,b)]
replicateFirst (xs, ys) = map (xs,) ys

solve1 = sum . map (middle . snd) . filter passesAllRules . replicateFirst . readInput


topoSort :: Eq a => [(a,a)] -> [a] -> [a]
topoSort rules [] = []
topoSort rules xs = x : topoSort rules (filter (/=x) xs)
    where x = fromJust $ find (\y -> not $ any (\(a,b) -> y == b && a `elem` xs) rules) xs

solve2 = sum . map middle . map (uncurry topoSort) . filter (not . passesAllRules) . replicateFirst . readInput
