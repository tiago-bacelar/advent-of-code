{-# LANGUAGE TupleSections #-}

module Y2024.Day24 where

import Day
import Utils
import Data.List hiding (singleton, union)
import Data.Map as Map (Map, empty, toList, fromList, insertWith, (!), keys, member)
import Data.MemoTrie

readInput :: [String] -> (Map String Bool, Map String (String,String,String))
readInput = split (fromList . map ((id >< (=="1")) . toPair . splitStr ": ") . take 90) (fromList . map ((\[a,b,c,d] -> (d,(a,b,c))) . tail . head . matches "([a-z0-9]+) (AND|OR|XOR) ([a-z0-9]+) -> ([a-z0-9]+)") . drop 91)

day24 = Day 24 (split solve1 solve2 . readInput)


operation :: String -> Bool -> Bool -> Bool
operation "AND" = (&&)
operation "OR" = (||)
operation "XOR" = (/=)

asNum :: [Bool] -> Int
asNum [] = 0
asNum (x:xs) = 2 * asNum xs + (if x then 1 else 0)

getValue :: (Map String Bool, Map String (String,String,String)) -> String -> Bool
getValue (inputs, ops) = ans
    where ans = memo seed
          seed x | member x inputs = inputs ! x
                 | otherwise = let (a, op, b) = ops ! x in operation op (ans a) (ans b)

calc (inputs, ops) = map (getValue (inputs, ops)) $ sort $ filter ((=='z') . head) $ keys ops

solve1  = asNum . calc 


toBin :: Int -> [Bool]
toBin 0 = []
toBin x = ((x `mod` 2) /= 0) : toBin (x `div` 2)

vars v = [v ++ (if i < 10 then "0" else "") ++ show i | i <- [0..44]]

comp (_,ops) x y = filter (uncurry (/=) . snd) $ zip [0..] $ zip expectedZ z
    where inputs = fromList $ zip (vars "x") (toBin x ++ repeat False) ++ zip (vars "y") (toBin y ++ repeat False)
          expectedZ = toBin (x + y) ++ repeat False
          z = calc (inputs, ops)

prevs (_, ops) val depth = map (pp . fst) $ takeWhile ((<=depth) . snd) $ weighted_bfs (map (,1) . step) val
    where pp v | member v ops = let (a, op, b) = ops ! v in v ++ "    <- " ++ a ++ " " ++ op ++ " " ++ b
               | otherwise    = v
          step v | member v ops = let (a, op, b) = ops ! v in [a,b]
                 | otherwise    = []

solve2 = prevs
