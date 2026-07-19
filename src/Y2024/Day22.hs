module Y2024.Day22 where

import Day
import Utils
import Data.Bits
import Data.Map (Map, empty, toList, insert, insertWith)

readInput = map readInt

day22 = Day 22 (split solve1 solve2 . readInput)


mix f secret = (f secret) `xor` secret

prune = (`mod` 16777216) --last 24 bits


next :: Int -> Int
next = prune . mix (*2048) . prune . mix (`div` 32) . prune . mix (*64) -- 11, 5 and 6 bit shifts

solve1 = sum . map ((!! 2000) . iterate next)


lastDigit = (`mod` 10)

prices :: [Int] -> Map (Int,Int,Int,Int) Int
prices (a:b:c:d:e:xs) = insert (b-a,c-b,d-c,e-d) e $ prices (b:c:d:e:xs)
prices _ = empty

solve2 seeds = maximum $ map snd $ toList difs
    where maps = map (prices . map lastDigit . (take 2000) . iterate next) seeds
          difs = foldr (uncurry (insertWith (+))) empty (maps >>= toList)
