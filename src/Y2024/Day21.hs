{-# LANGUAGE TupleSections #-}

module Y2024.Day21 where

import Day
import Utils
import Data.Maybe
import Control.Monad
import Data.MemoTrie (memo)

day21 = Day 21 (split solve1 solve2)

numPad = ["789","456","123"," 0A"]
dirPad = [" ^A","<v>"]


findNumKey c = fromJust $ matrixFindIndex (c==) numPad
findDirKey c = fromJust $ matrixFindIndex (c==) dirPad

sequences :: [[Char]] -> ((Int,Int),(Int,Int)) -> [String]
sequences pad = ans
    where ans = memo seed
          seed ((x0,y0),(x1,y1)) | (x0,y0) == (x1,y1) = ["A"]
                                 | otherwise = (filter (inBounds . snd) $ catMaybes [moveX,moveY]) >>= (uncurry (zipWith (:)) . (repeat >< ans . (,(x1,y1))))
              where inBounds (x,y) = y >= 0 && x >= 0 && y < length pad && x < length (pad !! y) && pad !! y !! x /= ' '
                    moveX = if x0 == x1 then Nothing else Just (if x0 < x1 then '>' else '<', (x0 + signum (x1-x0),y0))
                    moveY = if y0 == y1 then Nothing else Just (if y0 < y1 then 'v' else '^', (x0, y0 + signum (y1-y0)))

typeSeq padSeq = foldr (liftM2 (++)) [""] . map padSeq . consecPairs

numPadSeq = sequences numPad
typeNum = typeSeq numPadSeq . map findNumKey . ('A':)

dirPadSeq = sequences dirPad
typeDir = typeSeq dirPadSeq . map findDirKey . ('A':)

openDoor = minimum . map length . (>>=typeDir) . (>>=typeDir) . typeNum

solve1 = sum . map (uncurry (*) . split (readInt . init) openDoor)


ans2 :: ((Int,Int),(Int,Int),Int) -> Int
ans2 = memo seed
    where seed (from,to,1) = minimum $ map length $ dirPadSeq (from,to)
          seed (from,to,n) = minimum $ map (sum . map (\(f,t) -> ans2 (f,t,n-1)) . consecPairs . map findDirKey . ('A':)) $ dirPadSeq (from,to)

openDoor2 :: String -> Int
openDoor2 = minimum . map (sum . map (\(f,t) -> ans2 (f,t,25)) . consecPairs . map findDirKey . ('A':)) . typeNum

solve2 = sum . map (uncurry (*) . split (readInt . init) openDoor2)
