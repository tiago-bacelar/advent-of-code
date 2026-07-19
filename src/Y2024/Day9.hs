module Y2024.Day9 where
import Day
import Utils
import Data.Maybe
import Data.List

day9 = Day 9 (split solve1 solve2) where

splitList :: [a] -> ([a],[a])
splitList [] = ([],[])
splitList [x] = ([x],[])
splitList (x:y:xs) = ((x:) >< (y:)) $ splitList xs

readInput = zip [0..] . uncurry zip . (id >< (++[0])) . splitList . map (readInt . singleton) . head


disk :: [(Int,(Int,Int))] -> [Maybe Int]
disk [] = []
disk ((i,(x,y)):xs) = replicate x (Just i) ++ replicate y Nothing ++ disk xs

compress :: [Maybe Int] -> [Int]
compress xs = take l $ combine xs (reverse xs)
    where l = count isJust xs
          combine ys (Nothing:zs) = combine ys zs
          combine (Nothing:ys) ((Just z):zs) = z : combine ys zs
          combine ((Just y):ys) zs = y : combine ys zs

solve1 = sum . indexMap (*) . compress . disk . readInput


compress2 :: [(Int,(Int,Int))] -> [(Int,(Int,Int))]
compress2 xs = foldr step xs [0..l-1]
    where l = length xs
          filesizes = map (fst . snd) xs
          step i ys | isNothing fitAt = ys
                    | fromJust fitAt >= (fromJust $ findIndex ((==i) . fst) ys) = ys
                    | otherwise = insertIn (fromJust fitAt) size $ removeIn (fromJust $ findIndex ((==i) . fst) ys) ys
                where size = filesizes !! i
                      fitAt = findIndex ((>= size) . snd . snd) ys
                      insertIn 0 f ((j, (f1,b1)):zs) = (j, (f1,0)) : (i,(f,b1-f)) : zs
                      insertIn n f (z:zs) = z : insertIn (n-1) f zs
                      removeIn 1 ((j, (f1,b1)):(_, (f,b)):zs) = (j,(f1,b1+f+b)) : zs
                      removeIn n (z:zs) = z : removeIn (n-1) zs

solve2 = sum . indexMap (\i -> maybe 0 (*i)) . disk . compress2 . readInput
