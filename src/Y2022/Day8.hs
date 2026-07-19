module Y2022.Day8 where
import Utils

import Data.Char
import Data.List

-----------------------------Solution 8----------------------------

solve8 :: [String] -> String
solve8 = show . maximum . map maximum . calculate . map (map digitToInt)


calculate :: [[Int]] -> [[Int]]
calculate m = r `comb` l `comb` d `comb` u
    where calc   = map calculateRight
          transp = transpose m
          comb   = matrixZip (*)
          r = calc m
          l = map reverse $ calc $ map reverse m
          d = transpose $ calc transp
          u = transpose $ map reverse $ calc $ map reverse transp

calculateRight :: [Int] -> [Int]
calculateRight [x]    = [0]
calculateRight (x:xs) = (length $ takeWhileInc (<x) xs) : calculateRight xs

-----

type Tree = (Int, Bool)

chooseVisible :: [[Tree]] -> [[Tree]]
chooseVisible = visible . map reverse . visible . transpose . visible . map reverse . visible
    where visible = map visibleLeft

visibleLeft :: [Tree] -> [Tree]
visibleLeft = visibleAux (-1)

visibleAux :: Int -> [Tree] -> [Tree]
visibleAux i [] = []
visibleAux i ((a, b) : xs) | a > i     = (a, True) : visibleAux a xs
                           | otherwise = (a, b) : visibleAux i xs
