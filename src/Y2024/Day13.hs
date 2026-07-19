module Y2024.Day13 where
import Day
import Utils
import Data.Maybe
import Data.Ratio

day13 = Day 13 (split solve1 solve2 . readInput)

type Vec a = (a,a)
type IVec = Vec Int
type RVec = Vec Rational

group4 [] = []
group4 xs = take 4 xs : group4 (drop 4 xs)

readInput :: [String] -> [(IVec,IVec,IVec)]
readInput = map (toPair3 . map (toPair . map (readInt . head) . matches "[0-9]+") . take 3) . group4


minCost :: (IVec,IVec,IVec) -> Maybe Int
minCost ((xa,ya),(xb,yb),(x0,y0)) = head $ head costs
    where costs = [[aux (i,j) | j <- [0..]] | i <- [0..]]
          aux (i,j) | (x,y) == (0,0) = Just 0
                    | x < 0 || y < 0 = Nothing
                    | otherwise = if isNothing a then b else if isNothing b then a else Just (min (fromJust a) (fromJust b))
                    where x = x0 - i * xa - j * xb
                          y = y0 - i * ya - j * yb
                          a = fmap (+3) $ costs !! (i+1) !! j
                          b = fmap (+1) $ costs !! i !! (j+1)

solve1 = sum . map (fromMaybe 0 . minCost)


colinear :: (Eq a, Num a) => Vec a -> Vec a -> Bool
colinear (a,b) (c,d) = a * d - b * c == 0

mult :: (Num a) => (Vec a, Vec a) -> Vec a -> Vec a
mult ((a,b),(c,d)) (x,y) = (a * x + c * y, b * x + d * y)

inverse :: (IVec, IVec) -> (RVec, RVec)
inverse ((a,b), (c,d)) = ((fromIntegral d / det, -fromIntegral b / det), (-fromIntegral c / det,fromIntegral a / det))
    where det = fromIntegral (a * d - b * c)

toMaybeInt :: Rational -> Maybe Int
toMaybeInt x | denominator x == 1 = Just $ fromIntegral $ numerator x
             | otherwise = Nothing

emcd' :: Int -> Int -> (Int, Int, Int)
emcd' a 0 = (a, 1, 0)
emcd' a b = let (g, t, s) = emcd' b r in (g, s, t - (q * s))
    where (q, r) = divMod a b

solveClaw :: (IVec, IVec, IVec) -> Maybe Int
solveClaw (a, b, goal@(c,_)) | not $ colinear a b = toMaybeInt i >>= (\w -> fmap ((3*w)+) $ toMaybeInt j)
                             | c `rem` g /= 0     = Nothing
                             | otherwise          = Just $ 3 * (ag - k * (fst b `div` g)) + (bg + k * (fst a `div` g)) --undefined
                    where (i, j) = mult (inverse (a, b)) (square fromIntegral $ goal)
                          (g, a0, b0) = emcd' (max (fst a) (fst b)) (min (fst a) (fst b))
                          ag = a0 * c `div` g
                          bg = b0 * c `div` g
                          k = ag `div` (fst b `div` g)

solve2 = sum . map (fromMaybe 0 . solveClaw) . map (\(a,b,goal) -> (a,b,square (+10000000000000) goal))
