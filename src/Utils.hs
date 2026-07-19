{-# LANGUAGE TupleSections #-}

module Utils where

import Data.List
import Data.Maybe
import GHC.Data.Maybe
import qualified Data.Set as S
import qualified Data.Map as M
import qualified Data.PSQueue as PQ
import Control.Applicative
import Control.Monad
import Text.Regex.TDFA ((=~))
import Text.Regex.TDFA.Text ()

-----------------------------Lists--------------------------------

toPair :: [a] -> (a,a)
toPair [x,y] = (x,y)

toList2 :: (a,a) -> [a]
toList2 (x,y) = [x,y]


toPair3 :: [a] -> (a,a,a)
toPair3 [x,y,z] = (x,y,z)

toList3 :: (a,a,a) -> [a]
toList3 (x,y,z) = [x,y,z]

fstOf3 (x,_,_) = x
sndOf3 (_,x,_) = x
thdOf3 (_,_,x) = x


toPair4 :: [a] -> (a,a,a,a)
toPair4 [x,y,z,w] = (x,y,z,w)

toList4 :: (a,a,a,a) -> [a]
toList4 (x,y,z,w) = [x,y,z,w]

fstOf4  (x,_,_,_) = x
sndOf4  (_,x,_,_) = x
thdOf4  (_,_,x,_) = x
frthOf4 (_,_,_,x) = x


toPair5 :: [a] -> (a,a,a,a,a)
toPair5 [x,y,z,w,v] = (x,y,z,w,v)

toList5 :: (a,a,a,a,a) -> [a]
toList5 (x,y,z,w,v) = [x,y,z,w,v]

fstOf5  (x,_,_,_,_) = x
sndOf5  (_,x,_,_,_) = x
thdOf5  (_,_,x,_,_) = x
frthOf5 (_,_,_,x,_) = x
ffthOf5 (_,_,_,_,x) = x


consecPairs :: [a] -> [(a,a)]
consecPairs [] = []
consecPairs (x:xs) = zip (x:xs) xs

consecPairsLoop :: [a] -> [(a,a)]
consecPairsLoop [] = []
consecPairsLoop [x] = []
consecPairsLoop (x:xs) = zip (x:xs) (xs ++ [x])

distinctPairs :: [a] -> [(a,a)]
distinctPairs [] = []
distinctPairs (x:xs) = map (x,) xs ++ distinctPairs xs 

groupsOf :: Int -> [a] -> [[a]]
groupsOf n [] = []
groupsOf n xs = take n xs : groupsOf n (drop n xs)

count :: (a -> Bool) -> [a] -> Int
count f = sum . (map (fromEnum . f))

middle :: [a] -> a
middle l = l !! (length l `div` 2)

halfSplit :: [a] -> ([a],[a])
halfSplit x = (take l x, drop l x)
    where l = length x `div` 2

iterateFinite :: (a -> Maybe a) -> a -> [a]
iterateFinite f x = x : maybe [] (iterateFinite f) (f x)

updateAt :: (a -> a) -> Int -> [a] -> [a]
updateAt f 0 (x:xs) = (f x) : xs
updateAt f n (x:xs) = x : updateAt f (n-1) xs

setAt :: a -> Int -> [a] -> [a]
setAt x = updateAt (const x)

deleteAt :: Int -> [a] -> [a]
deleteAt _ [] = []
deleteAt 0 (x:xs) = xs
deleteAt n (x:xs) = x : deleteAt (n-1) xs

--preserves order of elements
removeDups :: Ord a => [a] -> [a]
removeDups = removeDups' S.empty
    where removeDups' _ [] = []
          removeDups' a (b:c) | S.member b a = removeDups' a c
                              | otherwise    = b : removeDups' (S.insert b a) c

--TODO: optimize the hell out of this
splitStr :: String -> String -> [String]
splitStr sep [] = [""]
splitStr sep str@(h:t) | sep == take l str = maybeInsertEmptyStr $ splitStr sep (drop l str)
                       | otherwise         = appendHead h (splitStr sep t)
    where l = length sep
          appendHead x (y:ys) = (x:y):ys
          maybeInsertEmptyStr ("":xs) = "":xs
          maybeInsertEmptyStr xs      = "":xs

splitWhen :: (a -> Bool) -> [a] -> [[a]]
splitWhen _ [] = [[]]
splitWhen f (x:xs) | f x       = [] : (appendHead x $ splitWhen f xs)
                   | otherwise = appendHead x (splitWhen f xs)
                    where appendHead y (z:zs) = (y:z):zs

takeWhileInc :: (a -> Bool) -> [a] -> [a]
takeWhileInc f []     = []
takeWhileInc f (x:xs) | f x       = x : takeWhileInc f xs
                      | otherwise = [x]

indexMap :: (Int -> a -> b) -> [a] -> [b]
indexMap f = zipWith f [0..]


setFlatMap :: (Ord b) => (a -> S.Set b) -> S.Set a -> S.Set b
setFlatMap f = S.foldr (S.union . f) S.empty


-----------------------------Matrix-------------------------------

(!!!) :: [[a]] -> (Int,Int) -> a
mat !!! (x,y) = mat !! y !! x

--for square matrices
diagonal :: [[a]] -> [a]
diagonal = indexMap (flip (!!))

--in the reverse direction
diagonals :: [[a]] -> [[a]]
diagonals = map concat . transpose . indexMap (\i -> (replicate i [] ++) . map singleton)

--90 degrees counter-clockwise
rotate :: [[a]] -> [[a]]
rotate = transpose . map reverse

matrixZip :: (a -> b -> c) -> [[a]] -> [[b]] -> [[c]]
matrixZip f = zipWith (zipWith f)

-- the pairs are in (x,y) format
matrixIndexMap :: ((Int,Int) -> a -> b) -> [[a]] -> [[b]]
matrixIndexMap f = matrixZip f [map (,y) [0..] | y <- [0..]]

matrixFindIndex :: (a -> Bool) -> [[a]] -> Maybe (Int,Int)
matrixFindIndex f = (>>= id) . find isJust . indexMap (\y -> fmap (,y) . findIndex f)

--TODO: vector grid?



-----------------------------Geometry-------------------------------

adjacent (x,y) = [(x-1,y),(x+1,y),(x,y-1),(x,y+1)]

adjacentInBounds (width,height) = filter inBounds . adjacent
    where inBounds (x,y) = x >= 0 && x < width && y >= 0 && y < height


adjacentDiag (x,y) = [(x+a,y+b) | a <- [-1,0,1], b <- [-1,0,1], a /= 0 || b /= 0]

adjacentDiagInBounds (width,height) = filter inBounds . adjacentDiag
    where inBounds (x,y) = x >= 0 && x < width && y >= 0 && y < height

-----------------------------Regex-------------------------------

--TODO: optimize regex processing by reading the regex first

--         regex     val       input     output
replace :: String -> String -> String -> String
replace regex val input = case match of
                            "" -> input
                            _ -> before ++ val ++ (replace regex val after)
    where (before, match, after) = input =~ regex :: (String,String,String)

--       regex     input     matches[groups[]]
matches :: String -> String -> [[String]]
matches regex input = case match of
                      "" -> []
                      _ -> (match : subgroups) : matches regex after
    where (before, match, after, subgroups) = input =~ regex :: (String,String,String,[String])


-----------------------------Funcs-------------------------------

ap :: (a -> b, a) -> b
ap (f, x) = f x

dup :: a -> (a, a)
dup x = (x, x)

swap :: (a, b) -> (b, a)
swap (x, y) = (y, x)

split :: (a -> b) -> (a -> c) -> a -> (b, c)
split f g x = (f x, g x)

split3 :: (a -> b) -> (a -> c) -> (a -> d) -> a -> (b, c, d)
split3 f g h x = (f x, g x, h x)

split4 :: (a -> b) -> (a -> c) -> (a -> d) -> (a -> e) -> a -> (b, c, d, e)
split4 f g h i x = (f x, g x, h x, i x)

infixl 8 ><
(><) :: (a -> c) -> (b -> d) -> (a, b) -> (c, d)
(><) f g (x, y) = (f x, g y)

square :: (a -> b) -> ((a, a) -> (b, b))
square f = f >< f


listSplit :: [a -> b] -> a -> [b]
listSplit fs x = map (\f -> f x) fs


-----------------------------Frequency Map-------------------------------

newtype FreqMap a = FreqMap { asMap :: M.Map a Int }
{-
instance Functor FreqMap where
    fmap f = toFreqMapWeighted . (map (f >< id)) . M.toList . asMap

instance Applicative FreqMap where
    pure  = return
    (<*>) = Monad.ap

instance Monad FreqMap where
    return = FreqMap . flip M.singleton 1
    fm >>= f = freqMapBind f fm
-}

toFreqMap :: (Traversable t, Ord a) => t a -> FreqMap a
toFreqMap = FreqMap . foldr (\k -> M.insertWith (+) k 1) M.empty

toFreqMapWeighted :: (Traversable t, Ord a) => t (a, Int) -> FreqMap a
toFreqMapWeighted = FreqMap . foldr (uncurry $ M.insertWith (+)) M.empty

sumFreqs :: (Ord a) => FreqMap a -> FreqMap a -> FreqMap a
sumFreqs = curry $ toFreqMapWeighted . uncurry (++) . square (M.toList . asMap)

freqMapBind :: (Ord b) => (a -> FreqMap b) -> FreqMap a -> FreqMap b
freqMapBind f = foldr sumFreqs (FreqMap M.empty) . map (FreqMap . uncurry M.map . swap . (asMap . f >< (*))) . M.toList . asMap

-----------------------------Algorithms-------------------------------

binary_search :: (Integral a, Ord b) => (a -> b) -> a -> a -> b -> Maybe a
binary_search f l r x | l > r = Nothing
                      | otherwise = case compare (f m) x of
                                    EQ -> Just m
                                    LT -> binary_search f (m+1) r x
                                    GT -> binary_search f l (m-1) x
    where m = (l + r) `div` 2

---returns the first a in the range [l,r] that satisfies p, assuming monotonicity
---if no such a exists, returns Nothing
lower_bound :: (Integral a) => (a -> Bool) -> a -> a -> Maybe a
lower_bound p l r | l > r     = Nothing
                  | p m       = firstJust (lower_bound p l (m-1)) (Just m)
                  | otherwise = lower_bound p (m+1) r
    where m = (l + r) `div` 2

---returns the last a in the range [l,r] that satisfies p, assuming reverse monotonicity
---if no such a exists, returns Nothing
upper_bound :: (Integral a) => (a -> Bool) -> a -> a -> Maybe a
upper_bound p l r | l > r     = Nothing
                  | p m       = firstJust (upper_bound p (m+1) r) (Just m)
                  | otherwise = upper_bound p l (m-1)
    where m = (l + r) `div` 2

---receives a set of already visited nodes, which it skips.
---returns a lazy ordered list of searched nodes and the set of total visited nodes, updated with the newly found nodes
dfs_visited :: (Ord a) => (a -> [a]) -> S.Set a -> a -> ([a], S.Set a)
dfs_visited f visited x = ((x:) >< id) $ rec (S.insert x visited) (f x)
    where rec vis []     = ([], vis)
          rec vis (n:ns) | S.member n vis = rec vis ns
                         | otherwise        = (ans ++ ans', vis'')
                where (ans,vis') = dfs_visited f vis n
                      (ans', vis'') = rec vis' ns


dfs :: (Ord a) => (a -> [a]) -> a -> [a]
dfs f = fst . dfs_visited f S.empty


weighted_bfs :: (Ord a, Ord b, Num b) => (a -> [(a, b)]) -> a -> [(a, b)]
weighted_bfs f z = explore (PQ.singleton z 0) S.empty
    where explore pq vis | PQ.null pq = []
                         | otherwise  = (x, d) : explore (foldr (uncurry (PQ.insertWith min)) (PQ.deleteMin pq) next) vis'
                         where (x PQ.:-> d) = fromJust $ PQ.findMin pq
                               vis' = S.insert x vis
                               next = [(y, d+d') | (y,d') <- f x, S.notMember y vis']

bfs :: (Ord a) => (a -> [a]) -> a -> [a]
bfs f = map fst . weighted_bfs (map (,1) . f)


-----------------------------Memo-------------------------------

-- Turns out, there was a package for this already: MemoTrie
-- It does memo pretty much like this, so I don't feel bad copying after understanding the fundamentals
-- I didn't want do delete this after spending half an hour on it, tho

 {-
memoString :: (String -> a) -> String -> a
memoString f =
    where 

data Trie a = Trie a (M.Map Char (Trie a))

stringTrie :: Trie String
stringTrie = gen ""
    where gen revPrefix = Trie (reverse revPrefix) (M.map (\c -> c:revPrefix) charMap)

fetchTrie :: Trie a -> String -> a
fetchTrie (Trie x branches) "" = x
fetchTrie (Trie x branches) (c:cs) = fetchTrie (M.lookup c branches) cs

--this could probably be optimized specifically for Char
charMap :: M.Map Char Char
charMap = 


intMap :: M.Map Int Int
intMap
-}

-----------------------------Parsing-------------------------------


tryParse :: (Read a) => String -> Maybe (a, String)
tryParse s = case reads s of
    [] -> Nothing
    [(x,s2)] -> Just (x,s2)

parse :: (Read a) => String -> (a, String)
parse = fromJust . tryParse
{-
tryParseWord :: String -> Maybe (String, String)
tryParseWord s = maybe (trimmed, "") (split (`take` trimmed) (`drop` trimmed)) $ findIndex (`elem` whitespaces) trimmed
    where whitespaces = " \t\n"
          start = findIndex (not . (`elem` whitespaces)) s
          trimmed = (`drop` s) $ fromJust start

parseWord :: String -> (String, String)
parseWord = fromJust . tryParseWord


newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Monad Parser where
    (>>=) :: Parser a -> (a -> Parser b) -> Parser b
    (>>=) p f s = case parse p s of
        Nothing -> parse (f ?) s
        Just (x, s2) -> parse (f x) s2
-}

readInt :: String -> Int
readInt = read

--readWord :: String -> String
--readWord = fst . parseWord