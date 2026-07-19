{-# LANGUAGE TupleSections #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE FlexibleInstances #-}

module Y2024.Day17 where

import Day
import Utils
import Data.Bits
import Data.List
import Data.Maybe
import Data.Bits
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Vector (Vector, (!), (!?))
import qualified Data.Vector as Vector
import Data.Traversable
import Control.Applicative

day17 = Day 17 (split solve1 solve2 . readInput)

type State = (Int,Int,Int,Int,[Int]) -- ip, a, b, c, output (reversed)
type Ins = (Int,Int)

readInput :: [String] -> (State, Vector Int)
readInput xs = (initState, program)
    where initState = let [a,b,c] = map (readInt . (!! 1) . splitStr ": ") (take 3 xs) in (0,a,b,c,[])
          program   = Vector.fromList . map readInt $ splitStr "," $ (!! 1) $ splitStr ": " $ xs !! 4


combo :: Int -> State -> Int
combo 4 (i,a,b,c,_) = a
combo 5 (i,a,b,c,_) = b
combo 6 (i,a,b,c,_) = c
combo 7 _ = undefined
combo n _ = n

executeIns :: Ins -> State -> State
executeIns (0, o) s@(i,a,b,c,out) = (i+2, a `shiftR` combo o s, b, c, out)
executeIns (1, o) s@(i,a,b,c,out) = (i+2, a, b `xor` o, c, out)
executeIns (2, o) s@(i,a,b,c,out) = (i+2, a, combo o s `mod` 8, c, out)
executeIns (3, o) s@(i,a,b,c,out) = if a == 0 then (i+2,a,b,c,out) else (o,a,b,c,out)
executeIns (4, o) s@(i,a,b,c,out) = (i+2, a, b `xor` c, c, out)
executeIns (5, o) s@(i,a,b,c,out) = (i+2, a, b, c, (combo o s `mod` 8) : out)
executeIns (6, o) s@(i,a,b,c,out) = (i+2, a, a `shiftR` combo o s, c, out)
executeIns (7, o) s@(i,a,b,c,out) = (i+2, a, b, a `shiftR` combo o s, out)

execute :: Vector Int -> State -> State
execute prog = last . iterateFinite (\s@(i,_,_,_,_) -> if i >= length prog - 1 then Nothing else Just (executeIns ((prog ! i, prog ! (i+1))) s))

solve1 = reverse . ffthOf5 . uncurry execute . swap


--TODO: solve the halting problem (should be ez)
test :: Vector Int -> Int -> Bool
test prog = \a -> ffthOf5 (execute prog (0,a,0,0,[])) == output
    where output = reverse $ Vector.toList prog

--brute force approach (searched up to 862000000, gave up)
solve2BF (_, program) = do
    let batchSize = 1000000
    let Just (fails, success) = fmap (map head . groupsOf batchSize . drop (batchSize-1) >< id) $ unsnoc $ map fst $ takeWhileInc (not . snd) $ split id (test program) <$> [1..]

    mapM_ (\i -> putStrLn ("Progress: " ++ show i)) fails
    putStrLn $ "Match found: " ++ show success
    return success


data Bit = Zero | One | Unknown deriving (Eq, Show)
data RepLast a = [a] :| a deriving (Show)
type VarInt = RepLast Bit --little endian
type MState = (Int, VarInt, VarInt, VarInt, [Int])

instance Functor RepLast where
    fmap f (xs :| xl) = fmap f xs :| f xl

instance Foldable RepLast where
    foldMap = foldMapDefault 

instance Traversable RepLast where
    traverse f ((x:xs) :| xl) = liftA2 (lmap . (:)) (f x) (traverse f (xs :| xl))
    traverse f ([] :| xl) = ([] :|) <$> f xl

instance Eq (RepLast Bit) where
    x == y = let (bs :| bl) = zipWithRepLast (==) x y in and bs && bl

instance Bits (RepLast Bit) where
    (.&.) = zipWithRepLast aux
        where aux Zero _  = Zero
              aux _ Zero  = Zero
              aux One One = One
              aux _ _     = Unknown
    (.|.) = zipWithRepLast aux
        where aux One _     = One
              aux _ One     = One
              aux Zero Zero = Zero
              aux _ _       = Unknown
    xor   = zipWithRepLast aux
        where aux Unknown _ = Unknown
              aux _ Unknown = Unknown
              aux x y       = if x == y then Zero else One
    complement (xs :| xl) = map aux xs :| aux xl
        where aux Zero    = One
              aux One     = Zero
              aux Unknown = Unknown
    shift (xs :| xl) n | n > 0     = (replicate n Unknown ++ xs) :| xl
                       | n < 0     = drop (-n) xs :| xl
                       | otherwise = xs :| xl

lmap :: ([a] -> [a]) -> RepLast a -> RepLast a
lmap f (xs :| xl) = f xs :| xl

zipWithRepLast :: (a -> b -> c) -> RepLast a -> RepLast b -> RepLast c
zipWithRepLast f ((x:xs) :| xl) ((y:ys) :| yl) = lmap (f x y :) $ zipWithRepLast f (xs :| xl) (ys :| yl)
zipWithRepLast f ((x:xs) :| xl) ([] :| yl) = lmap (f x yl :) $ zipWithRepLast f (xs :| xl) ([] :| yl)
zipWithRepLast f ([] :| xl) ((y:ys) :| yl) = lmap (f xl y :) $ zipWithRepLast f ([] :| xl) (ys :| yl)
zipWithRepLast f ([] :| xl) ([] :| yl) = [] :| f xl yl

unzipRepLast :: RepLast (a,b) -> (RepLast a, RepLast b)
unzipRepLast (((a,b):xs) :| xl) = (lmap (a:) >< lmap (b:)) $ unzipRepLast (xs :| xl)
unzipRepLast ([] :| (a,b)) = ([] :| a, [] :| b)

--it would be cool to have actually infinite search spaces, but for this problem
--at least it would be too much work dealing with infinite lists and the like
--I am now realising that makes the use of RepLast instead of just normal lists kinda pointless...
--oh well, I just finished the problem, I'm not gonna change the whole code now
unknownInt :: VarInt
unknownInt = replicate 64 Unknown :| Zero

toVarInt :: Int -> VarInt
toVarInt 0 = [] :| Zero
toVarInt n | even n    = lmap (Zero:) $ toVarInt (n `shiftR` 1)
           | otherwise = lmap (One:)  $ toVarInt (n `shiftR` 1)

--n is the number of bits of the results, so only values < 2^n are returned
allIntsUpTo :: Maybe Int -> VarInt -> [Int]
allIntsUpTo (Just 0) _        = [0]
allIntsUpTo n ([] :| Zero)    = [0]
allIntsUpTo n ([] :| Unknown) = maybe [0..] (\n' -> [0..2^n']) n
allIntsUpTo n ((Zero    : xs) :| xl) = (`shiftL` 1) <$> allIntsUpTo (pred <$> n) (xs :| xl)
allIntsUpTo n ((One     : xs) :| xl) = ((.|. 1) . (`shiftL` 1)) <$> allIntsUpTo (pred <$> n) (xs :| xl)
allIntsUpTo n ((Unknown : xs) :| xl) = allIntsUpTo (pred <$> n) (xs :| xl) >>= (\x -> let y = x `shiftL` 1 in [y,y .|. 1])

assert :: (Alternative f) => Bool -> f a -> f a
assert True  = id
assert False = const empty

tryUnify :: VarInt -> VarInt -> Maybe VarInt
tryUnify x y = sequence $ zipWithRepLast unifyBit x y
    where unifyBit Unknown a = Just a
          unifyBit a Unknown = Just a
          unifyBit a b = if a == b then Just a else Nothing

canUnify :: VarInt -> VarInt -> Bool
canUnify x y = isJust $ tryUnify x y

unify :: (Alternative f) => VarInt -> VarInt -> (VarInt -> f a) -> f a
unify x y f = maybe empty f $ tryUnify x y

--returns all possible pairs (operand1,operand2)
--this is wrong in the case that operand1's last is unknown, but the only way to fix it is returning an infinite list...
undoXOR :: VarInt -> VarInt -> [(VarInt,VarInt)]
undoXOR result operand1 = fmap unzipRepLast $ sequence $ zipWithRepLast aux result operand1
    where aux Unknown o    = [(o, Unknown)]
          aux Zero Unknown = [(Zero,Zero),(One,One)]
          aux One Unknown  = [(Zero,One),(One,Zero)]
          aux r o          = if r == o then [(o,Zero)] else [(o,One)]

eraseZero :: VarInt -> [VarInt]
eraseZero x = if canUnify x (toVarInt 0) then aux x else [x]
    where aux ((Zero:xs)     :| xl) = lmap (Zero:) <$> aux (xs :| xl)
          aux ((Unknown:xs)  :| xl) = ((One:xs) :| xl) : (lmap (Zero:) <$> aux (xs :| xl))
          aux ([] :| Zero)    = []
          aux ([] :| Unknown) = undefined --results in an infinite list

backtrackIns :: Ins -> MState -> [MState]
backtrackIns (0,4) (i,a,b,c,out) = undefined --TODO
backtrackIns (0,5) (i,a,b,c,out) = [(i-2,a `shiftL` b',toVarInt b',c,out) | b' <- allIntsUpTo (Just 6) b]
backtrackIns (0,6) (i,a,b,c,out) = [(i-2,a `shiftL` c',b,toVarInt c',out) | c' <- allIntsUpTo (Just 6) c]
backtrackIns (0,7) (i,a,b,c,out) = []
backtrackIns (0,o) (i,a,b,c,out) = [(i-2,a `shiftL` o,b,c,out)]
backtrackIns (1,o) (i,a,b,c,out) = [(i-2,a,b `xor` toVarInt o,c,out)]
backtrackIns (2,4) (i,a,b,c,out) = unify b (a .&. toVarInt 7) $ \a' -> [(i-2,a .&. (complement $ toVarInt 7) .|. a',unknownInt,c,out)]
backtrackIns (2,5) (i,a,b,c,out) = [(i-2,a,unknownInt .&. (complement $ toVarInt 7) .|. b,c,out)]
backtrackIns (2,6) (i,a,b,c,out) = unify c (a .&. toVarInt 7) $ \c' -> [(i-2,a,unknownInt,c .&. (complement $ toVarInt 7) .|. c',out)]
backtrackIns (2,7) (i,a,b,c,out) = []
backtrackIns (2,o) (i,a,b,c,out) = unify b (toVarInt o) $ const [(i-2,a,unknownInt,c,out)]
backtrackIns (3,o) (i,a,b,c,out) = unify a (toVarInt 0) $ const [(i-2,toVarInt 0,b,c,out)] --successful jumps are handled by backtrackProg
backtrackIns (4,o) (i,a,b,c,out) = [(i-2,a,b',c',out) | (c',b') <- undoXOR b c]
backtrackIns (5,o) (i,a,b,c,[])  = []
backtrackIns (5,4) (i,a,b,c,h:t) = unify (toVarInt h) (a .&. toVarInt 7) $ \a' -> [(i-2,a .&. (complement $ toVarInt 7) .|. a',b,c,t)]
backtrackIns (5,5) (i,a,b,c,h:t) = unify (toVarInt h) (b .&. toVarInt 7) $ \b' -> [(i-2,a,b .&. (complement $ toVarInt 7) .|. b',c,t)]
backtrackIns (5,6) (i,a,b,c,h:t) = unify (toVarInt h) (c .&. toVarInt 7) $ \c' -> [(i-2,a,b,c .&. (complement $ toVarInt 7) .|. c',t)]
backtrackIns (5,7) (i,a,b,c,h:t) = []
backtrackIns (5,o) (i,a,b,c,h:t) = assert (o == h) [(i-2,a,b,c,t)]
backtrackIns (6,4) (i,a,b,c,out) = concat [unify b (toVarInt $ a' `shiftR` a') $ const [(i-2,toVarInt a',unknownInt,c,out)] | a' <- allIntsUpTo (Just 6) a]
backtrackIns (6,5) (i,a,b,c,out) = undefined --TODO
backtrackIns (6,6) (i,a,b,c,out) = concat [unify (b `shiftL` c') a $ \a' -> [(i-2,a',unknownInt,toVarInt c',out)] | c' <- allIntsUpTo (Just 6) c]
backtrackIns (6,7) (i,a,b,c,out) = []
backtrackIns (6,o) (i,a,b,c,out) = unify (b `shiftL` o) a $ \a' -> [(i-2,a',unknownInt,c,out)]
backtrackIns (7,4) (i,a,b,c,out) = concat [unify c (toVarInt $ a' `shiftR` a') $ const [(i-2,toVarInt a',b,unknownInt,out)] | a' <- allIntsUpTo (Just 6) a]
backtrackIns (7,5) (i,a,b,c,out) = concat [unify (c `shiftL` b') a $ \a' -> [(i-2,a',toVarInt b',unknownInt,out)] | b' <- allIntsUpTo (Just 6) b]
backtrackIns (7,6) (i,a,b,c,out) = undefined --TODO
backtrackIns (7,7) (i,a,b,c,out) = []
backtrackIns (7,o) (i,a,b,c,out) = unify (c `shiftL` o) a $ \a' -> [(i-2,a',b,unknownInt,out)]

backtrackProg :: Vector Int -> MState -> [MState]
backtrackProg prog = aux
    where --potential jumps are always the same so they can be precomputed
          jumpTable = foldr (\(i,(op,o)) -> if op==3 then updateAt (i:) o else id) (repeat []) $ zip [0..] $ consecPairs $ Vector.toList prog
          aux s@(i,a,b,c,out) = jumps ++ backStep
            where jumps = [(i',a',b,c,out) | a' <- eraseZero a, i' <- jumpTable !! i]
                  backStep = if i < 2 then [] else backtrackIns (prog ! (i-2), prog ! (i-1)) s

--returns all possible initial states of the program that generate the given output (reversed)
backtrack :: Vector Int -> [Int] -> [MState]
backtrack prog output = fst $ last $ iterateFinite (uncurry step) ([],finalStates)
    where finalStates = [(i,unknownInt,unknownInt,unknownInt,output) | i <- map ((Vector.length prog)+) [-1,0]]
          validInitialState (0,a,b,c,[]) = canUnify b (toVarInt 0) && canUnify c (toVarInt 0)
          validInitialState _ = False
          aux = backtrackProg prog
          step initialStates [] = Nothing
          step initialStates ongoingStates = Just $ ((initialStates++) >< id) $ partition validInitialState $ ongoingStates >>= aux

--search all possible paths of the program, pruning them off when
--possible, and return the one with the smallest initial value
solve2 = minimum . map (head . allIntsUpTo Nothing . sndOf5) . uncurry backtrack . split id (reverse . Vector.toList) . snd