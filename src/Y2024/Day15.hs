module Y2024.Day15 where

import Day
import Utils
import Data.List (nub)
import Data.Maybe
import Control.Concurrent
import Data.Set as Set (Set, map, fromList, toList, member, delete, empty, insert)

day15 = Day 15 (split solve1 solve2 . readInput)

type Vec = (Int,Int)
type Warehouse = (Set Vec, Set Vec, Vec) --walls, boxes, robot

buildSet :: Char -> [String] -> Set Vec
buildSet c = foldr (\(pos,c2) -> if c == c2 then insert pos else id) empty . concat . matrixIndexMap (,)

readInput :: [String] -> (Warehouse, String)
readInput = split ((split3 (buildSet '#') (buildSet 'O') (fromJust . matrixFindIndex (=='@'))) . take 50) (concat . drop 51)


dirVec '>' = (1,0)
dirVec '<' = (-1,0)
dirVec '^' = (0,-1)
dirVec 'v' = (0,1)

push :: Vec -> Vec -> Warehouse -> (Set Vec, Bool)
push src@(x,y) dir@(dx,dy) w@(walls, boxes, robot)
    | member dest walls = (boxes, False)
    | member dest boxes = push dest dir w
    | otherwise         = (insert dest boxes, True)
    where dest = (x+dx, y+dy)

botPush :: Vec -> Warehouse -> Warehouse
botPush dir@(dx,dy) w@(walls, boxes, (x,y)) 
    | member dest walls = w
    | member dest boxes = let (boxes', suc) = push dest dir w in if suc then (walls, delete dest boxes', dest) else w
    | otherwise         = (walls, boxes, dest)
    where dest = (x+dx, y+dy)

makeMove w d = botPush (dirVec d) w

solve1 = sum . Prelude.map (\(x,y) -> 100 * y + x) . toList . sndOf3 . uncurry (foldl makeMove)


push2 :: Vec -> Vec -> Warehouse -> Maybe (Set Vec)
push2 src@(x,y) dir@(dx,dy) w@(walls, boxes, robot)
    | any (flip member walls) dests = Nothing
    | otherwise = fmap (insert dest . delete src) $ foldr (\pos -> (>>= (\b -> push2 pos dir (walls, b, robot)))) (Just boxes) chain_boxes
    where dest = (x+dx, y+dy)
          dests = [(x+dx, y+dy), (x+dx+1, y+dy)]
          chain_boxes = filter (/= src) $ nub $ catMaybes $ Prelude.map getBox dests
          getBox (x2,y2) | member (x2,y2) boxes   = Just (x2,y2)
                         | member (x2-1,y2) boxes = Just (x2-1,y2)
                         | otherwise              = Nothing

botPush2 :: Vec -> Warehouse -> Warehouse
botPush2 dir@(dx,dy) w@(walls, boxes, (x,y)) 
    | member dest walls  = w
    | member dest boxes  = maybe w (\b -> (walls, b, dest)) $ push2 dest dir w
    | member ldest boxes = maybe w (\b -> (walls, b, dest)) $ push2 ldest dir w
    | otherwise          = (walls, boxes, dest)
    where dest = (x+dx, y+dy)
          ldest = (x+dx-1, y+dy)

makeMove2 w d = botPush2 (dirVec d) w

largify :: Warehouse -> Warehouse
largify (walls, boxes, robot) = (fromList $ (>>= (\(x,y) -> [(2*x,y),(2*x+1,y)])) $ toList walls, Set.map lxy boxes, lxy robot)
    where lxy (x,y) = (2*x,y)

solve2 = sum . Prelude.map (\(x,y) -> 100 * y + x) . toList . sndOf3 . uncurry (foldl makeMove2) . (largify >< id)


printWarehouse :: Warehouse -> IO ()
printWarehouse (walls, boxes, robot) = do
    let getPos p | member p walls                  = '#'
                 | member p boxes                  = '['
                 | member (fst p - 1, snd p) boxes = ']'
                 | p == robot                      = '@'
                 | otherwise                       = '.'

    putStr "\ESC[2J"
    mapM_ (\y -> putStrLn [getPos (x,y) | x <- [0..98]]) [0..49]
    threadDelay 1000000
    return ()

--solve2 :: [String] -> IO ()
--solve2 = (>> return ()) . sequence . Prelude.map printWarehouse . uncurry (scanl makeMove2) . (largify >< id) . readInput
