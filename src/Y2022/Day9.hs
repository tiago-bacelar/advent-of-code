module Y2022.Day9 where
import Data.List

-----------------------------Solution 9----------------------------

data Move = U | D | L | R
type Pos = (Int,Int)

solve9 :: [String] -> String
solve9 = show . length . group . sort . applyMoves . getMoves

getMoves :: [String] -> [Move]
getMoves []     = []
getMoves (x:xs) = case x of
                    'U':_ -> replicate n U ++ rec
                    'D':_ -> replicate n D ++ rec
                    'L':_ -> replicate n L ++ rec
                    'R':_ -> replicate n R ++ rec
    where rec = getMoves xs
          n = read $ drop 2 x


applyMoves :: [Move] -> [Pos]
applyMoves = applyAux (replicate 10 (0,0))


applyAux :: [Pos] -> [Move] -> [Pos]
applyAux _ [] = []
applyAux rope (m:ms) = (head newRope) : applyAux newRope ms
    where newRope = moveRope m rope

moveRope :: Move -> [Pos] -> [Pos]
moveRope m [h]   = [moveAux m h]
moveRope m (a:r) = (moveTail (head newRope) a) : newRope
    where newRope = moveRope m r


moveAux :: Move -> Pos -> Pos
moveAux U (x,y) = (x,y+1)
moveAux D (x,y) = (x,y-1)
moveAux R (x,y) = (x+1,y)
moveAux L (x,y) = (x-1,y)

moveTail :: Pos -> Pos -> Pos
moveTail (hx,hy) (tx,ty) | hx /= tx && abs (hy - ty) > 1 = (tx + dx, ty + dy)
                         | abs (hx - tx) > 1 && hy /= ty = (tx + dx, ty + dy)
                         | abs (hx - tx) > 1    = (tx + dx, ty)
                         | abs (hy - ty) > 1    = (tx, ty + dy)
                         | otherwise = (tx, ty)
    where dx = signum (hx - tx)
          dy = signum (hy - ty)
