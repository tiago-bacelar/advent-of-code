module Y2024.Day14 where
import Day
import Utils
import Data.List
import Control.Concurrent
import Data.Set as Set (fromList, member)

day14 = Day 14 (split solve1 solve2 . readInput)

width = 101
height = 103
readInput = map (toPair4 . map (readInt . head) . matches "-?[0-9]+")


simulateRobot :: Int -> (Int,Int,Int,Int) -> (Int,Int)
simulateRobot t (x,y,vx,vy) = ((x + vx * t) `mod` width, (y + vy * t) `mod` height)

quadrant :: (Int,Int) -> Int
quadrant (x,y) | x == mx || y == my = 0
               | x > mx && y > my = 1
               | x < mx && y > my = 2
               | x < mx && y < my = 3
               | x > mx && y < my = 4
    where mx = width `div` 2
          my = height `div` 2

solve1 = product . map length . group . sort . filter (/= 0) . map (quadrant . simulateRobot 100)


clear :: IO ()
clear = putStr "\ESC[2J"

printRobots :: [(Int,Int,Int,Int)] -> Int -> IO ()
printRobots robots t = do
    let newRobots = map (simulateRobot t) robots
    let s = fromList newRobots

    putStrLn $ "Iteration: " ++ show t
    mapM_ (\y -> putStrLn [if member (x,y) s then '#' else ' ' | x <- [0..width-1]]) [0..height-1]
    return ()
         


solve2 :: [(Int,Int,Int,Int)] -> IO ()
solve2 robots = (>> return ()) $ sequence $ (>>= (:[threadDelay 250000, clear])) $ map (printRobots robots) [6000..]
