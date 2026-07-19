module Y2022.Day10 where
import Utils

--mainB = (readFile inputFile) >>= (sequence . map putStrLn . solveB . lines)

-----------------------------Solution 10---------------------------

solveA = show . sum . select [20, 60, 100, 140, 180, 220] . calculatePower . (1:) . applyInstructions 1 . map parseInstruction
solveB = drawCRT . (1:) . applyInstructions 1 . map parseInstruction

data Instruction = NOP | ADD Int deriving (Show)

parseInstruction :: String -> Instruction
parseInstruction "noop"                  = NOP
parseInstruction ('a':'d':'d':'x':' ':v) = ADD (read v)

applyInstruction :: Instruction -> Int -> [Int]
applyInstruction NOP x     = [x]
applyInstruction (ADD v) x = [x, x + v]

applyInstructions :: Int -> [Instruction] -> [Int]
applyInstructions x []     = []
applyInstructions x (i:is) = l ++ applyInstructions (last l) is
    where l = applyInstruction i x

calculatePower :: [Int] -> [Int]
calculatePower = indexMap f
    where f i x = (i + 1) * x

select :: [Int] -> [a] -> [a]
select []     xs = []
select (p:ps) xs = xs !! (p - 1) : select ps xs

------

drawCRT :: [Int] -> [String]
drawCRT [] = []
drawCRT xs = drawLine (take 40 xs) : drawCRT (drop 40 xs)

drawLine :: [Int] -> String
drawLine = zipWith draw [0..39]
    where draw i x | abs (i-x) < 2 = '#'
                   | otherwise     = '.'
