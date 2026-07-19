module Y2022.Day7 where
import Utils

-----------------------------Solution 7----------------------------

solve7 :: [String] -> String
solve7 = show . minimum . solveTree . addDirSize . parseTree . parseInstructions

data LTree a = Leaf a | Fork String [LTree a] deriving (Show)
data RoseTree a b = RLeaf a | RFork b [RoseTree a b]
type File = (String, Int)
data Instruction = CD String | LS [String] deriving (Show)

parseInstructions :: [String] -> [Instruction]
parseInstructions = (map parseInstruction) . tail . (splitWhen (\(c:_) -> c == '$'))

parseInstruction :: [String] -> Instruction
parseInstruction (h:t) | take 5 h == "$ cd " = CD (drop 5 h)
                       | h == "$ ls"         = LS t

parseTree :: [Instruction] -> LTree File
parseTree = snd . (foldl (flip parseTreeAux) ([], Fork "/" []))

parseTreeAux :: Instruction -> ([String], LTree File) -> ([String], LTree File) --instructions current_dir current_tree final_tree
parseTreeAux (LS result) (dir, tree) = (dir, applyLS result dir tree)
parseTreeAux (CD newDir) (dir, tree) | newDir == "/"  = ([], tree)
                                     | newDir == ".." = (take (length dir - 1) dir, tree)
                                     | otherwise      = (dir ++ [newDir], tree)

applyLS :: [String] -> [String] -> LTree File -> LTree File -- instruction_result current_dir current_tree final_tree
applyLS result [] (Fork name _)            = Fork name (map applyLSAux result)
applyLS result (h:t) (Fork dir (tree:etc)) = case tree of
                                                Fork name trees | h == name -> Fork dir ((applyLS result t tree) : etc)
                                                _                           -> addDir tree $ applyLS result (h:t) (Fork dir etc)


addDir :: LTree File -> LTree File -> LTree File
addDir t (Fork name ts) = Fork name (t:ts)

applyLSAux :: String -> LTree File
applyLSAux s | take 4 s == "dir " = Fork (drop 4 s) []
             | otherwise          = Leaf (name, read size)
    where aux = words s
          size = aux !! 0
          name = aux !! 1

---------------------

getSize :: RoseTree File Int -> Int
getSize (RLeaf (_, size)) = size
getSize (RFork size _) = size

addDirSize :: LTree File -> RoseTree File Int
addDirSize (Leaf a) = RLeaf a
addDirSize (Fork _ trees) = RFork size aux
    where aux  = map addDirSize trees
          size = sum $ map getSize aux

solveTree :: RoseTree File Int -> [Int]
solveTree (RLeaf (_, size)) = []
solveTree (RFork size trees) | size >= 8690120 = size : (concat aux)
                             | otherwise      = concat aux
    where aux = map solveTree trees
